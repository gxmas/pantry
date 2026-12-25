-- | Tests for the pure parts of "Pantry.Hook", written from
-- docs/catalog-format.md ("Hook files"), docs/installs.md,
-- docs/cli.md ("pantry install": the reasons), and the haddocks of
-- "Pantry.Hook", not from any implementation.
--
-- Where the docs are silent or disagree, a test carries a @SPEC GAP:@
-- comment that says what it assumes.
module Pantry.HookSpec (spec) where

import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Either (isLeft)
import Control.Exception (IOException, try)
import Data.List (nub, sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog (Tool (..))
import Pantry.Hook
import Pantry.HookFixtures
import Pantry.InstallFixtures (Sc (..), withScene)
import System.Directory (createDirectoryIfMissing, listDirectory)
import System.FilePath ((</>))
import System.Process (readProcess)
import Test.Hspec

-- | The problem found in a hooks file, or 'Nothing' when the tool runs it.
problemFor :: Tool -> Text -> Maybe HookProblem
problemFor tool json = either Just (const Nothing) (readHooks tool (bytes json))

-- | The place of the first handler of an event's first group.
firstHandler :: Text -> Text
firstHandler event = "hooks." <> event <> "[0].hooks[0]"

spec :: Spec
spec = do
  readHooksValid
  readHooksShape
  readHooksNoHooks
  readHooksNotCommand
  readHooksLeftOut
  readHooksCodex
  problemTextSpec
  constantsSpec
  prefixSpec
  codexGroupsSpec
  addGroupsSpec
  removeGroupsSpec
  removePrefixedSpec
  missingGroupsSpec
  encodeSpec
  readCodexHooksSpec
  writeCodexHooksSpec

-- ---------------------------------------------------------------------

readHooksValid :: Spec
readHooksValid = describe "readHooks: a valid file" $ do
  it "returns the groups of the doc's example, for each tool" $ do
    readHooks ClaudeCode (bytes guardJson) `shouldBe` Right guardGroups
    readHooks Codex (bytes guardJson) `shouldBe` Right guardGroups

  it "keeps the groups of an event in their order, and a group without a matcher" $ do
    let json =
          "{\"hooks\":{\"PreToolUse\":[\
          \{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"a\"},{\"type\":\"command\",\"command\":\"b\"}]},\
          \{\"hooks\":[{\"type\":\"command\",\"command\":\"c\"}]}]}}"
    readHooks ClaudeCode (bytes json)
      `shouldBe` Right
        [ ( "PreToolUse"
          , [ val "{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"a\"},{\"type\":\"command\",\"command\":\"b\"}]}"
            , val "{\"hooks\":[{\"type\":\"command\",\"command\":\"c\"}]}"
            ]
          )
        ]

  it "returns every event, whatever their order" $ do
    let json =
          "{\"hooks\":{\"Stop\":[{\"hooks\":[{\"type\":\"command\",\"command\":\"s\"}]}],\
          \\"SessionStart\":[{\"hooks\":[{\"type\":\"command\",\"command\":\"t\"}]}]}}"
    fmap (map fst . byEvent) (readHooks Codex (bytes json)) `shouldBe` Right ["SessionStart", "Stop"]

  it "keeps the other fields of a handler" $ do
    let handler = "{\"type\":\"command\",\"command\":\"x\",\"timeout\":5}"
    readHooks Codex (bytes (oneHandler "Stop" handler))
      `shouldBe` Right [("Stop", [val ("{\"hooks\":[" <> handler <> "]}")])]

  it "accepts every handler field Codex reads, for Codex" $
    readHooks
      Codex
      ( bytes $
          oneHandler
            "Stop"
            "{\"type\":\"command\",\"command\":\"x\",\"commandWindows\":\"y\",\"timeout\":5,\"async\":true,\"statusMessage\":\"m\",\"onFailure\":\"block\"}"
      )
      `shouldSatisfy` either (const False) (const True)

  it "accepts each of Codex's events, for Codex" $
    mapM_
      (\e -> (e, problemFor Codex (oneHandler e (cmd "x"))) `shouldBe` (e, Nothing))
      [ "PreModelRequest", "PostModelRequest", "PreToolUse", "PermissionRequest", "PostToolUse"
      , "PreCompact", "PostCompact", "SessionStart", "SessionEnd", "UserPromptSubmit"
      , "SubagentStart", "SubagentStop", "Stop", "Interrupt"
      ]

  it "accepts for Claude Code what Codex rejects: an event Codex lacks" $ do
    problemFor ClaudeCode (oneHandler "WorktreeCreate" (cmd "x")) `shouldBe` Nothing
    problemFor Codex (oneHandler "WorktreeCreate" (cmd "x")) `shouldBe` Just (NoSuchEvent "WorktreeCreate")

  it "accepts for Claude Code what Codex rejects: fields Codex ignores" $
    mapM_
      ( \f -> do
          let json = oneHandler "Stop" ("{\"type\":\"command\",\"command\":\"x\",\"" <> f <> "\":\"v\"}")
          (f, problemFor ClaudeCode json) `shouldBe` (f, Nothing)
          (f, problemFor Codex json) `shouldBe` (f, Just (IgnoredField f (firstHandler "Stop")))
      )
      ["args", "shell", "if"]

  it "accepts for Claude Code what Codex rejects: variables Codex doesn't set" $
    mapM_
      ( \v -> do
          let json = oneHandler "Stop" (cmd ("echo \"$" <> v <> "\""))
          (v, problemFor ClaudeCode json) `shouldBe` (v, Nothing)
          (v, problemFor Codex json) `shouldBe` (v, Just (UnsetVariable v (firstHandler "Stop")))
      )
      ["CLAUDE_PLUGIN_DATA", "CLAUDE_PROJECT_DIR", "CLAUDE_PLUGIN_OPTION_TOKEN"]

readHooksShape :: Spec
readHooksShape = describe "readHooks: NotJson and WrongShape" $ do
  it "reports text that isn't JSON, with the parser's message" $
    mapM_
      ( \tool -> case readHooks tool "this is not json" of
          Left (NotJson m) -> m `shouldNotBe` ""
          other -> expectationFailure ("expected NotJson, got " <> show other)
      )
      [ClaudeCode, Codex]

  it "reports an empty file as not JSON" $
    readHooks ClaudeCode BS.empty `shouldSatisfy` \case
      Left (NotJson _) -> True
      _ -> False

  it "reports JSON that isn't an object at the top" $
    problemFor ClaudeCode "[]" `shouldSatisfy` \case
      Just (WrongShape _ "an object") -> True
      _ -> False

  it "reports a hooks field that isn't an object" $
    problemFor ClaudeCode "{\"hooks\":[]}" `shouldBe` Just (WrongShape "hooks" "an object")

  it "reports an event that isn't a list" $
    problemFor ClaudeCode "{\"hooks\":{\"Stop\":{}}}" `shouldBe` Just (WrongShape "hooks.Stop" "a list")

  it "reports a group that isn't an object" $
    problemFor ClaudeCode "{\"hooks\":{\"Stop\":[1]}}" `shouldBe` Just (WrongShape "hooks.Stop[0]" "an object")

  it "reports a group's hooks that isn't a list" $
    problemFor ClaudeCode "{\"hooks\":{\"Stop\":[{\"hooks\":{}}]}}"
      `shouldBe` Just (WrongShape "hooks.Stop[0].hooks" "a list")

  it "reports a matcher that isn't a string" $
    problemFor ClaudeCode "{\"hooks\":{\"Stop\":[{\"matcher\":3,\"hooks\":[]}]}}"
      `shouldBe` Just (WrongShape "hooks.Stop[0].matcher" "a string")

  it "reports a handler that isn't an object, naming its index" $
    problemFor ClaudeCode (oneHandler "Stop" (cmd "x" <> ",\"nope\""))
      `shouldBe` Just (WrongShape "hooks.Stop[0].hooks[1]" "an object")

  it "reports a command that isn't a string" $
    problemFor ClaudeCode (oneHandler "Stop" "{\"type\":\"command\",\"command\":4}")
      `shouldBe` Just (WrongShape (firstHandler "Stop" <> ".command") "a string")

  it "reports a type that isn't a string" $
    problemFor ClaudeCode (oneHandler "Stop" "{\"type\":4,\"command\":\"x\"}")
      `shouldBe` Just (WrongShape (firstHandler "Stop" <> ".type") "a string")

  it "refuses a command handler with no command" $
    -- SPEC GAP: the docs say a handler is an object whose type is command
    -- and whose command is the shell command, but not which problem a
    -- missing command is. Assumes any problem.
    problemFor ClaudeCode (oneHandler "Stop" "{\"type\":\"command\"}") `shouldSatisfy` (/= Nothing)

  it "refuses a handler with no type" $
    -- SPEC GAP: as above, for a missing type.
    problemFor ClaudeCode (oneHandler "Stop" "{\"command\":\"x\"}") `shouldSatisfy` (/= Nothing)

readHooksNoHooks :: Spec
readHooksNoHooks = describe "readHooks: NoHooks" $
  mapM_
    ( \(label, json) ->
        it ("reports " <> label) $ do
          problemFor ClaudeCode json `shouldBe` Just NoHooks
          problemFor Codex json `shouldBe` Just NoHooks
    )
    [ ("an empty object", "{}")
    , ("an empty hooks object", "{\"hooks\":{}}")
    , ("an event with no groups", "{\"hooks\":{\"Stop\":[]}}")
    , ("a group with no handlers", "{\"hooks\":{\"Stop\":[{\"hooks\":[]}]}}")
    ]

readHooksNotCommand :: Spec
readHooksNotCommand = describe "readHooks: NotCommand" $ do
  it "reports each type Pantry doesn't install, with the handler's place and the type" $
    mapM_
      ( \t -> do
          let json = oneHandler "PreToolUse" ("{\"type\":\"" <> t <> "\",\"url\":\"u\"}")
          (t, problemFor ClaudeCode json) `shouldBe` (t, Just (NotCommand (firstHandler "PreToolUse") t))
          (t, problemFor Codex json) `shouldBe` (t, Just (NotCommand (firstHandler "PreToolUse") t))
      )
      ["http", "mcp_tool", "prompt", "agent", "whatever"]

  it "names the index of the handler in its list" $
    problemFor ClaudeCode (oneHandler "PreToolUse" (cmd "ok" <> ",{\"type\":\"http\"}"))
      `shouldBe` Just (NotCommand "hooks.PreToolUse[0].hooks[1]" "http")

  it "names the index of the group" $
    problemFor
      ClaudeCode
      ( "{\"hooks\":{\"PreToolUse\":[{\"hooks\":["
          <> cmd "ok"
          <> "]},{\"hooks\":[{\"type\":\"prompt\"}]}]}}"
      )
      `shouldBe` Just (NotCommand "hooks.PreToolUse[1].hooks[0]" "prompt")

readHooksLeftOut :: Spec
readHooksLeftOut = describe "readHooks: RunsLeftOut" $ do
  let at' = firstHandler "PreToolUse"
      run c = problemFor ClaudeCode (oneHandler "PreToolUse" (cmd c))

  it "refuses a command that runs a file in bin/, quoted the way the doc writes it" $
    run "\"${CLAUDE_PLUGIN_ROOT}\"/bin/guard.sh" `shouldBe` Just (RunsLeftOut at' "bin/")

  it "refuses it without quotes" $
    run "${CLAUDE_PLUGIN_ROOT}/bin/guard.sh" `shouldBe` Just (RunsLeftOut at' "bin/")

  it "refuses it with the whole path in quotes" $
    run "\"${CLAUDE_PLUGIN_ROOT}/bin/guard.sh\"" `shouldBe` Just (RunsLeftOut at' "bin/")

  it "refuses it after another command, with arguments" $
    run "cd /tmp && \"${CLAUDE_PLUGIN_ROOT}\"/bin/guard.sh --flag" `shouldBe` Just (RunsLeftOut at' "bin/")

  it "refuses it for Codex too" $
    problemFor Codex (oneHandler "PreToolUse" (cmd "${CLAUDE_PLUGIN_ROOT}/bin/x"))
      `shouldBe` Just (RunsLeftOut at' "bin/")

  it "refuses a file in each folder Pantry doesn't copy" $
    mapM_
      ( \folder -> do
          let c = Text.pack ("\"${CLAUDE_PLUGIN_ROOT}\"/" <> folder <> "x.sh")
          (folder, run c) `shouldBe` (folder, Just (RunsLeftOut at' folder))
      )
      [f | f <- leftOutParts, last f == '/']

  it "allows scripts/, and a bin/ deeper down, and a name that only starts with bin" $ do
    run "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/guard.sh" `shouldBe` Nothing
    run "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/bin/guard.sh" `shouldBe` Nothing
    run "\"${CLAUDE_PLUGIN_ROOT}\"/binary/guard.sh" `shouldBe` Nothing

  it "allows a command that runs a system program in a bin folder" $
    run "/usr/bin/env true" `shouldBe` Nothing

  it "allows a file at the top of the hook's folder" $
    run "\"${CLAUDE_PLUGIN_ROOT}\"/guard.sh" `shouldBe` Nothing

readHooksCodex :: Spec
readHooksCodex = describe "readHooks: the checks for Codex" $ do
  it "reports an event Codex doesn't have" $
    problemFor Codex (oneHandler "Bogus" (cmd "x")) `shouldBe` Just (NoSuchEvent "Bogus")

  it "matches event names exactly" $
    problemFor Codex (oneHandler "pretooluse" (cmd "x")) `shouldBe` Just (NoSuchEvent "pretooluse")

  it "reports a field Codex ignores that the doc doesn't name" $
    problemFor Codex (oneHandler "Stop" "{\"type\":\"command\",\"command\":\"x\",\"mystery\":1}")
      `shouldBe` Just (IgnoredField "mystery" (firstHandler "Stop"))

  it "names the place of the handler that has the field" $
    problemFor Codex (oneHandler "Stop" (cmd "ok" <> ",{\"type\":\"command\",\"command\":\"x\",\"args\":[]}"))
      `shouldBe` Just (IgnoredField "args" "hooks.Stop[0].hooks[1]")

  it "accepts the variable Pantry sets" $
    problemFor Codex (oneHandler "Stop" (cmd "echo $CLAUDE_PLUGIN_ROOT ${CLAUDE_PLUGIN_ROOT}")) `shouldBe` Nothing

  it "finds an unset variable in braces" $
    problemFor Codex (oneHandler "Stop" (cmd "echo ${CLAUDE_PLUGIN_DATA}/x"))
      `shouldBe` Just (UnsetVariable "CLAUDE_PLUGIN_DATA" (firstHandler "Stop"))

  it "finds an unset variable without braces" $
    problemFor Codex (oneHandler "Stop" (cmd "cd $CLAUDE_PROJECT_DIR"))
      `shouldBe` Just (UnsetVariable "CLAUDE_PROJECT_DIR" (firstHandler "Stop"))

  it "finds a CLAUDE_PLUGIN_OPTION_ variable, naming it in full" $
    -- SPEC GAP: cli.md says "Codex doesn't set VARIABLE" and
    -- catalog-format.md names the family `CLAUDE_PLUGIN_OPTION_`. Assumes
    -- VARIABLE is the whole variable name.
    problemFor Codex (oneHandler "Stop" (cmd "echo ${CLAUDE_PLUGIN_OPTION_API_KEY}"))
      `shouldBe` Just (UnsetVariable "CLAUDE_PLUGIN_OPTION_API_KEY" (firstHandler "Stop"))

  it "doesn't flag a variable whose name only looks similar" $
    problemFor Codex (oneHandler "Stop" (cmd "echo $MY_CLAUDE_PLUGIN_ROOT_X $PLUGIN_DATA")) `shouldBe` Nothing

-- ---------------------------------------------------------------------

problemTextSpec :: Spec
problemTextSpec = describe "hookProblemText" $ do
  let text' = hookProblemText
  it "renders each reason as cli.md lists it" $ do
    text' (NotJson "bad token") `shouldBe` "it isn't valid JSON: bad token"
    text' (WrongShape "hooks.Stop" "a list") `shouldBe` "hooks.Stop must be a list"
    text' (WrongShape "hooks" "an object") `shouldBe` "hooks must be an object"
    text' (WrongShape "hooks.Stop[0].matcher" "a string") `shouldBe` "hooks.Stop[0].matcher must be a string"
    text' NoHooks `shouldBe` "it has no hooks"
    text' (NotCommand "hooks.PreToolUse[0].hooks[1]" "http")
      `shouldBe` "hooks.PreToolUse[0].hooks[1] has type \"http\"; Pantry installs only \"command\" hooks"
    text' (RunsLeftOut "hooks.PreToolUse[0].hooks[0]" "bin/")
      `shouldBe` "hooks.PreToolUse[0].hooks[0] runs a file in bin/, which Pantry doesn't copy"
    text' (NoSuchEvent "Bogus") `shouldBe` "Codex has no event \"Bogus\""
    text' (IgnoredField "args" "hooks.Stop[0].hooks[0]") `shouldBe` "Codex ignores \"args\" in hooks.Stop[0].hooks[0]"
    text' (UnsetVariable "CLAUDE_PLUGIN_DATA" "hooks.Stop[0].hooks[0]")
      `shouldBe` "Codex doesn't set CLAUDE_PLUGIN_DATA, which hooks.Stop[0].hooks[0] uses"

constantsSpec :: Spec
constantsSpec = describe "the lists and the manifest" $ do
  it "leaves out the parts of a plugin folder that Claude Code loads as more than a hook" $
    sort leftOutParts
      `shouldBe` sort
        [ ".claude-plugin/", "skills/", "SKILL.md", "commands/", "agents/", ".mcp.json", ".lsp.json"
        , "output-styles/", "workflows/", "themes/", "monitors/", "bin/"
        ]

  it "ends each folder in a slash and no file in one" $ do
    all (\p -> last p == '/' || '/' `notElem` p) leftOutParts `shouldBe` True
    "skills/" `elem` leftOutParts `shouldBe` True
    ".mcp.json" `elem` leftOutParts `shouldBe` True

  it "has the events Codex has" $
    sort codexEvents
      `shouldBe` sort
        [ "PreModelRequest", "PostModelRequest", "PreToolUse", "PermissionRequest", "PostToolUse"
        , "PreCompact", "PostCompact", "SessionStart", "SessionEnd", "UserPromptSubmit"
        , "SubagentStart", "SubagentStop", "Stop", "Interrupt"
        ]

  it "has no event twice" $
    length codexEvents `shouldBe` length (nub codexEvents)

  it "writes the manifest as an object with the name, and a newline" $ do
    Aeson.decodeStrict (pluginManifest "guard-rm") `shouldBe` Just (val "{\"name\":\"guard-rm\"}")
    BS.last (pluginManifest "guard-rm") `shouldBe` 10

  it "escapes a name that needs it" $
    Aeson.decodeStrict (pluginManifest "we\"ird\\name") `shouldBe` Just (val "{\"name\":\"we\\\"ird\\\\name\"}")

prefixSpec :: Spec
prefixSpec = describe "codexPrefix" $ do
  it "exports CLAUDE_PLUGIN_ROOT with the folder in single quotes, and a semicolon and a space" $
    codexPrefix "/home/you/.codex/pantry/hooks/guard-rm"
      `shouldBe` "export CLAUDE_PLUGIN_ROOT='/home/you/.codex/pantry/hooks/guard-rm'; "

  it "keeps a space in the folder" $
    codexPrefix "/home/you/my codex/guard-rm" `shouldBe` "export CLAUDE_PLUGIN_ROOT='/home/you/my codex/guard-rm'; "

  it "escapes a single quote in the folder for the shell" $
    -- SPEC GAP: "escaped for the shell" doesn't say how. The check is that
    -- a shell reads the folder back, for the usual ways to write a quote.
    mapM_
      ( \folder -> do
          out <- readProcess "sh" ["-c", Text.unpack (codexPrefix folder) <> "printf %s \"$CLAUDE_PLUGIN_ROOT\""] ""
          (folder, out) `shouldBe` (folder, folder)
      )
      ["/tmp/it's here/guard-rm", "/tmp/'/x", "/tmp/a''b", "/tmp/plain", "/tmp/$HOME/`id`/\"q\"/\\"]

  it "ends in the prefix a command is put after, and nothing else" $
    Text.isSuffixOf "'; " (codexPrefix "/a/b") `shouldBe` True

  it "differs for a folder that only starts the same, so a prefix match can't mix them" $
    Text.isPrefixOf (codexPrefix "/a/b") (codexPrefix "/a/bc") `shouldBe` False

  it "finds Codex's hooks.json from a hook's folder" $
    codexHooksFile "/home/you/.codex/pantry/hooks/guard-rm" `shouldBe` "/home/you/.codex/hooks.json"

  it "finds it for a CODEX_HOME set elsewhere" $
    codexHooksFile "/srv/ch/pantry/hooks/x" `shouldBe` "/srv/ch/hooks.json"

codexGroupsSpec :: Spec
codexGroupsSpec = describe "codexGroups" $ do
  let folder = "/h/.codex/pantry/hooks/guard-rm"
      pre = "export CLAUDE_PLUGIN_ROOT='/h/.codex/pantry/hooks/guard-rm'; "

  it "puts the prefix before each command, as the doc's example shows" $
    codexGroups folder guardGroups
      `shouldBe` [("PreToolUse", [matchGroup "Bash" (pre <> guardCmd)])]

  it "prefixes every handler of every group of every event, and keeps everything else" $ do
    let g1 = val "{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"a\",\"timeout\":3},{\"type\":\"command\",\"command\":\"b\"}]}"
        g2 = val "{\"hooks\":[{\"type\":\"command\",\"command\":\"c\",\"statusMessage\":\"m\"}]}"
        g3 = val "{\"hooks\":[{\"type\":\"command\",\"command\":\"d\"}]}"
        want1 = val ("{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"" <> pre <> "a\",\"timeout\":3},{\"type\":\"command\",\"command\":\"" <> pre <> "b\"}]}")
        want2 = val ("{\"hooks\":[{\"type\":\"command\",\"command\":\"" <> pre <> "c\",\"statusMessage\":\"m\"}]}")
        want3 = val ("{\"hooks\":[{\"type\":\"command\",\"command\":\"" <> pre <> "d\"}]}")
    codexGroups folder [("PreToolUse", [g1, g2]), ("Stop", [g3])]
      `shouldBe` [("PreToolUse", [want1, want2]), ("Stop", [want3])]

  it "returns no groups for none" $
    codexGroups folder [] `shouldBe` []

  it "escapes a quote in the folder the same way codexPrefix does" $
    codexGroups "/a/it's" [("Stop", [cmdGroup "x"])]
      `shouldBe` [("Stop", [cmdGroup (codexPrefix "/a/it's" <> "x")])]

-- ---------------------------------------------------------------------

p1, p2, u1, u2, u3 :: Aeson.Value
p1 = cmdGroup "pantry-one"
p2 = cmdGroup "pantry-two"
u1 = cmdGroup "user-1"
u2 = cmdGroup "user-2"
u3 = cmdGroup "user-3"

addGroupsSpec :: Spec
addGroupsSpec = describe "addGroups" $ do
  it "adds an event to an empty file" $
    groupsAt "Stop" (addGroups [("Stop", [p1])] KeyMap.empty) `shouldBe` [p1]

  it "adds the groups after the groups already there, in order" $ do
    let file = hooksObj [("Stop", [u1, u2])]
    groupsAt "Stop" (addGroups [("Stop", [p1, p2])] file) `shouldBe` [u1, u2, p1, p2]

  it "leaves the other events alone and adds new events" $ do
    let file = hooksObj [("Stop", [u1])]
        out = addGroups [("PreToolUse", [p1])] file
    groupsAt "Stop" out `shouldBe` [u1]
    groupsAt "PreToolUse" out `shouldBe` [p1]

  it "keeps the top-level fields that aren't hooks" $ do
    let file = obj "{\"note\":\"mine\",\"hooks\":{\"Stop\":[]}}"
    KeyMap.lookup "note" (addGroups [("Stop", [p1])] file) `shouldBe` Just (Aeson.String "mine")

  it "adds a hooks field to a file that has only other fields" $ do
    let out = addGroups [("Stop", [p1])] (obj "{\"note\":\"mine\"}")
    groupsAt "Stop" out `shouldBe` [p1]
    KeyMap.lookup "note" out `shouldBe` Just (Aeson.String "mine")

  it "changes nothing when given no groups" $
    groupsAt "Stop" (addGroups [] (hooksObj [("Stop", [u1])])) `shouldBe` [u1]

  it "adds a group that equals one already there, as another group" $
    groupsAt "Stop" (addGroups [("Stop", [u1])] (hooksObj [("Stop", [u1])])) `shouldBe` [u1, u1]

removeGroupsSpec :: Spec
removeGroupsSpec = describe "removeGroups" $ do
  it "removes the groups and moves nothing when they're last" $ do
    let (out, moved) = removeGroups [("Stop", [p1, p2])] (hooksObj [("Stop", [u1, p1, p2])])
    groupsAt "Stop" out `shouldBe` [u1]
    moved `shouldBe` []

  it "counts the later groups of the same event that moved up" $ do
    let (out, moved) = removeGroups [("Stop", [p1])] (hooksObj [("Stop", [u1, p1, u2, u3])])
    groupsAt "Stop" out `shouldBe` [u1, u2, u3]
    moved `shouldBe` [("Stop", 2)]

  it "doesn't count groups before the removed ones" $ do
    let (_, moved) = removeGroups [("Stop", [p1])] (hooksObj [("Stop", [u1, u2, p1])])
    moved `shouldBe` []

  it "counts a group once when two removed groups come before it" $ do
    let (out, moved) = removeGroups [("Stop", [p1, p2])] (hooksObj [("Stop", [u1, p1, u2, p2, u3])])
    groupsAt "Stop" out `shouldBe` [u1, u2, u3]
    moved `shouldBe` [("Stop", 2)]

  it "counts per event, and not the groups of other events" $ do
    let file = hooksObj [("PreToolUse", [p1, u1]), ("Stop", [u2, p2]), ("SessionStart", [u3])]
        (out, moved) = removeGroups [("PreToolUse", [p1]), ("Stop", [p2])] file
    groupsAt "PreToolUse" out `shouldBe` [u1]
    groupsAt "Stop" out `shouldBe` [u2]
    groupsAt "SessionStart" out `shouldBe` [u3]
    moved `shouldBe` [("PreToolUse", 1)]

  it "lists each event that has moved groups" $ do
    let file = hooksObj [("PreToolUse", [p1, u1]), ("Stop", [p2, u2, u3])]
        (_, moved) = removeGroups [("PreToolUse", [p1]), ("Stop", [p2])] file
    sort moved `shouldBe` [("PreToolUse", 1), ("Stop", 2)]

  it "removes only the first of equal groups" $ do
    let (out, moved) = removeGroups [("Stop", [p1])] (hooksObj [("Stop", [p1, u1, p1])])
    groupsAt "Stop" out `shouldBe` [u1, p1]
    -- The later equal group isn't removed, so it moved up like the other.
    moved `shouldBe` [("Stop", 2)]

  it "removes one group for each equal group given" $ do
    let (out, _) = removeGroups [("Stop", [p1, p1])] (hooksObj [("Stop", [p1, u1, p1, u2, p1])])
    groupsAt "Stop" out `shouldBe` [u1, u2, p1]

  it "changes nothing for a group that isn't there" $ do
    let file = hooksObj [("Stop", [u1, u2])]
        (out, moved) = removeGroups [("Stop", [p1])] file
    groupsAt "Stop" out `shouldBe` [u1, u2]
    moved `shouldBe` []

  it "changes nothing for an event that isn't there" $ do
    let (out, moved) = removeGroups [("Interrupt", [p1])] (hooksObj [("Stop", [u1])])
    groupsAt "Stop" out `shouldBe` [u1]
    moved `shouldBe` []

  it "doesn't match a group that differs in a field" $ do
    let edited = matchGroup "Edited" "pantry-one"
        (out, _) = removeGroups [("Stop", [matchGroup "Bash" "pantry-one"])] (hooksObj [("Stop", [edited])])
    groupsAt "Stop" out `shouldBe` [edited]

  it "works on a file with no hooks field" $ do
    let (out, moved) = removeGroups [("Stop", [p1])] (obj "{\"note\":1}")
    groupsAt "Stop" out `shouldBe` []
    moved `shouldBe` []
    KeyMap.lookup "note" out `shouldBe` Just (Aeson.Number 1)

  it "keeps the top-level fields that aren't hooks" $ do
    let (out, _) = removeGroups [("Stop", [p1])] (obj "{\"note\":\"mine\",\"hooks\":{\"Stop\":[{\"hooks\":[{\"type\":\"command\",\"command\":\"pantry-one\"}]}]}}")
    KeyMap.lookup "note" out `shouldBe` Just (Aeson.String "mine")

  it "removes an event's last group, leaving no group for the event" $ do
    -- SPEC GAP: the docs don't say whether an emptied event stays as an
    -- empty list or goes. Either way the event has no groups.
    let (out, moved) = removeGroups [("Stop", [p1])] (hooksObj [("Stop", [p1])])
    groupsAt "Stop" out `shouldBe` []
    moved `shouldBe` []

removePrefixedSpec :: Spec
removePrefixedSpec = describe "removePrefixed" $ do
  let folder = "/h/.codex/pantry/hooks/guard-rm"
      mine c = cmdGroup (codexPrefix folder <> c)

  it "removes every group whose command starts with the folder's prefix" $ do
    let file = hooksObj [("PreToolUse", [u1, mine "a", u2, mine "b"]), ("Stop", [mine "c", u3])]
        (out, moved) = removePrefixed folder file
    groupsAt "PreToolUse" out `shouldBe` [u1, u2]
    groupsAt "Stop" out `shouldBe` [u3]
    sort moved `shouldBe` [("PreToolUse", 1), ("Stop", 1)]

  it "removes a group Pantry wrote even after it was edited, while its command starts the same" $ do
    let edited = matchGroup "Edited" (codexPrefix folder <> "a")
        (out, _) = removePrefixed folder (hooksObj [("Stop", [u1, edited])])
    groupsAt "Stop" out `shouldBe` [u1]

  it "leaves the groups of a hook whose folder name only starts the same" $ do
    let other = cmdGroup (codexPrefix (folder <> "-two") <> "a")
        (out, moved) = removePrefixed folder (hooksObj [("Stop", [mine "x", other])])
    groupsAt "Stop" out `shouldBe` [other]
    moved `shouldBe` [("Stop", 1)]

  it "leaves a command that mentions the prefix without starting with it" $ do
    let sneaky = cmdGroup ("echo " <> codexPrefix folder)
        (out, _) = removePrefixed folder (hooksObj [("Stop", [sneaky])])
    groupsAt "Stop" out `shouldBe` [sneaky]

  it "removes a group when only one of its handlers has the prefix" $ do
    let mixed = val ("{\"hooks\":[{\"type\":\"command\",\"command\":\"user\"},{\"type\":\"command\",\"command\":" <> Text.pack (show (Text.unpack (codexPrefix folder <> "x"))) <> "}]}")
        (out, _) = removePrefixed folder (hooksObj [("Stop", [mixed, u1])])
    groupsAt "Stop" out `shouldBe` [u1]

  it "changes nothing when no group has the prefix" $ do
    let (out, moved) = removePrefixed folder (hooksObj [("Stop", [u1, u2])])
    groupsAt "Stop" out `shouldBe` [u1, u2]
    moved `shouldBe` []

  it "works on a file with no hooks" $
    snd (removePrefixed folder KeyMap.empty) `shouldBe` []

  it "ignores a group that has no handlers or a handler with no command" $ do
    let odd' = val "{\"hooks\":[{\"type\":\"http\"}]}"
        (out, _) = removePrefixed folder (hooksObj [("Stop", [odd', cmdGroup "z"])])
    groupsAt "Stop" out `shouldBe` [odd', cmdGroup "z"]

missingGroupsSpec :: Spec
missingGroupsSpec = describe "missingGroups" $ do
  it "is empty when every group is in the file" $
    missingGroups [("Stop", [p1]), ("PreToolUse", [p2])] (hooksObj [("Stop", [u1, p1]), ("PreToolUse", [p2])])
      `shouldBe` []

  it "lists each event with a group that isn't there, sorted, without repeats" $
    missingGroups
      [("Stop", [p1, p2]), ("PreToolUse", [p1]), ("Interrupt", [p1])]
      (hooksObj [("Interrupt", [p1])])
      `shouldBe` ["PreToolUse", "Stop"]

  it "finds a group missing from an event that has others" $
    missingGroups [("Stop", [p1, p2])] (hooksObj [("Stop", [p1])]) `shouldBe` ["Stop"]

  it "finds a group that was edited" $
    missingGroups [("Stop", [matchGroup "Bash" "x"])] (hooksObj [("Stop", [matchGroup "Edited" "x"])]) `shouldBe` ["Stop"]

  it "finds a group in the wrong event" $
    missingGroups [("Stop", [p1])] (hooksObj [("SessionStart", [p1])]) `shouldBe` ["Stop"]

  it "finds everything missing from an empty file" $
    missingGroups [("Stop", [p1]), ("Interrupt", [p2])] KeyMap.empty `shouldBe` ["Interrupt", "Stop"]

  it "is empty for no groups" $
    missingGroups [] (hooksObj [("Stop", [u1])]) `shouldBe` []

  it "counts a group present once as enough for the same group given twice" $
    -- SPEC GAP: whether two equal given groups need two copies in the file
    -- isn't said; "a given group that isn't in the file" reads as presence.
    missingGroups [("Stop", [p1, p1])] (hooksObj [("Stop", [p1])]) `shouldBe` []

encodeSpec :: Spec
encodeSpec = describe "encodeGroups and decodeGroups" $ do
  let gs = [("PreToolUse", [matchGroup "Bash" "a", cmdGroup "b"]), ("Stop", [cmdGroup "c d \"quoted\" \12354"])]

  it "round trips" $
    decodeGroups (encodeGroups gs) `shouldBe` Just gs

  it "round trips no groups" $
    decodeGroups (encodeGroups []) `shouldBe` Just []

  it "round trips groups whose events are out of alphabetical order, up to event order" $ do
    let odd' = [("Stop", [p1]), ("PreToolUse", [p2, p1])]
    fmap byEvent (decodeGroups (encodeGroups odd')) `shouldBe` Just (byEvent odd')

  it "writes one line" $
    Text.any (== '\n') (encodeGroups (gs <> [("X", [cmdGroup "multi\nline"])])) `shouldBe` False

  it "writes JSON" $
    (Aeson.decodeStrict (bytes (encodeGroups gs)) :: Maybe Aeson.Value) `shouldSatisfy` (/= Nothing)

  it "reads nothing from text that isn't JSON" $
    decodeGroups "not json" `shouldBe` Nothing

  it "reads nothing from JSON of the wrong shape" $
    mapM_
      (\t -> (t, decodeGroups t) `shouldBe` (t, Nothing))
      ["[1,2]", "\"x\"", "null", "{\"Stop\":\"x\"}", "{\"Stop\":{}}", ""]

  it "reads an empty object as no groups" $
    decodeGroups "{}" `shouldBe` Just []

-- ---------------------------------------------------------------------

readCodexHooksSpec :: Spec
readCodexHooksSpec = describe "readCodexHooks" $ do
  let reads' sc content = do
        let path = scRoot sc </> "hooks.json"
        writeUtf8' path content
        readCodexHooks path
      writeUtf8' path t = BS.writeFile path (bytes t)

  it "reads a missing file as an empty object" $
    withScene $ \sc ->
      readCodexHooks (scRoot sc </> "nothing-here.json") `shouldReturn` Right KeyMap.empty

  it "reads a file of hooks" $
    withScene $ \sc ->
      reads' sc userHooksJson `shouldReturn` Right (obj userHooksJson)

  it "reads an object with no hooks field" $
    withScene $ \sc -> reads' sc "{\"note\":1}" `shouldReturn` Right (obj "{\"note\":1}")

  it "reads an empty object" $
    withScene $ \sc -> reads' sc "{}" `shouldReturn` Right KeyMap.empty

  it "reads an event with an empty list" $
    withScene $ \sc -> reads' sc "{\"hooks\":{\"Stop\":[]}}" `shouldReturn` Right (obj "{\"hooks\":{\"Stop\":[]}}")

  it "refuses a file that isn't JSON" $
    withScene $ \sc -> do
      r <- reads' sc "{oops"
      r `shouldSatisfy` \case
        Left (NotJson m) -> not (Text.null m)
        _ -> False

  it "refuses an empty file, which isn't JSON" $
    withScene $ \sc -> reads' sc "" >>= (`shouldSatisfy` isLeft)

  it "refuses JSON that isn't an object" $
    withScene $ \sc -> do
      r <- reads' sc "[]"
      r `shouldSatisfy` \case
        Left (WrongShape _ "an object") -> True
        _ -> False

  it "refuses a hooks field that isn't an object" $
    withScene $ \sc -> reads' sc "{\"hooks\":[1]}" `shouldReturn` Left (WrongShape "hooks" "an object")

  it "refuses an event that isn't a list" $
    withScene $ \sc ->
      reads' sc "{\"hooks\":{\"Stop\":\"x\"}}" `shouldReturn` Left (WrongShape "hooks.Stop" "a list")

  it "accepts the user's own events and handlers, since only its shape is checked" $
    -- A Codex hooks.json is checked only for its shape: any event and any
    -- handler stay, because they are the user's own.
    withScene $ \sc -> do
      r <- reads' sc "{\"hooks\":{\"MadeUp\":[{\"hooks\":[{\"type\":\"http\",\"args\":[]}]}]}}"
      r `shouldSatisfy` either (const False) (const True)
writeCodexHooksSpec :: Spec
writeCodexHooksSpec = describe "writeCodexHooks" $ do
  it "writes a file that readCodexHooks reads back" $
    withScene $ \sc -> do
      let path = scRoot sc </> "hooks.json"
          o = hooksObj [("Stop", [u1, p1])]
      writeCodexHooks path o
      readCodexHooks path `shouldReturn` Right o

  it "makes no backup when there was no file, and leaves nothing beside it" $
    withScene $ \sc -> do
      let dir = scRoot sc </> "codex"
      createDirectoryIfMissing True dir
      writeCodexHooks (dir </> "hooks.json") (hooksObj [("Stop", [u1])])
      listDirectory dir `shouldReturn` ["hooks.json"]

  it "copies the old file, as it was, to hooks.json.pantry-backup" $
    withScene $ \sc -> do
      let dir = scRoot sc </> "codex"
          path = dir </> "hooks.json"
      createDirectoryIfMissing True dir
      BS.writeFile path (bytes "{ \"odd\" :   \"layout\" }\n")
      writeCodexHooks path (hooksObj [("Stop", [p1])])
      BS.readFile (path <> ".pantry-backup") `shouldReturn` bytes "{ \"odd\" :   \"layout\" }\n"
      readCodexHooks path `shouldReturn` Right (hooksObj [("Stop", [p1])])

  it "replaces the backup of the last change, and leaves nothing else beside the file" $
    withScene $ \sc -> do
      let dir = scRoot sc </> "codex"
          path = dir </> "hooks.json"
          first = hooksObj [("Stop", [u1])]
          second = hooksObj [("Stop", [u1, p1])]
          third = hooksObj [("Stop", [u1, p1, p2])]
      createDirectoryIfMissing True dir
      writeCodexHooks path first
      writeCodexHooks path second
      writeCodexHooks path third
      readCodexHooks (path <> ".pantry-backup") `shouldReturn` Right second
      readCodexHooks path `shouldReturn` Right third
      sort <$> listDirectory dir `shouldReturn` ["hooks.json", "hooks.json.pantry-backup"]

  it "keeps the fields that aren't hooks" $
    withScene $ \sc -> do
      let path = scRoot sc </> "hooks.json"
          o = obj "{\"note\":\"mine\",\"hooks\":{\"Stop\":[]}}"
      writeCodexHooks path o
      readCodexHooks path `shouldReturn` Right o

  it "writes text that other readers take as JSON" $
    withScene $ \sc -> do
      let path = scRoot sc </> "hooks.json"
      writeCodexHooks path (hooksObj [("Stop", [cmdGroup "caf\233 \12354"])])
      o <- readJsonFile path
      groupsAt "Stop" o `shouldBe` [cmdGroup "caf\233 \12354"]

  it "fails when the folder isn't there, and leaves nothing" $
    withScene $ \sc -> do
      -- SPEC GAP: the docs don't say whether the folder is made. Codex's
      -- folder always exists when Pantry installs, so only the fact that
      -- the call doesn't claim success without a file is checked.
      let path = scRoot sc </> "no" </> "such" </> "hooks.json"
      r <- tryWrite path
      case r of
        Left () -> pure ()
        Right () -> readCodexHooks path `shouldReturn` Right (hooksObj [("Stop", [u1])])
  where
    tryWrite path =
      either (\(_ :: IOException) -> Left ()) Right <$> try (writeCodexHooks path (hooksObj [("Stop", [u1])]))
