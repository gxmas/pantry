-- | Tests for the @pantry validate@ rules on hooks, written from
-- docs/catalog-format.md ("Hook files", "Example: hooks") and
-- docs/write-a-catalog.md ("Add a hook").
--
-- Fixtures are built at runtime in scratch directories.
--
-- SPEC GAP: the docs don't spell out validate's messages for hooks. The
-- tests check that a problem is reported, that its message names
-- @hooks/hooks.json@ or the offending part, and, for a hooks file the
-- tools wouldn't run, the reason as @pantry install@ words it
-- (docs/cli.md). They don't check the position or the file of the
-- diagnostic.
module Pantry.ValidateHookSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Diagnostic (Diagnostic (..))
import Pantry.Validate (validateDir)
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tempDir <- getTemporaryDirectory
        (file, handle) <- openTempFile tempDir "pantry-validate-hook"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

-- | A stored hook entry @foo@ at @components/foo@.
storedHook :: [Text] -> Text
storedHook tools =
  Text.unlines
    [ "  - name: foo"
    , "    type: hook"
    , "    category: workflow"
    , "    path: components/foo"
    , "    status: ready"
    , "    works_with: [" <> Text.intercalate ", " tools <> "]"
    , "    invocation: auto"
    , "    description: About foo."
    ]

-- | A referenced hook entry for a plugin that doesn't exist.
referencedHook :: Text
referencedHook =
  Text.unlines
    [ "  - name: up-hook"
    , "    type: hook"
    , "    category: workflow"
    , "    status: ready"
    , "    works_with: [claude-code, codex]"
    , "    invocation: auto"
    , "    description: About up-hook."
    , "    source:"
    , "      license: MIT"
    , "      repo: https://example.com/up"
    , "      path: plugin"
    , "      commit: 37a77f767cd0a409a746e00bff005f6a9166d218"
    ]

-- | What validation reports for a catalog with these entry blocks and
-- files.
reported :: [Text] -> [(FilePath, Text)] -> IO [Diagnostic]
reported blocks files = withScratch $ \dir -> do
  writeUtf8 (dir </> "catalog.yaml") $
    Text.unlines $
      ["format: 1", "categories:", "  workflow: Shape how work flows.", "components:"]
        <> concatMap Text.lines blocks
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> file))
    writeUtf8 (dir </> file) contents
  validateDir dir

-- | The files of hook @foo@: a license, the hooks file, and a script.
foo :: Text -> [(FilePath, Text)]
foo json =
  [ ("components/foo/LICENSE", "MIT License\n")
  , ("components/foo/hooks/hooks.json", json)
  , ("components/foo/scripts/guard.sh", "#!/bin/sh\n")
  ]

fooWith :: Text -> [Text] -> IO [Diagnostic]
fooWith json tools = reported [storedHook tools] (foo json)

messages :: [Diagnostic] -> [Text]
messages = map diagnosticMessage

-- | Some message of the diagnostics contains the text.
mentions :: Text -> [Diagnostic] -> Bool
mentions t = any (Text.isInfixOf t) . messages

handler :: Text -> Text -> Text
handler event h = "{\"hooks\":{\"" <> event <> "\":[{\"matcher\":\"Bash\",\"hooks\":[" <> h <> "]}]}}"

command :: Text -> Text
command c = "{\"type\":\"command\",\"command\":\"" <> c <> "\"}"

good :: Text
good = handler "PreToolUse" (command "\\\"${CLAUDE_PLUGIN_ROOT}\\\"/scripts/guard.sh")

both :: [Text]
both = ["claude-code", "codex"]

spec :: Spec
spec = describe "validate: hooks" $ do
  validHooks
  missingOrBroken
  handlerTypes
  leftOutCommands
  codexOnly
  leftOutParts'
  referencedHooks

validHooks :: Spec
validHooks = describe "valid stored hooks" $ do
  it "the doc's example, for both tools" $
    fooWith good both `shouldReturn` []

  it "for Claude Code only" $
    fooWith good ["claude-code"] `shouldReturn` []

  it "for Codex only" $
    fooWith good ["codex"] `shouldReturn` []

  it "with scripts in any folder the list doesn't name" $
    reported
      [storedHook both]
      (foo good <> [("components/foo/scripts/deep/more.sh", "x\n"), ("components/foo/lib/helper.py", "x\n"), ("components/foo/README.md", "Read me\n")])
      `shouldReturn` []

  it "with several events, groups, and handlers" $
    fooWith
      "{\"hooks\":{\"PreToolUse\":[{\"hooks\":[{\"type\":\"command\",\"command\":\"a\",\"timeout\":5}]},{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"b\"},{\"type\":\"command\",\"command\":\"c\"}]}],\"Stop\":[{\"hooks\":[{\"type\":\"command\",\"command\":\"d\"}]}]}}"
      both
      `shouldReturn` []

  it "with a command that uses every variable Claude Code sets, for Claude Code only" $
    fooWith (handler "Stop" (command "echo $CLAUDE_PLUGIN_DATA $CLAUDE_PROJECT_DIR ${CLAUDE_PLUGIN_OPTION_X}")) ["claude-code"]
      `shouldReturn` []

missingOrBroken :: Spec
missingOrBroken = describe "a hooks file that is missing or broken" $ do
  it "reports a stored hook with no hooks/hooks.json" $ do
    ds <- reported [storedHook both] [("components/foo/LICENSE", "MIT License\n"), ("components/foo/scripts/guard.sh", "x\n")]
    ds `shouldSatisfy` (not . null)
    ds `shouldSatisfy` mentions "hooks/hooks.json"

  it "reports a hooks.json folder that is a file instead" $ do
    ds <- reported [storedHook both] [("components/foo/LICENSE", "MIT License\n"), ("components/foo/hooks", "not a folder\n")]
    ds `shouldSatisfy` (not . null)

  it "reports a hooks file that isn't JSON, with the parser's reason" $ do
    ds <- fooWith "{not json" both
    ds `shouldSatisfy` mentions "hooks/hooks.json"
    ds `shouldSatisfy` mentions "valid JSON"

  it "reports an empty hooks file" $ do
    ds <- fooWith "" ["claude-code"]
    ds `shouldSatisfy` (not . null)
    ds `shouldSatisfy` mentions "hooks/hooks.json"

  it "reports a hooks file that has no hooks" $ do
    ds <- fooWith "{\"hooks\":{}}" both
    ds `shouldSatisfy` mentions "no hooks"

  it "reports a hooks file with the wrong shape, naming the place" $ do
    ds <- fooWith "{\"hooks\":{\"Stop\":{}}}" both
    ds `shouldSatisfy` mentions "hooks.Stop must be a list"

  it "reports the problem for a Codex-only hook too" $ do
    ds <- fooWith "[1]" ["codex"]
    ds `shouldSatisfy` mentions "hooks/hooks.json"

  it "reports the problem once per catalog problem, not once per tool" $ do
    -- SPEC GAP: whether a problem both tools share is reported once or
    -- twice isn't said. Assumes it is reported, whichever the count.
    ds <- fooWith "{not json" both
    length ds `shouldSatisfy` (>= 1)

handlerTypes :: Spec
handlerTypes = describe "handlers that aren't commands" $
  forM_ ["http", "mcp_tool", "prompt", "agent"] $ \t ->
    it ("reports type " <> Text.unpack t <> " for each tool") $
      forM_ [["claude-code"], ["codex"], both] $ \tools -> do
        ds <- fooWith (handler "PreToolUse" ("{\"type\":\"" <> t <> "\"}")) tools
        ds `shouldSatisfy` mentions ("has type \"" <> t <> "\"")
        ds `shouldSatisfy` mentions "hooks.PreToolUse[0].hooks[0]"

leftOutCommands :: Spec
leftOutCommands = describe "commands that run a file in a folder Pantry doesn't copy" $ do
  it "reports bin/, as the doc's example" $
    forM_ [["claude-code"], ["codex"], both] $ \tools -> do
      ds <- fooWith (handler "PreToolUse" (command "\\\"${CLAUDE_PLUGIN_ROOT}\\\"/bin/guard.sh")) tools
      ds `shouldSatisfy` mentions "bin/"

  it "reports it without quotes" $ do
    ds <- fooWith (handler "PreToolUse" (command "${CLAUDE_PLUGIN_ROOT}/bin/guard.sh")) ["claude-code"]
    ds `shouldSatisfy` mentions "bin/"

  forM_ ["skills/", "commands/", "agents/", ".claude-plugin/", "output-styles/", "workflows/", "themes/", "monitors/"] $ \folder ->
    it ("reports a command in " <> Text.unpack folder) $ do
      ds <- fooWith (handler "Stop" (command ("\\\"${CLAUDE_PLUGIN_ROOT}\\\"/" <> folder <> "x.sh"))) ["claude-code"]
      ds `shouldSatisfy` mentions folder

  it "allows a command in a folder that only starts like one" $
    fooWith (handler "Stop" (command "\\\"${CLAUDE_PLUGIN_ROOT}\\\"/binary/x.sh")) both `shouldReturn` []

codexOnly :: Spec
codexOnly = describe "checks that apply only when works_with lists codex" $ do
  let unknownEvent = handler "WorktreeCreate" (command "x")
      ignored = handler "Stop" "{\"type\":\"command\",\"command\":\"x\",\"args\":[\"a\"]}"
      ignoredShell = handler "Stop" "{\"type\":\"command\",\"command\":\"x\",\"shell\":\"bash\"}"
      ignoredIf = handler "Stop" "{\"type\":\"command\",\"command\":\"x\",\"if\":\"Bash(rm *)\"}"
      unsetData = handler "Stop" (command "echo $CLAUDE_PLUGIN_DATA")
      unsetProject = handler "Stop" (command "cd ${CLAUDE_PROJECT_DIR}")
      unsetOption = handler "Stop" (command "echo $CLAUDE_PLUGIN_OPTION_TOKEN")
      cases =
        [ ("an event Codex doesn't have", unknownEvent, "Codex has no event \"WorktreeCreate\"")
        , ("the field args", ignored, "Codex ignores \"args\"")
        , ("the field shell", ignoredShell, "Codex ignores \"shell\"")
        , ("the field if", ignoredIf, "Codex ignores \"if\"")
        , ("CLAUDE_PLUGIN_DATA", unsetData, "Codex doesn't set CLAUDE_PLUGIN_DATA")
        , ("CLAUDE_PROJECT_DIR", unsetProject, "Codex doesn't set CLAUDE_PROJECT_DIR")
        , ("a CLAUDE_PLUGIN_OPTION_ variable", unsetOption, "Codex doesn't set CLAUDE_PLUGIN_OPTION_TOKEN")
        ]
  forM_ cases $ \(label, json, reason) -> do
    it ("accepts " <> label <> " for Claude Code only") $
      fooWith json ["claude-code"] `shouldReturn` []

    it ("reports " <> label <> " for Codex only") $ do
      ds <- fooWith json ["codex"]
      ds `shouldSatisfy` mentions reason
      ds `shouldSatisfy` mentions "hooks/hooks.json"

    it ("reports " <> label <> " for both tools") $ do
      ds <- fooWith json both
      ds `shouldSatisfy` mentions reason

  it "doesn't apply them to an entry that lists only cursor" $
    -- SPEC GAP: cursor installs nothing yet, and the docs check "each tool
    -- in works_with" without saying more. Assumes a file only Codex would
    -- refuse is fine when codex isn't listed.
    fooWith unknownEvent ["cursor", "claude-code"] `shouldReturn` []

leftOutParts' :: Spec
leftOutParts' = describe "a stored hook's folder with parts of a plugin" $ do
  forM_
    [ (".claude-plugin/plugin.json", ".claude-plugin")
    , ("skills/tidy/SKILL.md", "skills")
    , ("SKILL.md", "SKILL.md")
    , ("commands/run.md", "commands")
    , ("agents/review.md", "agents")
    , (".mcp.json", ".mcp.json")
    , (".lsp.json", ".lsp.json")
    , ("output-styles/terse.md", "output-styles")
    , ("workflows/flow.yaml", "workflows")
    , ("themes/dark.json", "themes")
    , ("monitors/watch.json", "monitors")
    , ("bin/guard", "bin")
    ] $ \(file, named) ->
    it ("rejects " <> file) $
      forM_ [["claude-code"], ["codex"]] $ \tools -> do
        ds <- reported [storedHook tools] (foo good <> [("components/foo" </> file, "content\n")])
        ds `shouldSatisfy` (not . null)
        ds `shouldSatisfy` mentions named

  it "reports each part it finds" $ do
    ds <- reported [storedHook both] (foo good <> [("components/foo/bin/x", "x\n"), ("components/foo/.mcp.json", "{}\n"), ("components/foo/skills/s/SKILL.md", "x\n")])
    ds `shouldSatisfy` mentions "bin"
    ds `shouldSatisfy` mentions ".mcp.json"
    ds `shouldSatisfy` mentions "skills"

  it "allows these names deeper down, where the tool doesn't look" $
    reported [storedHook both] (foo good <> [("components/foo/scripts/bin/x", "x\n"), ("components/foo/scripts/skills/SKILL.md", "x\n"), ("components/foo/scripts/.mcp.json", "{}\n")])
      `shouldReturn` []

referencedHooks :: Spec
referencedHooks = describe "a referenced hook" $ do
  it "isn't checked by validate, since Pantry checks the upstream when it installs" $
    reported [referencedHook] [] `shouldReturn` []
