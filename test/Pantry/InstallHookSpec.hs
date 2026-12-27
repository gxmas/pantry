-- | Tests for installing, uninstalling, and checking hooks, written from
-- docs/installs.md, docs/cli.md ("pantry install", "pantry uninstall",
-- "pantry status"), docs/catalog-format.md ("Hook files"), and the
-- haddocks of "Pantry.Install" and "Pantry.Hook", not from any
-- implementation.
--
-- Scenes are real git repositories in a scratch directory, as in
-- "Pantry.InstallAgentSpec".
--
-- Where the docs are silent or disagree, a test carries a @SPEC GAP:@
-- comment that says what it assumes.
module Pantry.InstallHookSpec (spec) where

import Control.Monad (forM_, void)
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.AgentFixtures
import Pantry.Catalog (ComponentType (..), Tool (..))
import Pantry.Catalogs (removeCatalog)
import Pantry.Hook
import Pantry.HookFixtures
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Upgrade
import System.Directory (createDirectoryIfMissing, doesPathExist, removeFile)
import System.FilePath ((</>))
import Test.Hspec

-- ---------------------------------------------------------------------
-- Drivers

installFull :: Sc -> Env -> InstallRequest -> IO ([Installed], [HooksMoved])
installFull sc env r = do
  (_, items) <- planOk sc env r
  runInstall (scDirs sc) items >>= \case
    Right x -> pure x
    Left ps -> fail ("runInstall failed: " <> show ps)

-- | The catalog @official@ with the guard hook, both tools found.
guardBoth :: Sc -> IO Env
guardBoth sc = guardCatalog sc >> withTools sc

installGuard :: Sc -> Env -> IO ()
installGuard sc env = void (installOk sc env (req ["official/guard-rm"]))

isBad :: Tool -> (HookProblem -> Bool) -> InstallProblem -> Bool
isBad tool p = \case
  BadHooksFile _ t why -> t == tool && p why
  _ -> False

spec :: Spec
spec = do
  claudeInstallSpec
  codexInstallSpec
  recordSpec
  referencedSpec
  refusalSpec
  requiresSpec
  uninstallSpec
  statusSpec

-- ---------------------------------------------------------------------

claudeInstallSpec :: Spec
claudeInstallSpec = describe "installing a stored hook into Claude Code" $ do
  it "puts the hook in a folder of the skills folder, with a plugin.json of its own" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
      filesIn (claudeHookFolder sc "guard-rm")
        `shouldReturn` [".claude-plugin/plugin.json", "LICENSE", "hooks/hooks.json", "scripts/guard.sh"]
      BS.readFile (claudeHookFolder sc "guard-rm" </> ".claude-plugin" </> "plugin.json")
        `shouldReturn` pluginManifest "guard-rm"
      readUtf8 (claudeHookFolder sc "guard-rm" </> "hooks" </> "hooks.json") `shouldReturn` guardJson
      readUtf8 (claudeHookFolder sc "guard-rm" </> "LICENSE") `shouldReturn` mit
      readUtf8 (claudeHookFolder sc "guard-rm" </> "scripts" </> "guard.sh") `shouldReturn` "#!/bin/sh\nexit 0\n"

  it "writes plugin.json as {\"name\": ENTRY}" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
      b <- BS.readFile (claudeHookFolder sc "guard-rm" </> ".claude-plugin" </> "plugin.json")
      Aeson.decodeStrict b `shouldBe` Just (val "{\"name\":\"guard-rm\"}")

  -- The parts of a plugin that Claude Code loads can't be in a stored hook:
  -- the catalog fails validation, so they are tested with a referenced hook.
  it "copies the rest of the folder, in both tools, including a bin/ deeper down" $
    withScene $ \sc -> do
      let extra = [("components/guard-rm/README.md", "Read me\n"), ("components/guard-rm/scripts/bin/inner", "kept\n")]
      void $ addRaw sc "official" [plainA (hookE "guard-rm")] (storedHookFiles "guard-rm" guardJson <> extra)
      env <- withTools sc
      _ <- installOk sc env (req ["official/guard-rm"])
      want <- pure [".claude-plugin/plugin.json", "LICENSE", "README.md", "hooks/hooks.json", "scripts/bin/inner", "scripts/guard.sh"]
      filesIn (claudeHookFolder sc "guard-rm") `shouldReturn` want
      -- The manifest is Pantry's, not the catalog's.
      BS.readFile (claudeHookFolder sc "guard-rm" </> ".claude-plugin" </> "plugin.json")
        `shouldReturn` pluginManifest "guard-rm"
      filesIn (codexHookFolder sc "guard-rm")
        `shouldReturn` ["LICENSE", "README.md", "hooks/hooks.json", "scripts/bin/inner", "scripts/guard.sh"]

  it "doesn't touch Codex's files when installing only into Claude Code" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
      readUtf8 (codexHooksJson sc) `shouldReturn` userHooksJson
      doesPathExist (codexHooksJson sc <> ".pantry-backup") `shouldReturn` False
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` False

  it "never writes settings.json" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      doesPathExist (home sc </> ".claude" </> "settings.json") `shouldReturn` False

  it "installs into $CLAUDE_CONFIG_DIR/skills when it's set" $
    withScene $ \sc -> do
      guardCatalog sc
      let cfg = scRoot sc </> "claude-cfg"
      createDirectoryIfMissing True cfg
      _ <- installOk sc (bareEnv sc) {envClaudeConfigDir = Just cfg} (req ["official/guard-rm"])
      doesPathExist (cfg </> "skills" </> "guard-rm" </> ".claude-plugin" </> "plugin.json") `shouldReturn` True

  it "doesn't need a Codex hooks.json, and makes none" $
    withScene $ \sc -> do
      guardCatalog sc
      env <- withClaudeOnly sc
      installGuard sc env
      doesPathExist (codexHooksJson sc) `shouldReturn` False

codexInstallSpec :: Spec
codexInstallSpec = describe "installing a stored hook into Codex" $ do
  it "puts the hook in CODEX_HOME/pantry/hooks/ENTRY, without plugin.json" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      filesIn (codexHookFolder sc "guard-rm") `shouldReturn` ["LICENSE", "hooks/hooks.json", "scripts/guard.sh"]
      doesPathExist (codexSkills sc </> "guard-rm") `shouldReturn` False

  it "adds the group to a new hooks.json, with the export before the command as written" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o
        `shouldBe` [ matchGroup "Bash" $
                       "export CLAUDE_PLUGIN_ROOT='"
                         <> Text.pack (codexHookFolder sc "guard-rm")
                         <> "'; \"${CLAUDE_PLUGIN_ROOT}\"/scripts/guard.sh"
                   ]
      doesPathExist (codexHooksJson sc <> ".pantry-backup") `shouldReturn` False

  it "appends to the user's groups, leaving theirs first and untouched, and copies the old file to a backup" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      (_, moved) <- installFull sc env (onTool Codex ["official/guard-rm"])
      moved `shouldBe` []
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [userPre, guardInCodex sc]
      groupsAt "Stop" o `shouldBe` [cmdGroup "user-stop"]
      KeyMap.lookup "note" o `shouldBe` Just (Aeson.String "mine")
      readUtf8 (codexHooksJson sc <> ".pantry-backup") `shouldReturn` userHooksJson

  it "adds a new event after the user's events" $
    withScene $ \sc -> do
      void $
        addRaw
          sc
          "official"
          [plainA (hookE "starter")]
          (storedHookFiles "starter" (oneHandler "SessionStart" (cmd "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/guard.sh")))
      env <- withTools sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool Codex ["official/starter"])
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "SessionStart" o
        `shouldBe` [cmdGroup (codexCmd sc "starter" "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/guard.sh")]
      groupsAt "PreToolUse" o `shouldBe` [userPre]

  it "adds every group of a hook with several events" $
    withScene $ \sc -> do
      void $ addRaw sc "official" [plainA (hookE "multi")] (storedHookFiles "multi" guardJsonV2)
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/multi"])
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash|Write" (codexCmd sc "multi" guardCmd)]
      length (groupsAt "SessionStart" o) `shouldBe` 1

  it "keeps the user.s group first when two hooks install together" $
    withScene $ \sc -> do
      void $
        addRaw
          sc
          "official"
          [plainA (hookE "one"), plainA (hookE "two")]
          (storedHookFiles "one" guardJson <> storedHookFiles "two" guardJson)
      env <- withTools sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool Codex ["official/one", "official/two"])
      o <- readJsonFile (codexHooksJson sc)
      length (groupsAt "PreToolUse" o) `shouldBe` 3
      take 1 (groupsAt "PreToolUse" o) `shouldBe` [userPre]

  it "uses $CODEX_HOME for the folder and hooks.json" $
    withScene $ \sc -> do
      guardCatalog sc
      let ch = scRoot sc </> "codex-home"
      createDirectoryIfMissing True ch
      _ <- installOk sc (bareEnv sc) {envCodexHome = Just ch} (req ["official/guard-rm"])
      doesPathExist (ch </> "pantry" </> "hooks" </> "guard-rm" </> "hooks" </> "hooks.json") `shouldReturn` True
      o <- readJsonFile (ch </> "hooks.json")
      groupsAt "PreToolUse" o
        `shouldBe` [matchGroup "Bash" (codexPrefix (ch </> "pantry" </> "hooks" </> "guard-rm") <> guardCmd)]

  it "quotes a folder with a space or a quote so the shell reads it back" $
    withScene $ \sc -> do
      guardCatalog sc
      let ch = scRoot sc </> "it's a home"
      createDirectoryIfMissing True ch
      _ <- installOk sc (bareEnv sc) {envCodexHome = Just ch} (onTool Codex ["official/guard-rm"])
      o <- readJsonFile (ch </> "hooks.json")
      groupsAt "PreToolUse" o
        `shouldBe` [matchGroup "Bash" (codexPrefix (ch </> "pantry" </> "hooks" </> "guard-rm") <> guardCmd)]

  it "keeps the other fields of a handler as written, such as the timeout" $
    withScene $ \sc -> do
      let json = oneHandler "Stop" "{\"type\":\"command\",\"command\":\"x\",\"timeout\":7,\"statusMessage\":\"m\"}"
      void $ addRaw sc "official" [plainA (hookE "timed")] (storedHookFiles "timed" json)
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/timed"])
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "Stop" o
        `shouldBe` [ val $
                       "{\"hooks\":[{\"type\":\"command\",\"command\":"
                         <> Text.pack (show (Text.unpack (codexCmd sc "timed" "x")))
                         <> ",\"timeout\":7,\"statusMessage\":\"m\"}]}"
                   ]

  it "installs into both tools with one command" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` True
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` True

-- ---------------------------------------------------------------------

recordSpec :: Spec
recordSpec = describe "the install record of a hook" $ do
  it "has type hook, and hooks only for Codex" $
    withScene $ \sc -> do
      env <- guardBoth sc
      (installed, _) <- installFull sc env (req ["official/guard-rm"])
      claude <- recordOf sc "guard-rm" ClaudeCode
      codex <- recordOf sc "guard-rm" Codex
      installedType claude `shouldBe` Hook
      installedType codex `shouldBe` Hook
      installedHooks claude `shouldBe` Nothing
      installedHooks codex `shouldBe` Just [("PreToolUse", [guardInCodex sc])]
      length installed `shouldBe` 2

  it "records the folders and the hashes of the files Pantry copied and wrote" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      claude <- recordOf sc "guard-rm" ClaudeCode
      codex <- recordOf sc "guard-rm" Codex
      installedFolder claude `shouldBe` claudeHookFolder sc "guard-rm"
      installedFolder codex `shouldBe` codexHookFolder sc "guard-rm"
      Map.keys (installedFiles claude)
        `shouldBe` [".claude-plugin/plugin.json", "LICENSE", "hooks/hooks.json", "scripts/guard.sh"]
      Map.keys (installedFiles codex) `shouldBe` ["LICENSE", "hooks/hooks.json", "scripts/guard.sh"]
      shaJson <- shaOfText guardJson
      Map.lookup "hooks/hooks.json" (installedFiles claude) `shouldBe` Just shaJson
      Map.lookup "hooks/hooks.json" (installedFiles codex) `shouldBe` Just shaJson
      Map.lookup "LICENSE" (installedFiles codex) `shouldBe` Just shaMit
      shaManifest <- shaOfText "{\"name\": \"guard-rm\"}\n"
      -- SPEC GAP: the manifest's exact spacing isn't fixed by the docs, so
      -- its hash is checked against the file, not a literal.
      shaFile <- shaOfText =<< readUtf8 (claudeHookFolder sc "guard-rm" </> ".claude-plugin" </> "plugin.json")
      Map.lookup ".claude-plugin/plugin.json" (installedFiles claude) `shouldBe` Just shaFile
      shaManifest `shouldSatisfy` isHex64

  it "reads back what the install returned" $
    withScene $ \sc -> do
      env <- guardBoth sc
      (installed, _) <- installFull sc env (req ["official/guard-rm"])
      readInstalls (scDirs sc) >>= (`shouldMatchList` installed)

  it "writes hooks as one line of JSON in the record file, for Codex only" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      record <- readUtf8 (installRecordFile (scDirs sc))
      let ls = Text.lines record
      length [l | l <- ls, "hooks: " `Text.isPrefixOf` Text.stripStart l] `shouldBe` 1
      length [l | l <- ls, "type: hook" `Text.isInfixOf` l] `shouldBe` 2

  it "records a hook installed from a catalog commit, and no source commit for a stored one" $
    withScene $ \sc -> do
      (_, commit) <- addRaw sc "official" [plainA (hookE "guard-rm")] (storedHookFiles "guard-rm" guardJson)
      env <- withTools sc
      installGuard sc env
      r <- recordOf sc "guard-rm" Codex
      installedCatalogCommit r `shouldBe` Just commit
      installedSourceCommit r `shouldBe` Nothing

  it "shows the folders of both tools in the plan" $
    withScene $ \sc -> do
      env <- guardBoth sc
      (_, items) <- planOk sc env (req ["official/guard-rm"])
      map planTools items `shouldBe` [[ClaudeCode, Codex]]
      map planFolders items `shouldBe` [[claudeHookFolder sc "guard-rm", codexHookFolder sc "guard-rm"]]
      let out = renderPlan items
      out `shouldSatisfy` Text.isInfixOf "install official/guard-rm"
      out `shouldSatisfy` Text.isInfixOf (Text.pack (claudeHookFolder sc "guard-rm") <> " (claude-code)")
      out `shouldSatisfy` Text.isInfixOf (Text.pack (codexHookFolder sc "guard-rm") <> " (codex)")

-- ---------------------------------------------------------------------
-- Referenced hooks

hookUpstream :: Sc -> IO Up
hookUpstream sc = do
  (dir, c1) <-
    mkRepo
      sc
      "hook-upstream"
      [ ("LICENSE", "Upstream license\n")
      , ("plugin/.claude-plugin/plugin.json", "{\"name\":\"upstream-name\",\"version\":\"1\"}\n")
      , ("plugin/hooks/hooks.json", guardJson)
      , ("plugin/scripts/guard.sh", "#!/bin/sh\nexit 0\n")
      , ("plugin/README.md", "Read me\n")
      , ("plugin/skills/tidy/SKILL.md", skillMd "tidy")
      , ("plugin/agents/rev.md", agentMd "rev")
      , ("plugin/commands/run.md", "run\n")
      , ("plugin/.mcp.json", "{}\n")
      , ("plugin/bin/tool", "#!/bin/sh\n")
      , ("badbin/hooks/hooks.json", oneHandler "PreToolUse" (cmd "\"${CLAUDE_PLUGIN_ROOT}\"/bin/tool"))
      , ("badbin/bin/tool", "#!/bin/sh\n")
      , ("nohooks/scripts/x.sh", "x\n")
      , ("badjson/hooks/hooks.json", "{oops")
      , ("codexbad/hooks/hooks.json", oneHandler "WorktreeCreate" (cmd "x"))
      , ("httphook/hooks/hooks.json", oneHandler "Stop" "{\"type\":\"http\",\"url\":\"u\"}")
      ]
  pure (Up dir c1)

refHook :: Up -> [Text] -> Text -> Text -> E
refHook up tools n path = (referenced n (upstreamUrl (upDir up)) path (upC1 up)) {eType = "hook", eTools = tools}

referencedCatalog :: Sc -> IO Up
referencedCatalog sc = do
  up <- hookUpstream sc
  void $
    addRaw
      sc
      "official"
      ( map
          plainA
          [ refHook up both' "up-hook" "plugin"
          , refHook up both' "up-badbin" "badbin"
          , refHook up both' "up-nohooks" "nohooks"
          , refHook up both' "up-badjson" "badjson"
          , refHook up both' "up-codexbad" "codexbad"
          , refHook up ["claude-code"] "up-codexbad-claude" "codexbad"
          , refHook up both' "up-http" "httphook"
          ]
      )
      []
  pure up
  where
    both' = ["claude-code", "codex"]

referencedSpec :: Spec
referencedSpec = describe "a referenced hook" $ do
  it "copies only the hooks and the files they run, for Claude Code" $
    withScene $ \sc -> do
      up <- referencedCatalog sc
      env <- withTools sc
      installed <- installOk sc env (onTool ClaudeCode ["official/up-hook"])
      filesIn (claudeHookFolder sc "up-hook")
        `shouldReturn` [".claude-plugin/plugin.json", "LICENSE", "README.md", "hooks/hooks.json", "scripts/guard.sh"]
      BS.readFile (claudeHookFolder sc "up-hook" </> ".claude-plugin" </> "plugin.json")
        `shouldReturn` pluginManifest "up-hook"
      map installedSourceCommit installed `shouldBe` [Just (upC1 up)]
      map installedType installed `shouldBe` [Hook]

  it "copies the same without plugin.json for Codex, and adds the groups" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/up-hook"])
      filesIn (codexHookFolder sc "up-hook") `shouldReturn` ["LICENSE", "README.md", "hooks/hooks.json", "scripts/guard.sh"]
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash" (codexCmd sc "up-hook" guardCmd)]

  it "refuses a hook that runs a file in bin/, for each tool" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withTools sc
      ps <- planProblems sc env (req ["official/up-badbin"])
      let rl = \case RunsLeftOut _ "bin/" -> True; _ -> False
      length ps `shouldBe` 2
      ps `shouldSatisfy` any (isBad ClaudeCode rl)
      ps `shouldSatisfy` any (isBad Codex rl)
      forM_ ps $ \case
        BadHooksFile n _ (RunsLeftOut w _) -> (n, w) `shouldBe` ("official/up-badbin", "hooks.PreToolUse[0].hooks[0]")
        other -> expectationFailure ("unexpected problem: " <> show other)
      doesPathExist (claudeHookFolder sc "up-badbin") `shouldReturn` False

  it "refuses a referenced hook with no hooks/hooks.json" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withTools sc
      ps <- planProblems sc env (req ["official/up-nohooks"])
      ps `shouldSatisfy` elem (NoHooksFile "official/up-nohooks")

  it "refuses a hooks file that isn't JSON" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withTools sc
      ps <- planProblems sc env (req ["official/up-badjson"])
      let nj = \case NotJson _ -> True; _ -> False
      ps `shouldSatisfy` any (isBad ClaudeCode nj)
      ps `shouldSatisfy` any (isBad Codex nj)

  it "refuses a handler that isn't a command" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withClaudeOnly sc
      planProblems sc env (req ["official/up-http"])
        `shouldReturn` [BadHooksFile "official/up-http" ClaudeCode (NotCommand "hooks.Stop[0].hooks[0]" "http")]

  it "refuses what only Codex rejects, for Codex only, and installs the rest with --tool claude-code" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withTools sc
      planProblems sc env (req ["official/up-codexbad"])
        `shouldReturn` [BadHooksFile "official/up-codexbad" Codex (NoSuchEvent "WorktreeCreate")]
      planProblems sc env (onTool Codex ["official/up-codexbad"])
        `shouldReturn` [BadHooksFile "official/up-codexbad" Codex (NoSuchEvent "WorktreeCreate")]
      _ <- installOk sc env (onTool ClaudeCode ["official/up-codexbad"])
      doesPathExist (claudeHookFolder sc "up-codexbad") `shouldReturn` True
      doesPathExist (codexHooksJson sc) `shouldReturn` False

  it "installs a hook for Claude Code that works_with lists only claude-code, though Codex would refuse it" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/up-codexbad-claude"])
      doesPathExist (claudeHookFolder sc "up-codexbad-claude") `shouldReturn` True
      doesPathExist (codexHookFolder sc "up-codexbad-claude") `shouldReturn` False

  it "installs nothing for any entry when one hook is refused" $
    withScene $ \sc -> do
      _ <- referencedCatalog sc
      env <- withTools sc
      _ <- planProblems sc env (req ["official/up-hook", "official/up-badbin"])
      doesPathExist (claudeHookFolder sc "up-hook") `shouldReturn` False
      doesPathExist (codexHooksJson sc) `shouldReturn` False

-- ---------------------------------------------------------------------

refusalSpec :: Spec
refusalSpec = describe "refusing a stored hook" $ do
  it "refuses a referenced hook with no license anywhere" $
    withScene $ \sc -> do
      (dir, c1) <- mkRepo sc "bare-hook-upstream" [("plugin/hooks/hooks.json", guardJson)]
      void $ addRaw sc "official" [plainA ((referenced "nolic" (upstreamUrl dir) "plugin" c1) {eType = "hook"})] []
      env <- withTools sc
      ps <- planProblems sc env (req ["official/nolic"])
      ps `shouldSatisfy` any (\case NoLicense "official/nolic" _ -> True; _ -> False)

  describe "Codex's hooks.json that Pantry can't read" $ do
    let broken =
          [ ("isn't JSON", "{oops", \case NotJson _ -> True; _ -> False)
          , ("isn't an object", "[]", \case WrongShape _ "an object" -> True; _ -> False)
          , ("has a hooks field that isn't an object", "{\"hooks\":[]}", (== WrongShape "hooks" "an object"))
          , ("maps an event to something that isn't a list", "{\"hooks\":{\"Stop\":\"x\"}}", (== WrongShape "hooks.Stop" "a list"))
          ]
    forM_ broken $ \(label, content, why) -> do
      it ("refuses to install into Codex when it " <> label <> ", and leaves it as it was") $
        withScene $ \sc -> do
          env <- guardBoth sc
          writeUtf8 (codexHooksJson sc) content
          ps <- planProblems sc env (onTool Codex ["official/guard-rm"])
          case ps of
            [BadCodexHooks path p] -> do
              path `shouldBe` codexHooksJson sc
              p `shouldSatisfy` why
            other -> expectationFailure ("unexpected problems: " <> show other)
          readUtf8 (codexHooksJson sc) `shouldReturn` content
          doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` False
          doesPathExist (codexHooksJson sc <> ".pantry-backup") `shouldReturn` False

    it "also refuses when installing into both tools, and installs nothing" $
      withScene $ \sc -> do
        env <- guardBoth sc
        writeUtf8 (codexHooksJson sc) "{oops"
        ps <- planProblems sc env (req ["official/guard-rm"])
        ps `shouldSatisfy` any (\case BadCodexHooks _ _ -> True; _ -> False)
        doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` False

    it "installs into Claude Code anyway, since the file isn't its" $
      withScene $ \sc -> do
        env <- guardBoth sc
        writeUtf8 (codexHooksJson sc) "{oops"
        _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
        doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` True
        readUtf8 (codexHooksJson sc) `shouldReturn` "{oops"

    it "doesn't check hooks.json when the entry is a skill" $
      withScene $ \sc -> do
        void $ addRaw sc "official" [plainA (stored "restate")] [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")]
        env <- withTools sc
        writeUtf8 (codexHooksJson sc) "{oops"
        _ <- installOk sc env (req ["official/restate"])
        readUtf8 (codexHooksJson sc) `shouldReturn` "{oops"

    it "accepts a hooks.json that holds events and handlers the hook rules would reject, since they're the user's" $
      withScene $ \sc -> do
        env <- guardBoth sc
        writeUtf8 (codexHooksJson sc) "{\"hooks\":{\"MadeUp\":[{\"hooks\":[{\"type\":\"http\",\"args\":[]}]}]}}"
        _ <- installOk sc env (onTool Codex ["official/guard-rm"])
        o <- readJsonFile (codexHooksJson sc)
        length (groupsAt "MadeUp" o) `shouldBe` 1
        groupsAt "PreToolUse" o `shouldBe` [guardInCodex sc]

  describe "the target folder" $ do
    it "refuses a folder Pantry didn't install, for Codex, and --force replaces it" $
      withScene $ \sc -> do
        env <- guardBoth sc
        createDirectoryIfMissing True (codexHookFolder sc "guard-rm")
        writeUtf8 (codexHookFolder sc "guard-rm" </> "mine.txt") "mine\n"
        planProblems sc env (onTool Codex ["official/guard-rm"])
          `shouldReturn` [FolderNotOurs (codexHookFolder sc "guard-rm")]
        _ <- installOk sc env (InstallRequest ["official/guard-rm"] (Just Codex) True)
        filesIn (codexHookFolder sc "guard-rm") `shouldReturn` ["LICENSE", "hooks/hooks.json", "scripts/guard.sh"]

    it "refuses a plain folder of the same name in the skills folder for Claude Code" $
      withScene $ \sc -> do
        env <- guardBoth sc
        createDirectoryIfMissing True (claudeHookFolder sc "guard-rm")
        planProblems sc env (onTool ClaudeCode ["official/guard-rm"])
          `shouldReturn` [FolderNotOurs (claudeHookFolder sc "guard-rm")]

-- ---------------------------------------------------------------------

requiresSpec :: Spec
requiresSpec = describe "requires and hooks" $ do
  let needy = (stored "needs-guard") {eRequires = ["guard-rm"]}
      files = storedHookFiles "guard-rm" guardJson <> [("components/needs-guard/LICENSE", mit), ("components/needs-guard/SKILL.md", skillMd "needs-guard")]
      setup sc = void $ addRaw sc "official" [plainA (hookE "guard-rm"), plainA needy] files

  it "counts a hook as installable, so a skill that requires it needs it installed" $
    withScene $ \sc -> do
      setup sc
      env <- withClaudeOnly sc
      planProblems sc env (req ["official/needs-guard"])
        `shouldReturn` [MissingRequires "official/needs-guard" (Just ClaudeCode) ["guard-rm"]]

  it "is satisfied by naming the hook in the same command" $
    withScene $ \sc -> do
      setup sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/needs-guard", "official/guard-rm"])
      doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` True

  it "is satisfied by a hook installed earlier for the same tool" $
    withScene $ \sc -> do
      setup sc
      env <- withTools sc
      _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
      _ <- installOk sc env (onTool ClaudeCode ["official/needs-guard"])
      doesPathExist (claudeSkills sc </> "needs-guard") `shouldReturn` True

  it "isn't satisfied by the hook installed for another tool" $
    withScene $ \sc -> do
      setup sc
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      planProblems sc env (onTool ClaudeCode ["official/needs-guard"])
        `shouldReturn` [MissingRequires "official/needs-guard" (Just ClaudeCode) ["guard-rm"]]

  it "lets a hook require a skill" $
    withScene $ \sc -> do
      let hook = (hookE "guard-rm") {eRequires = ["restate"]}
      void $
        addRaw
          sc
          "official"
          [plainA hook, plainA (stored "restate")]
          (storedHookFiles "guard-rm" guardJson <> [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")])
      env <- withClaudeOnly sc
      planProblems sc env (req ["official/guard-rm"])
        `shouldReturn` [MissingRequires "official/guard-rm" (Just ClaudeCode) ["restate"]]

-- ---------------------------------------------------------------------

uninstallFull :: Sc -> UninstallRequest -> IO ([Uninstalled], [HooksMoved])
uninstallFull sc r =
  uninstall (scDirs sc) r >>= \case
    Right x -> pure x
    Left ps -> fail ("uninstall failed: " <> show ps)

userPost :: Aeson.Value
userPost = cmdGroup "user-after"

uninstallSpec :: Spec
uninstallSpec = describe "uninstalling a hook" $ do
  it "removes the Claude Code folder, and leaves hooks.json alone" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
      (done, moved) <- uninstallFull sc (ureq ["official/guard-rm"])
      done `shouldBe` [Uninstalled "official/guard-rm" [ClaudeCode] Nothing]
      moved `shouldBe` []
      doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` False
      readUtf8 (codexHooksJson sc) `shouldReturn` userHooksJson
      readInstalls (scDirs sc) `shouldReturn` []

  it "removes the Codex folder and exactly the recorded groups, leaving the user's" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (req ["official/guard-rm"])
      (done, moved) <- uninstallFull sc (ureq ["official/guard-rm"])
      done `shouldBe` [Uninstalled "official/guard-rm" [ClaudeCode, Codex] Nothing]
      moved `shouldBe` []
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` False
      doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` False
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [userPre]
      groupsAt "Stop" o `shouldBe` [cmdGroup "user-stop"]
      KeyMap.lookup "note" o `shouldBe` Just (Aeson.String "mine")
      readInstalls (scDirs sc) `shouldReturn` []

  it "copies hooks.json to the backup before it changes it" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      prior <- readUtf8 (codexHooksJson sc)
      _ <- uninstallFull sc (ureq ["official/guard-rm"])
      readUtf8 (codexHooksJson sc <> ".pantry-backup") `shouldReturn` prior

  it "reports the user's later groups of the same event as moved" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      editGroups (codexHooksJson sc) "PreToolUse" (<> [userPost, cmdGroup "user-after-2"])
      (_, moved) <- uninstallFull sc (ureq ["official/guard-rm"])
      moved `shouldBe` [HooksMoved "PreToolUse" 2]
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [userPre, userPost, cmdGroup "user-after-2"]

  it "doesn't count the user's groups of other events, or earlier ones" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      editGroups (codexHooksJson sc) "Stop" (<> [userPost])
      (_, moved) <- uninstallFull sc (ureq ["official/guard-rm"])
      moved `shouldBe` []

  it "reports moved groups for each event of a hook with several events" $
    withScene $ \sc -> do
      void $ addRaw sc "official" [plainA (hookE "multi")] (storedHookFiles "multi" guardJsonV2)
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/multi"])
      editGroups (codexHooksJson sc) "PreToolUse" (<> [userPost])
      editGroups (codexHooksJson sc) "SessionStart" (<> [userPost, userPost])
      (_, moved) <- uninstallFull sc (ureq ["official/multi"])
      sort [(e, n) | HooksMoved e n <- moved] `shouldBe` [("PreToolUse", 1), ("SessionStart", 2)]

  it "removes only the groups of the named hook when two hooks are installed" $
    withScene $ \sc -> do
      void $
        addRaw sc "official" [plainA (hookE "one"), plainA (hookE "two")] (storedHookFiles "one" guardJson <> storedHookFiles "two" guardJson)
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/one", "official/two"])
      (_, moved) <- uninstallFull sc (ureq ["official/one"])
      -- The second hook's group was after the first's, so it moved up.
      moved `shouldBe` [HooksMoved "PreToolUse" 1]
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash" (codexCmd sc "two" guardCmd)]
      doesPathExist (codexHookFolder sc "two") `shouldReturn` True

  it "refuses with FolderDiffers and HooksChanged when a group was edited, and removes nothing" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      editGroups (codexHooksJson sc) "PreToolUse" (map (const (matchGroup "Edited" (codexCmd sc "guard-rm" guardCmd))))
      prior <- readUtf8 (codexHooksJson sc)
      uninstallProblems sc (ureq ["official/guard-rm"])
        `shouldReturn` [FolderDiffers (codexHookFolder sc "guard-rm") [HooksChanged (codexHooksJson sc) "PreToolUse"]]
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` True
      doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` True
      readUtf8 (codexHooksJson sc) `shouldReturn` prior
      length <$> readInstalls (scDirs sc) `shouldReturn` 2

  it "refuses when the group was removed from hooks.json" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      editGroups (codexHooksJson sc) "PreToolUse" (const [])
      uninstallProblems sc (ureq ["official/guard-rm"])
        `shouldReturn` [FolderDiffers (codexHookFolder sc "guard-rm") [HooksChanged (codexHooksJson sc) "PreToolUse"]]

  it "refuses when hooks.json is gone" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      removeFile (codexHooksJson sc)
      uninstallProblems sc (ureq ["official/guard-rm"])
        `shouldReturn` [FolderDiffers (codexHookFolder sc "guard-rm") [HooksChanged (codexHooksJson sc) "PreToolUse"]]

  it "lists changed files and changed groups together, files sorted by path" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      writeUtf8 (codexHookFolder sc "guard-rm" </> "scripts" </> "guard.sh") "edited\n"
      editGroups (codexHooksJson sc) "PreToolUse" (const [])
      ps <- uninstallProblems sc (ureq ["official/guard-rm"])
      case ps of
        [FolderDiffers folder changes] -> do
          folder `shouldBe` codexHookFolder sc "guard-rm"
          changes `shouldMatchList` [FileChanged "scripts/guard.sh", HooksChanged (codexHooksJson sc) "PreToolUse"]
        other -> expectationFailure ("unexpected problems: " <> show other)

  it "refuses for an edited file of a hook with its groups intact" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      writeUtf8 (codexHookFolder sc "guard-rm" </> "scripts" </> "guard.sh") "edited\n"
      uninstallProblems sc (ureq ["official/guard-rm"])
        `shouldReturn` [FolderDiffers (codexHookFolder sc "guard-rm") [FileChanged "scripts/guard.sh"]]

  it "removes every group with the prefix with --force, even edited ones, and the user's stay" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (req ["official/guard-rm"])
      editGroups
        (codexHooksJson sc)
        "PreToolUse"
        (map (\g -> if g == guardInCodex sc then matchGroup "Edited" (codexCmd sc "guard-rm" guardCmd) else g))
      (done, _) <- uninstallFull sc (UninstallRequest ["official/guard-rm"] Nothing True)
      done `shouldBe` [Uninstalled "official/guard-rm" [ClaudeCode, Codex] Nothing]
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` False
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [userPre]

  it "removes every prefixed group with --force when hooks.json is gone" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      removeFile (codexHooksJson sc)
      (done, _) <- uninstallFull sc (UninstallRequest ["official/guard-rm"] Nothing True)
      done `shouldBe` [Uninstalled "official/guard-rm" [ClaudeCode, Codex] Nothing]
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` False

  it "leaves another hook's groups alone with --force, though its folder name starts the same" $
    withScene $ \sc -> do
      void $
        addRaw sc "official" [plainA (hookE "guard"), plainA (hookE "guard-two")] (storedHookFiles "guard" guardJson <> storedHookFiles "guard-two" guardJson)
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/guard", "official/guard-two"])
      _ <- uninstallFull sc (UninstallRequest ["official/guard"] Nothing True)
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash" (codexCmd sc "guard-two" guardCmd)]

  it "refuses when hooks.json isn't a hooks file Codex reads, and removes nothing" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      writeUtf8 (codexHooksJson sc) "{oops"
      ps <- uninstallProblems sc (ureq ["official/guard-rm"])
      case ps of
        [UninstallBadCodexHooks path (NotJson _)] -> path `shouldBe` codexHooksJson sc
        other -> expectationFailure ("unexpected problems: " <> show other)
      readUtf8 (codexHooksJson sc) `shouldReturn` "{oops"
      doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` True

  it "removes only the Codex part with --tool codex" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      (done, _) <- uninstallFull sc (UninstallRequest ["official/guard-rm"] (Just Codex) False)
      done `shouldBe` [Uninstalled "official/guard-rm" [Codex] Nothing]
      doesPathExist (claudeHookFolder sc "guard-rm") `shouldReturn` True
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` False

  it "removes the record entry and the groups when the Codex folder is already gone" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      -- SPEC GAP: "When the installed folder is already gone, Pantry removes
      -- the entry from the record." Whether the groups go too isn't said;
      -- the recorded groups are Pantry's, so this assumes they do.
      removeFile (codexHookFolder sc "guard-rm" </> "scripts" </> "guard.sh")
      (done, _) <- uninstallFull sc (UninstallRequest ["official/guard-rm"] Nothing True)
      done `shouldBe` [Uninstalled "official/guard-rm" [Codex] Nothing]
      readInstalls (scDirs sc) `shouldReturn` []

  it "works after the catalog is removed, from the record alone" $
    withScene $ \sc -> do
      env <- guardBoth sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      installGuard sc env
      void (removeCatalog (scDirs sc) "official")
      (done, _) <- uninstallFull sc (ureq ["guard-rm"])
      done `shouldBe` [Uninstalled "official/guard-rm" [ClaudeCode, Codex] Nothing]
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [userPre]

-- ---------------------------------------------------------------------

statusSpec :: Spec
statusSpec = describe "status of a hook" $ do
  it "is up to date right after the install, for each tool" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      statusFor sc "official/guard-rm" ClaudeCode `shouldReturn` (UpToDate, [])
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpToDate, [])

  it "is changed for Codex when its group was edited, and not for Claude Code" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      editGroups (codexHooksJson sc) "PreToolUse" (map (const (matchGroup "Edited" (codexCmd sc "guard-rm" guardCmd))))
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpToDate, [HooksChanged (codexHooksJson sc) "PreToolUse"])
      statusFor sc "official/guard-rm" ClaudeCode `shouldReturn` (UpToDate, [])

  it "is changed when its group was removed from hooks.json" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      editGroups (codexHooksJson sc) "PreToolUse" (const [])
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpToDate, [HooksChanged (codexHooksJson sc) "PreToolUse"])

  it "is changed when hooks.json is gone" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      removeFile (codexHooksJson sc)
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpToDate, [HooksChanged (codexHooksJson sc) "PreToolUse"])

  it "stays up to date when the user adds groups of their own, before or after" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      editGroups (codexHooksJson sc) "PreToolUse" (\gs -> userPre : gs <> [userPost])
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpToDate, [])

  it "shows the changed state in the status table" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      editGroups (codexHooksJson sc) "PreToolUse" (const [])
      ss <- statusesOf sc
      let out = renderStatus ss
      out `shouldSatisfy` Text.isInfixOf "changed"
      length [l | l <- Text.lines out, "changed" `Text.isInfixOf` l] `shouldBe` 1

  it "has an update after the hooks file changes in the catalog, for both tools" $
    withScene $ \sc -> do
      env <- guardBoth sc
      installGuard sc env
      _ <- bumpCat sc "official" [("components/guard-rm/hooks/hooks.json", guardJsonV2)]
      statusFor sc "official/guard-rm" ClaudeCode `shouldReturn` (UpdateAvailable, [])
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpdateAvailable, [])

  it "doesn't care about hooks.json for a hook installed only into Claude Code" $
    withScene $ \sc -> do
      env <- guardBoth sc
      _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
      writeUtf8 (codexHooksJson sc) "{oops"
      statusFor sc "official/guard-rm" ClaudeCode `shouldReturn` (UpToDate, [])
