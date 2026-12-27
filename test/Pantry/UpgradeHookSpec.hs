-- | Tests for @pantry upgrade@ on hooks, written from docs/installs.md
-- ("Upgrading", "Uninstalling"), docs/cli.md ("pantry upgrade"), and the
-- haddocks of "Pantry.Upgrade", "Pantry.Install", and "Pantry.Hook", not
-- from any implementation.
--
-- Where the docs are silent or disagree, a test carries a @SPEC GAP:@
-- comment that says what it assumes.
module Pantry.UpgradeHookSpec (spec) where

import Control.Monad (void)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Pantry.AgentFixtures
import Pantry.Catalog (Tool (..))
import Pantry.Hook
import Pantry.HookFixtures
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Upgrade
import System.Directory (doesPathExist, removeFile)
import System.FilePath ((</>))
import Test.Hspec

-- | The catalog @official@ with the guard hook, installed into both tools.
installed2 :: Sc -> IO Env
installed2 sc = do
  guardCatalog sc
  env <- withTools sc
  _ <- installOk sc env (req ["official/guard-rm"])
  pure env

-- | Plans and runs an upgrade, returning what moved.
upgradeFull :: Sc -> [Text] -> Bool -> IO ([UpgradeNote], [Installed], [HooksMoved])
upgradeFull sc names force =
  planUpgrade (scDirs sc) (UpgradeRequest names force) >>= \case
    Left ps -> fail ("planUpgrade failed: " <> show ps)
    Right (notes, items) ->
      runUpgrade (scDirs sc) items >>= \case
        Right (xs, moved) -> pure (notes, xs, moved)
        Left ps -> fail ("runUpgrade failed: " <> show ps)

-- | Moves the guard hook to version 2 in the catalog.
toV2 :: Sc -> IO ()
toV2 sc =
  void $
    bumpCat
      sc
      "official"
      [ ("components/guard-rm/hooks/hooks.json", guardJsonV2)
      , ("components/guard-rm/scripts/start.sh", "#!/bin/sh\nexit 0\n")
      ]

spec :: Spec
spec = do
  claudeSpec
  codexSpec
  blockedSpec
  referencedSpec

claudeSpec :: Spec
claudeSpec = describe "upgrading a hook in Claude Code" $ do
  it "replaces the folder with the new version and keeps Pantry's plugin.json" $
    withScene $ \sc -> do
      _ <- installed2 sc
      toV2 sc
      (_, done, _) <- upgradeFull sc ["official/guard-rm"] False
      length done `shouldBe` 2
      readUtf8 (claudeHookFolder sc "guard-rm" </> "hooks" </> "hooks.json") `shouldReturn` guardJsonV2
      doesPathExist (claudeHookFolder sc "guard-rm" </> "scripts" </> "start.sh") `shouldReturn` True
      BS.readFile (claudeHookFolder sc "guard-rm" </> ".claude-plugin" </> "plugin.json")
        `shouldReturn` pluginManifest "guard-rm"
      statusFor sc "official/guard-rm" ClaudeCode `shouldReturn` (UpToDate, [])

  it "leaves hooks.json alone for a hook installed only into Claude Code" $
    withScene $ \sc -> do
      guardCatalog sc
      env <- withTools sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool ClaudeCode ["official/guard-rm"])
      toV2 sc
      (_, _, moved) <- upgradeFull sc ["official/guard-rm"] False
      moved `shouldBe` []
      readUtf8 (codexHooksJson sc) `shouldReturn` userHooksJson
      doesPathExist (codexHookFolder sc "guard-rm") `shouldReturn` False

  it "updates the record's hashes" $
    withScene $ \sc -> do
      _ <- installed2 sc
      toV2 sc
      _ <- upgradeFull sc ["official/guard-rm"] False
      r <- recordOf sc "guard-rm" ClaudeCode
      sha <- shaOfText guardJsonV2
      Map.lookup "hooks/hooks.json" (installedFiles r) `shouldBe` Just sha
      Map.member "scripts/start.sh" (installedFiles r) `shouldBe` True
      installedHooks r `shouldBe` Nothing

codexSpec :: Spec
codexSpec = describe "upgrading a hook in Codex" $ do
  it "removes the old groups and adds the new ones, under their events" $
    withScene $ \sc -> do
      _ <- installed2 sc
      toV2 sc
      _ <- upgradeFull sc ["official/guard-rm"] False
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash|Write" (codexCmd sc "guard-rm" guardCmd)]
      groupsAt "SessionStart" o
        `shouldBe` [cmdGroup (codexCmd sc "guard-rm" "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/start.sh")]
      filesIn (codexHookFolder sc "guard-rm")
        `shouldReturn` ["LICENSE", "hooks/hooks.json", "scripts/guard.sh", "scripts/start.sh"]
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpToDate, [])

  it "puts the new groups at the end, after the user's, and reports the user's groups that moved up" $
    withScene $ \sc -> do
      guardCatalog sc
      env <- withTools sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      editGroups (codexHooksJson sc) "PreToolUse" (<> [cmdGroup "user-after"])
      toV2 sc
      (_, _, moved) <- upgradeFull sc ["official/guard-rm"] False
      moved `shouldBe` [HooksMoved "PreToolUse" 1]
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o
        `shouldBe` [userPre, cmdGroup "user-after", matchGroup "Bash|Write" (codexCmd sc "guard-rm" guardCmd)]
      groupsAt "Stop" o `shouldBe` [cmdGroup "user-stop"]

  it "reports nothing moved when the hook's groups are the last of their event" $
    withScene $ \sc -> do
      guardCatalog sc
      env <- withTools sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      toV2 sc
      (_, _, moved) <- upgradeFull sc ["official/guard-rm"] False
      moved `shouldBe` []
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [userPre, matchGroup "Bash|Write" (codexCmd sc "guard-rm" guardCmd)]

  it "records the new groups, and the new file hashes" $
    withScene $ \sc -> do
      _ <- installed2 sc
      toV2 sc
      _ <- upgradeFull sc ["official/guard-rm"] False
      r <- recordOf sc "guard-rm" Codex
      fmap byEvent (installedHooks r)
        `shouldBe` Just
          ( byEvent
              [ ("PreToolUse", [matchGroup "Bash|Write" (codexCmd sc "guard-rm" guardCmd)])
              , ("SessionStart", [cmdGroup (codexCmd sc "guard-rm" "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/start.sh")])
              ]
          )
      sha <- shaOfText guardJsonV2
      Map.lookup "hooks/hooks.json" (installedFiles r) `shouldBe` Just sha

  it "copies the file as it was to the backup before the change" $
    withScene $ \sc -> do
      _ <- installed2 sc
      prior <- readUtf8 (codexHooksJson sc)
      toV2 sc
      _ <- upgradeFull sc ["official/guard-rm"] False
      readUtf8 (codexHooksJson sc <> ".pantry-backup") `shouldReturn` prior

  it "removes the old groups of an event the new version no longer has" $
    withScene $ \sc -> do
      void $ addRaw sc "official" [plainA (hookE "multi")] (storedHookFiles "multi" guardJsonV2)
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/multi"])
      editGroups (codexHooksJson sc) "SessionStart" (<> [cmdGroup "user-start"])
      _ <- bumpCat sc "official" [("components/multi/hooks/hooks.json", guardJson)]
      (_, _, moved) <- upgradeFull sc ["official/multi"] False
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "SessionStart" o `shouldBe` [cmdGroup "user-start"]
      groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash" (codexCmd sc "multi" guardCmd)]
      moved `shouldBe` [HooksMoved "SessionStart" 1]

  it "keeps each group once when only a script changes" $
    withScene $ \sc -> do
      guardCatalog sc
      env <- withTools sc
      writeUtf8 (codexHooksJson sc) userHooksJson
      _ <- installOk sc env (onTool Codex ["official/guard-rm"])
      _ <- bumpCat sc "official" [("components/guard-rm/scripts/guard.sh", "#!/bin/sh\nexit 1\n")]
      -- SPEC GAP: whether the groups are replaced when hooks.json didn't
      -- change isn't said ("Pantry removes the old groups ... and adds the
      -- new ones at the end"). Either way each group is in the file once,
      -- and the user's stay in order.
      _ <- upgradeFull sc ["official/guard-rm"] False
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldMatchList` [userPre, guardInCodex sc]
      groupsAt "Stop" o `shouldBe` [cmdGroup "user-stop"]
      readUtf8 (codexHookFolder sc "guard-rm" </> "scripts" </> "guard.sh") `shouldReturn` "#!/bin/sh\nexit 1\n"

  it "has nothing to upgrade after the upgrade" $
    withScene $ \sc -> do
      _ <- installed2 sc
      toV2 sc
      _ <- upgradeFull sc ["official/guard-rm"] False
      (notes, done, moved) <- upgradeFull sc ["official/guard-rm"] False
      notes `shouldBe` [AlreadyUpToDate "official/guard-rm"]
      done `shouldBe` []
      moved `shouldBe` []

  it "upgrades every install with an update when no name is given" $
    withScene $ \sc -> do
      _ <- installed2 sc
      toV2 sc
      (_, done, _) <- upgradeFull sc [] False
      length done `shouldBe` 2
      statusFor sc "official/guard-rm" Codex `shouldReturn` (UpToDate, [])

blockedSpec :: Spec
blockedSpec = describe "an upgrade that Pantry refuses or skips" $ do
  it "is blocked by an edited Codex group, without --force" $
    withScene $ \sc -> do
      _ <- installed2 sc
      editGroups (codexHooksJson sc) "PreToolUse" (map (const (matchGroup "Edited" (codexCmd sc "guard-rm" guardCmd))))
      toV2 sc
      upgradeProblemsOf sc ["official/guard-rm"] False
        `shouldReturn` [UpgradeFolderChanged (codexHookFolder sc "guard-rm")]
      -- Nothing changed, for either tool.
      readUtf8 (claudeHookFolder sc "guard-rm" </> "hooks" </> "hooks.json") `shouldReturn` guardJson

  it "is blocked by a Codex group that was removed" $
    withScene $ \sc -> do
      _ <- installed2 sc
      editGroups (codexHooksJson sc) "PreToolUse" (const [])
      toV2 sc
      upgradeProblemsOf sc ["official/guard-rm"] False
        `shouldReturn` [UpgradeFolderChanged (codexHookFolder sc "guard-rm")]

  it "skips the Codex install with a note when no name is given, and upgrades Claude Code" $
    withScene $ \sc -> do
      _ <- installed2 sc
      editGroups (codexHooksJson sc) "PreToolUse" (const [])
      toV2 sc
      (notes, done, _) <- upgradeFull sc [] False
      notes `shouldBe` [SkippedChanged "official/guard-rm" (Just Codex) (codexHookFolder sc "guard-rm")]
      map installedTool done `shouldBe` [Just ClaudeCode]
      readUtf8 (claudeHookFolder sc "guard-rm" </> "hooks" </> "hooks.json") `shouldReturn` guardJsonV2
      readUtf8 (codexHookFolder sc "guard-rm" </> "hooks" </> "hooks.json") `shouldReturn` guardJson

  refusedNew "refuses a new version that Codex would run differently, naming the problem"
    (oneHandler "PreToolUse" "{\"type\":\"command\",\"command\":\"x\",\"args\":[\"a\"]}")
    (== [UpgradeCheckFailed (BadHooksFile "official/up-hook" Codex (IgnoredField "args" "hooks.PreToolUse[0].hooks[0]"))])

  refusedNew "refuses a new version that runs a file in bin/"
    (oneHandler "PreToolUse" (cmd "\"${CLAUDE_PLUGIN_ROOT}\"/bin/x"))
    (any (\case UpgradeCheckFailed (BadHooksFile _ _ (RunsLeftOut _ "bin/")) -> True; _ -> False))

  refusedNew "refuses a new version with a handler that isn't a command"
    (oneHandler "Stop" "{\"type\":\"prompt\"}")
    (any (\case UpgradeCheckFailed (BadHooksFile _ _ (NotCommand _ "prompt")) -> True; _ -> False))

  it "refuses a new version that loses its hooks.json" $
    withScene $ \sc -> do
      up <- upstreamHook sc
      removeFile (upDir up </> "plugin/hooks/hooks.json")
      c2 <- commitUp up [("plugin/README.md", "x\n")]
      _ <- repinTo sc up c2
      ps <- upgradeProblemsOf sc ["official/up-hook"] False
      ps `shouldSatisfy` any (\case UpgradeCheckFailed (NoHooksFile "official/up-hook") -> True; _ -> False)

  it "refuses when hooks.json isn't a hooks file Codex reads, and leaves it as it was" $
    withScene $ \sc -> do
      _ <- installed2 sc
      writeUtf8 (codexHooksJson sc) "{oops"
      toV2 sc
      -- The edited file also makes the Codex install `changed`, so --force
      -- is given to reach the check.
      ps <-
        planUpgrade (scDirs sc) (UpgradeRequest ["official/guard-rm"] True) >>= \case
          Left ps -> pure ps
          Right _ -> fail "planUpgrade succeeded"
      ps `shouldSatisfy` any (\case UpgradeCheckFailed (BadCodexHooks p _) -> p == codexHooksJson sc; _ -> False)
      readUtf8 (codexHooksJson sc) `shouldReturn` "{oops"

  it "leaves Codex as it is, with a note, when the new version drops codex from works_with" $
    withScene $ \sc -> do
      _ <- installed2 sc
      prior <- readUtf8 (codexHooksJson sc)
      _ <-
        bumpCat
          sc
          "official"
          [ ("catalog.yaml", catalogYamlA [plainA (hookFor ["claude-code"] "guard-rm")])
          , ("components/guard-rm/hooks/hooks.json", guardJsonV2)
          ]
      (notes, done, moved) <- upgradeFull sc ["official/guard-rm"] False
      notes `shouldBe` [ToolDropped "official/guard-rm" Codex (codexHookFolder sc "guard-rm")]
      map installedTool done `shouldBe` [Just ClaudeCode]
      moved `shouldBe` []
      readUtf8 (codexHooksJson sc) `shouldReturn` prior
      readUtf8 (codexHookFolder sc "guard-rm" </> "hooks" </> "hooks.json") `shouldReturn` guardJson

referencedSpec :: Spec
referencedSpec = describe "upgrading a referenced hook" $ do
  it "installs the new upstream commit in both tools, and records it" $
    withScene $ \sc -> do
      (dir, c1) <-
        mkRepo
          sc
          "hook-upstream"
          [ ("LICENSE", "Upstream license\n")
          , ("plugin/hooks/hooks.json", guardJson)
          , ("plugin/scripts/guard.sh", "#!/bin/sh\nexit 0\n")
          , ("plugin/bin/tool", "x\n")
          ]
      let up = Up dir c1
      void $
        addRaw
          sc
          "official"
          [plainA ((referenced "up-hook" (upstreamUrl dir) "plugin" c1) {eType = "hook"})]
          []
      env <- withTools sc
      _ <- installOk sc env (req ["official/up-hook"])
      c2 <-
        commitUp
          up
          [ ("plugin/hooks/hooks.json", guardJsonV2)
          , ("plugin/scripts/start.sh", "#!/bin/sh\n")
          , ("plugin/skills/s/SKILL.md", skillMd "s")
          ]
      _ <- repinTo sc up c2
      statusFor sc "official/up-hook" Codex `shouldReturn` (UpdateAvailable, [])
      (_, done, _) <- upgradeFull sc ["official/up-hook"] False
      length done `shouldBe` 2
      map installedSourceCommit done `shouldBe` [Just c2, Just c2]
      filesIn (claudeHookFolder sc "up-hook")
        `shouldReturn` [".claude-plugin/plugin.json", "LICENSE", "hooks/hooks.json", "scripts/guard.sh", "scripts/start.sh"]
      filesIn (codexHookFolder sc "up-hook") `shouldReturn` ["LICENSE", "hooks/hooks.json", "scripts/guard.sh", "scripts/start.sh"]
      o <- readJsonFile (codexHooksJson sc)
      groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash|Write" (codexCmd sc "up-hook" guardCmd)]
      length (groupsAt "SessionStart" o) `shouldBe` 1

-- | A referenced hook @up-hook@ installed into both tools, over an
-- upstream plugin folder.
upstreamHook :: Sc -> IO Up
upstreamHook sc = do
  (dir, c1) <-
    mkRepo
      sc
      "hook-upstream"
      [ ("LICENSE", "Upstream license\n")
      , ("plugin/hooks/hooks.json", guardJson)
      , ("plugin/scripts/guard.sh", "#!/bin/sh\nexit 0\n")
      ]
  void $
    addRaw
      sc
      "official"
      [plainA ((referenced "up-hook" (upstreamUrl dir) "plugin" c1) {eType = "hook"})]
      []
  env <- withTools sc
  _ <- installOk sc env (req ["official/up-hook"])
  pure (Up dir c1)

-- | A test that upstream moves on to a hooks file the upgrade refuses.
refusedNew :: String -> Text -> ([UpgradeProblem] -> Bool) -> Spec
refusedNew label json ok = it label $
  withScene $ \sc -> do
    up <- upstreamHook sc
    c2 <- commitUp up [("plugin/hooks/hooks.json", json)]
    _ <- repinTo sc up c2
    ps <- upgradeProblemsOf sc ["official/up-hook"] False
    ps `shouldSatisfy` ok
    readUtf8 (claudeHookFolder sc "up-hook" </> "hooks" </> "hooks.json") `shouldReturn` guardJson
    readUtf8 (codexHookFolder sc "up-hook" </> "hooks" </> "hooks.json") `shouldReturn` guardJson
    o <- readJsonFile (codexHooksJson sc)
    groupsAt "PreToolUse" o `shouldBe` [matchGroup "Bash" (codexCmd sc "up-hook" guardCmd)]
