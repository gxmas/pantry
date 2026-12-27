-- | Tests for @pantry status@ and @pantry upgrade@ on agents, written from
-- docs/installs.md ("Checking for updates", "Upgrading", "The install
-- record"), docs/cli.md ("pantry status", "pantry upgrade"), and the
-- haddocks of "Pantry.Upgrade", not from any implementation.
--
-- Scenes are real git repositories in a scratch directory, as in
-- "Pantry.UpgradeSpec". A catalog moves on by committing to its repository
-- and running 'updateCatalogs', as @pantry catalog update@ does.
--
-- Where the docs are silent or disagree, a test carries a @SPEC GAP:@
-- comment that says what it assumes.
module Pantry.UpgradeAgentSpec (spec) where

import Control.Monad (void)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.AgentFixtures
import Pantry.Agent (AgentProblem (..))
import Pantry.Catalog (ComponentType (..), Tool (..))
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Upgrade
import System.Directory (doesPathExist, removeFile)
import System.FilePath ((</>))
import Test.Hspec

-- | The catalog @official@ with a stored agent for both tools and a skill.
small :: Sc -> IO ()
small sc =
  void $
    addRaw
      sc
      "official"
      [plainA (agentE "code-reviewer"), plainA (stored "restate")]
      ( storedAgentFiles "code-reviewer" [ClaudeCode, Codex]
          <> [ ("components/code-reviewer/notes.md", "Notes.\n")
             , ("components/restate/LICENSE", mit)
             , ("components/restate/SKILL.md", skillMd "restate")
             ]
      )

newMd, newToml :: Text
newMd = agentMd "code-reviewer" <> "A newer line.\n"
newToml = agentToml "code-reviewer" <> "model = \"newer\"\n"

reviewer :: Sc -> Tool -> FilePath
reviewer sc tool = agentFolder sc tool "code-reviewer"

spec :: Spec
spec = do
  statusSpec
  changedSpec
  typeChangeSpec
  referencedSpec
  upgradeSpec
  upgradeChecksSpec

-- ---------------------------------------------------------------------

statusSpec :: Spec
statusSpec = describe "installStatus of a stored agent" $ do
  it "is up to date right after the install, for each tool" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [])
      statusFor sc "official/code-reviewer" Codex `shouldReturn` (UpToDate, [])

  it "has an update after agent.md changes, for Claude Code only" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpdateAvailable, [])
      statusFor sc "official/code-reviewer" Codex `shouldReturn` (UpToDate, [])

  it "has an update after agent.toml changes, for Codex only" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.toml", newToml)]
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [])
      statusFor sc "official/code-reviewer" Codex `shouldReturn` (UpdateAvailable, [])

  it "has an update for both tools after LICENSE changes" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- bumpCat sc "official" [("components/code-reviewer/LICENSE", "New license\n")]
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpdateAvailable, [])
      statusFor sc "official/code-reviewer" Codex `shouldReturn` (UpdateAvailable, [])

  it "is up to date when only a file that isn't installed changes" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <-
        bumpCat
          sc
          "official"
          [ ("components/code-reviewer/notes.md", "Changed notes.\n")
          , ("components/code-reviewer/more-notes.md", "New notes.\n")
          ]
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [])
      statusFor sc "official/code-reviewer" Codex `shouldReturn` (UpToDate, [])

  it "is up to date when a commit doesn't touch the agent's folder" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- bumpCat sc "official" [("components/restate/SKILL.md", skillMd "restate" <> "Changed.\n")]
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [])

  it "is up to date when agent.md is rewritten with the same bytes" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- bumpCat sc "official" [("README.md", "Hello.\n"), ("components/code-reviewer/agent.md", agentMd "code-reviewer")]
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [])

  it "lists the agent with the right type in the record" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer", "official/restate"])
      ss <- statusesOf sc
      [(installedEntry (statusInstall s), installedType (statusInstall s)) | s <- ss]
        `shouldBe` [("code-reviewer", Agent), ("restate", Skill)]

  it "renders the agent's state in the status table" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
      out <- renderStatus <$> statusesOf sc
      let rows' = map Text.stripEnd (Text.lines out)
      rows' `shouldSatisfy` any (\r -> "official/code-reviewer" `Text.isInfixOf` r && "update available" `Text.isSuffixOf` r)

changedSpec :: Spec
changedSpec = describe "installStatus when an agent's files changed" $ do
  it "reports an edited agent file as changed" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      writeUtf8 (reviewer sc ClaudeCode </> "agent.md") "mine\n"
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [FileChanged "agent.md"])

  it "reports an added file" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      writeUtf8 (reviewer sc ClaudeCode </> "scratch.md") "mine\n"
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [FileAdded "scratch.md"])

  it "reports a deleted file" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      removeFile (reviewer sc ClaudeCode </> "LICENSE")
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [FileDeleted "LICENSE"])

  it "judges each tool's folder on its own" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      writeUtf8 (reviewer sc Codex </> "agent.toml") "mine\n"
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [])
      statusFor sc "official/code-reviewer" Codex `shouldReturn` (UpToDate, [FileChanged "agent.toml"])

  it "reports an update and changed files together" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      writeUtf8 (reviewer sc ClaudeCode </> "agent.md") "mine\n"
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
      statusFor sc "official/code-reviewer" ClaudeCode
        `shouldReturn` (UpdateAvailable, [FileChanged "agent.md"])

  it "renders update available, changed" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      writeUtf8 (reviewer sc ClaudeCode </> "agent.md") "mine\n"
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
      out <- renderStatus <$> statusesOf sc
      out `shouldSatisfy` Text.isInfixOf "update available, changed"

typeChangeSpec :: Spec
typeChangeSpec = describe "an entry whose type changes" $ do
  let asSkill n = stored n
      skillFiles n = [("components" </> Text.unpack n </> "SKILL.md", skillMd n)]

  it "says no longer an agent when an installed agent becomes a skill" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- setAgentEntries sc [plainA (asSkill "code-reviewer"), plainA (stored "restate")] (skillFiles "code-reviewer")
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (Unavailable (NoLongerA Agent), [])
      statusFor sc "official/code-reviewer" Codex `shouldReturn` (Unavailable (NoLongerA Agent), [])

  it "says no longer an agent when an installed agent becomes a hook" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <-
        setAgentEntries
          sc
          [plainA ((stored "code-reviewer") {eType = "script"}), plainA (stored "restate")]
          []
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (Unavailable (NoLongerA Agent), [])

  it "says no longer a skill when an installed skill becomes an agent" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <-
        setAgentEntries
          sc
          [plainA (agentE "code-reviewer"), plainA (agentE "restate")]
          (storedAgentFiles "restate" [ClaudeCode, Codex])
      statusFor sc "official/restate" ClaudeCode `shouldReturn` (Unavailable (NoLongerA Skill), [])

  it "renders no longer a skill, and no longer an agent" $ do
    unavailableText (NoLongerA Skill) `shouldBe` "no longer a skill"
    -- SPEC GAP: the docs write "no longer a TYPE" and give "no longer a
    -- skill" as the example; for agent, English takes "an".
    unavailableText (NoLongerA Agent) `shouldBe` "no longer an agent"

  it "puts that state in the status table, with changed when files changed" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      writeUtf8 (reviewer sc ClaudeCode </> "agent.md") "mine\n"
      _ <- setAgentEntries sc [plainA (asSkill "code-reviewer"), plainA (stored "restate")] (skillFiles "code-reviewer")
      out <- renderStatus <$> statusesOf sc
      out `shouldSatisfy` Text.isInfixOf "no longer an agent, changed"

  it "reads a skill install recorded without a type as a skill, still up to date" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      let file = installRecordFile (scDirs sc)
      t <- readUtf8 file
      writeUtf8 file (Text.unlines (filter (not . Text.isInfixOf "type:") (Text.lines t)))
      statusFor sc "official/restate" ClaudeCode `shouldReturn` (UpToDate, [])

  it "reads a record without a type as a skill, so an entry that is now an agent is no longer a skill" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      let file = installRecordFile (scDirs sc)
      t <- readUtf8 file
      writeUtf8 file (Text.unlines (filter (not . Text.isInfixOf "type:") (Text.lines t)))
      _ <-
        setAgentEntries
          sc
          [plainA (agentE "code-reviewer"), plainA (agentE "restate")]
          (storedAgentFiles "restate" [ClaudeCode, Codex])
      statusFor sc "official/restate" ClaudeCode `shouldReturn` (Unavailable (NoLongerA Skill), [])

  it "makes a named upgrade an error" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- setAgentEntries sc [plainA (asSkill "code-reviewer"), plainA (stored "restate")] (skillFiles "code-reviewer")
      upgradeProblemsOf sc ["official/code-reviewer"] False
        `shouldReturn` [CantUpgrade "official/code-reviewer" (NoLongerA Agent)]
      doesPathExist (reviewer sc ClaudeCode </> "agent.md") `shouldReturn` True

  it "is skipped with a note when upgrading everything, and the folder stays" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- setAgentEntries sc [plainA (asSkill "code-reviewer"), plainA (stored "restate")] (skillFiles "code-reviewer")
      planUpgrade (scDirs sc) (UpgradeRequest [] False)
        >>= \case
          Right (notes, items) -> do
            notes `shouldBe` [SkippedUnavailable "official/code-reviewer" (NoLongerA Agent)]
            length items `shouldBe` 0
          Left ps -> expectationFailure ("unexpected: " <> show ps)
      filesIn (reviewer sc ClaudeCode) `shouldReturn` ["LICENSE", "agent.md"]

-- ---------------------------------------------------------------------

referencedSpec :: Spec
referencedSpec = describe "a referenced agent" $ do
  it "is up to date right after the install" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/rb-md", "official/rb-toml"])
      statusFor sc "official/rb-md" ClaudeCode `shouldReturn` (UpToDate, [])
      statusFor sc "official/rb-toml" Codex `shouldReturn` (UpToDate, [])

  it "has an update when source.commit changes" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      c2 <- Text.strip . Text.pack <$> git (upDir (asUp std)) ["rev-parse", "HEAD"]
      _ <- repinTo sc (asUp std) c2
      statusFor sc "official/rb-md" ClaudeCode `shouldReturn` (UpdateAvailable, [])

  it "is up to date when the catalog moves on without changing source.commit" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      _ <- bumpCat sc "official" [("README.md", "More words.\n")]
      statusFor sc "official/rb-md" ClaudeCode `shouldReturn` (UpToDate, [])

  it "upgrades to the new commit, installing the single file as agent.md" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      c2 <- Text.strip . Text.pack <$> git (upDir (asUp std)) ["rev-parse", "HEAD"]
      _ <- repinTo sc (asUp std) c2
      (_, items) <- planUpgradeOk sc ["official/rb-md"]
      map upgradeWas items `shouldBe` [Just (upC1 (asUp std))]
      (_, [i]) <- upgradeAll sc ["official/rb-md"]
      installedSourceCommit i `shouldBe` Just c2
      installedType i `shouldBe` Agent
      folderContents (agentFolder sc ClaudeCode "rb-md")
        `shouldReturn` Map.fromList
          [("LICENSE", "Root license\n"), ("agent.md", agentMd "review-bot" <> "A newer line.\n")]
      statusFor sc "official/rb-md" ClaudeCode `shouldReturn` (UpToDate, [])

  it "upgrades a Codex single file as agent.toml" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/rb-toml"])
      c2 <- Text.strip . Text.pack <$> git (upDir (asUp std)) ["rev-parse", "HEAD"]
      _ <- repinTo sc (asUp std) c2
      (_, [i]) <- upgradeAll sc []
      installedTool i `shouldBe` (Just Codex)
      installedSourceCommit i `shouldBe` Just c2
      filesIn (agentFolder sc Codex "rb-toml") `shouldReturn` ["LICENSE", "agent.toml"]

planUpgradeOk :: Sc -> [Text] -> IO ([UpgradeNote], [UpgradeItem])
planUpgradeOk sc names =
  planUpgrade (scDirs sc) (UpgradeRequest names False) >>= \case
    Right x -> pure x
    Left ps -> fail ("planUpgrade failed: " <> show ps)

-- ---------------------------------------------------------------------

upgradeSpec :: Spec
upgradeSpec = describe "upgrading a stored agent" $ do
  it "replaces Claude Code's agent file and leaves Codex's folder and record alone" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      codexBefore <- folderContents (reviewer sc Codex)
      recordBefore <- filter ((== Just Codex) . installedTool) <$> readInstalls (scDirs sc)
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
      (notes, installed) <- upgradeAll sc []
      notes `shouldBe` []
      map installedTool installed `shouldBe` [Just ClaudeCode]
      map installedType installed `shouldBe` [Agent]
      folderContents (reviewer sc ClaudeCode)
        `shouldReturn` Map.fromList [("LICENSE", mit), ("agent.md", newMd)]
      folderContents (reviewer sc Codex) `shouldReturn` codexBefore
      filter ((== Just Codex) . installedTool) <$> readInstalls (scDirs sc) `shouldReturn` recordBefore
      statusFor sc "official/code-reviewer" ClaudeCode `shouldReturn` (UpToDate, [])

  it "replaces Codex's agent file only when only agent.toml changed" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      claudeBefore <- folderContents (reviewer sc ClaudeCode)
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.toml", newToml)]
      (_, installed) <- upgradeAll sc ["official/code-reviewer"]
      map installedTool installed `shouldBe` [Just Codex]
      folderContents (reviewer sc Codex)
        `shouldReturn` Map.fromList [("LICENSE", mit), ("agent.toml", newToml)]
      folderContents (reviewer sc ClaudeCode) `shouldReturn` claudeBefore

  it "upgrades both tools when both files changed, each with only its own file and LICENSE" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <-
        bumpCat
          sc
          "official"
          [ ("components/code-reviewer/agent.md", newMd)
          , ("components/code-reviewer/agent.toml", newToml)
          , ("components/code-reviewer/LICENSE", "New license\n")
          , ("components/code-reviewer/extra.md", "Not installed.\n")
          ]
      (_, installed) <- upgradeAll sc []
      map installedTool installed `shouldMatchList` [Just ClaudeCode, Just Codex]
      folderContents (reviewer sc ClaudeCode)
        `shouldReturn` Map.fromList [("LICENSE", "New license\n"), ("agent.md", newMd)]
      folderContents (reviewer sc Codex)
        `shouldReturn` Map.fromList [("LICENSE", "New license\n"), ("agent.toml", newToml)]

  it "records the new hashes" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
      new <- shaOfText newMd
      void (upgradeAll sc [])
      [i] <- readInstalls (scDirs sc)
      installedFiles i `shouldBe` Map.fromList [("LICENSE", shaMit), ("agent.md", new)]
      installedType i `shouldBe` Agent

  it "says an up-to-date named agent is up to date, and changes nothing" $
    withScene $ \sc -> do
      small sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      (notes, items) <- planUpgradeOk sc ["official/code-reviewer"]
      notes `shouldBe` [AlreadyUpToDate "official/code-reviewer"]
      length items `shouldBe` 0

  it "has nothing to upgrade when nothing changed" $
    withScene $ \sc -> do
      small sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      (notes, items) <- planUpgradeOk sc []
      notes `shouldBe` []
      length items `shouldBe` 0

  describe "when the folder's files changed" $ do
    it "skips it without names, with a note" $
      withScene $ \sc -> do
        small sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/code-reviewer"])
        writeUtf8 (reviewer sc ClaudeCode </> "agent.md") "mine\n"
        _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
        (notes, items) <- planUpgradeOk sc []
        notes `shouldBe` [SkippedChanged "official/code-reviewer" (Just ClaudeCode) (reviewer sc ClaudeCode)]
        length items `shouldBe` 0

    it "is an error when named" $
      withScene $ \sc -> do
        small sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/code-reviewer"])
        writeUtf8 (reviewer sc ClaudeCode </> "agent.md") "mine\n"
        _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
        upgradeProblemsOf sc ["official/code-reviewer"] False
          `shouldReturn` [UpgradeFolderChanged (reviewer sc ClaudeCode)]
        readUtf8 (reviewer sc ClaudeCode </> "agent.md") `shouldReturn` "mine\n"

    it "is replaced with --force" $
      withScene $ \sc -> do
        small sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/code-reviewer"])
        writeUtf8 (reviewer sc ClaudeCode </> "agent.md") "mine\n"
        writeUtf8 (reviewer sc ClaudeCode </> "scratch.md") "mine\n"
        _ <- bumpCat sc "official" [("components/code-reviewer/agent.md", newMd)]
        (_, items) <- planUpgrade' sc ["official/code-reviewer"] True
        _ <- either (fail . show) pure =<< runUpgrade (scDirs sc) items
        folderContents (reviewer sc ClaudeCode)
          `shouldReturn` Map.fromList [("LICENSE", mit), ("agent.md", newMd)]

  describe "when the entry no longer lists a tool" $ do
    it "leaves that tool's folder as it is, with a note, and upgrades the other tool" $
      withScene $ \sc -> do
        small sc
        env <- withTools sc
        _ <- installOk sc env (req ["official/code-reviewer"])
        codexBefore <- folderContents (reviewer sc Codex)
        removeFile (catRepoDir sc "official" </> "components" </> "code-reviewer" </> "agent.toml")
        _ <-
          setAgentEntries
            sc
            [plainA (agentFor ["claude-code"] "code-reviewer"), plainA (stored "restate")]
            [("components/code-reviewer/agent.md", newMd)]
        (notes, installed) <- upgradeAll sc []
        notes `shouldBe` [ToolDropped "official/code-reviewer" Codex (reviewer sc Codex)]
        map installedTool installed `shouldBe` [Just ClaudeCode]
        folderContents (reviewer sc Codex) `shouldReturn` codexBefore
        folderContents (reviewer sc ClaudeCode)
          `shouldReturn` Map.fromList [("LICENSE", mit), ("agent.md", newMd)]

planUpgrade' :: Sc -> [Text] -> Bool -> IO ([UpgradeNote], [UpgradeItem])
planUpgrade' sc names force =
  planUpgrade (scDirs sc) (UpgradeRequest names force) >>= \case
    Right x -> pure x
    Left ps -> fail ("planUpgrade failed: " <> show ps)

-- ---------------------------------------------------------------------

upgradeChecksSpec :: Spec
upgradeChecksSpec = describe "upgrade runs the checks of install on the new version" $ do
  let breakUp sc std path contents = do
        c2 <- commitUp (asUp std) [(path, contents)]
        void (repinTo sc (asUp std) c2)

  it "refuses a new version whose agent file sets another name" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      untouched <- folderContents (agentFolder sc ClaudeCode "rb-md")
      breakUp sc std "agents/review-bot.md" (agentMd "renamed")
      ps <- upgradeProblemsOf sc ["official/rb-md"] False
      [(n, found, want) | UpgradeCheckFailed (AgentNameMismatch n _ found want) <- ps]
        `shouldBe` [("official/rb-md", "renamed", "review-bot")]
      folderContents (agentFolder sc ClaudeCode "rb-md") `shouldReturn` untouched

  it "refuses a new version that isn't an agent its tool loads" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      breakUp sc std "agents/review-bot.md" "No frontmatter here.\n"
      ps <- upgradeProblemsOf sc ["official/rb-md"] False
      [(n, t, why) | UpgradeCheckFailed (BadAgentFile n _ t why) <- ps]
        `shouldBe` [("official/rb-md", ClaudeCode, FrontmatterNotFirst)]

  it "refuses a new version that loses a tool's agent file" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/crew-reviewer"])
      removeFile (upDir (asUp std) </> "crew" </> "reviewer" </> "agent.toml")
      c2 <- commitUp (asUp std) [("crew/reviewer/notes.md", "changed\n")]
      _ <- repinTo sc (asUp std) c2
      upgradeProblemsOf sc ["official/crew-reviewer"] False
        `shouldReturn` [UpgradeCheckFailed (NoAgentFile "official/crew-reviewer" "agent.toml" Codex)]
      filesIn (agentFolder sc Codex "crew-reviewer") `shouldReturn` ["LICENSE", "agent.toml"]

  it "upgrades nothing for any entry when one check fails" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md", "official/other"])
      breakUp sc std "agents/review-bot.md" (agentMd "renamed")
      ps <- upgradeProblemsOf sc ["official/rb-md", "official/other"] False
      ps `shouldSatisfy` (not . null)
      readUtf8 (agentFolder sc ClaudeCode "rb-md" </> "agent.md") `shouldReturn` agentMd "review-bot"
      map installedSourceCommit <$> readInstalls (scDirs sc)
        `shouldReturn` [Just (upC1 (asUp std)), Just (upC1 (asUp std))]
