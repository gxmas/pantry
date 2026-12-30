-- | Tests for @pantry status@ and @pantry upgrade@, written from
-- docs/installs.md ("Checking for updates", "Upgrading", "The install
-- record"), docs/cli.md ("pantry status", "pantry upgrade",
-- "pantry install"), docs/install-skills.md ("Keep your skills current"),
-- and the haddocks of "Pantry.Upgrade", not from any implementation.
--
-- The scenes are the ones of "Pantry.InstallSpec": real git repositories
-- in a scratch directory, with every directory Pantry reads pointed inside
-- it. A catalog moves on by committing to its repository and running
-- 'updateCatalogs', as @pantry catalog update@ does.
--
-- Where the docs are silent or disagree, a test carries a @SPEC GAP:@
-- comment that says what it assumes.
module Pantry.UpgradeSpec (spec) where

import Control.Monad (forM_, void)
import Data.Either (isLeft)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog (ComponentType (..), Tool (..))
import Pantry.Catalogs
import Pantry.Color (Span (..), Style (..), spansText)
import Pantry.InstallFixtures
import Pantry.Install
import Pantry.Upgrade
import System.Directory
  ( createDirectoryIfMissing
  , createFileLink
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , listDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

-- ---------------------------------------------------------------------
-- Helpers

catRepo :: Sc -> Text -> FilePath
catRepo sc name = scRoot sc </> "repos" </> Text.unpack name <> "-catalog"

-- | Commits to a catalog's repository and fetches the new commit, like
-- @pantry catalog update@. Returns the new commit. Fails when Pantry kept
-- the old commit, because the fixture was invalid.
bump :: Sc -> Text -> [(FilePath, Text)] -> IO Text
bump sc name files = do
  _ <- commitFiles (catRepo sc name) files
  updateCatalogs (scDirs sc) [name] >>= \case
    Right [Updated _ _ new] -> pure new
    other -> fail ("catalog update didn't move the catalog: " <> show other)

-- | Replaces a catalog's entries.
setEntries :: Sc -> [E] -> IO Text
setEntries sc es = bump sc "official" [("catalog.yaml", catalogYaml es)]

-- | A catalog that is a plain directory.
mkPathCat :: Sc -> Text -> [E] -> IO FilePath
mkPathCat sc name es = do
  let dir = scRoot sc </> "plain" </> Text.unpack name
  writeFiles dir (("catalog.yaml", catalogYaml es) : concatMap defaultFiles es)
  addPath sc name dir
  pure dir

writeFiles :: FilePath -> [(FilePath, Text)] -> IO ()
writeFiles dir files = forM_ files $ \(f, c) -> do
  createDirectoryIfMissing True (takeDirectory (dir </> f))
  writeUtf8 (dir </> f) c

-- | Two stored entries, one of them for Claude Code only.
simpleEntries :: [E]
simpleEntries = [stored "restate", (stored "claude-only") {eTools = ["claude-code"]}]

-- | The catalog @official@ with 'simpleEntries'.
simple :: Sc -> IO Text
simple sc = snd <$> addCat sc "official" simpleEntries []

newRestateSkill :: Text
newRestateSkill = skillMd "restate" <> "A newer line.\n"

-- | A new commit that changes the folder of @restate@.
bumpRestate :: Sc -> IO Text
bumpRestate sc = bump sc "official" [("components/restate/SKILL.md", newRestateSkill)]

-- | Points every referenced entry of the standard catalog at the newest
-- upstream commit. Returns that commit.
repin :: Sc -> Std -> IO Text
repin sc std = do
  let up = stUp std
  c2 <- Text.strip . Text.pack <$> git (upDir up) ["rev-parse", "HEAD"]
  yaml <- readUtf8 (catRepo sc "official" </> "catalog.yaml")
  _ <- bump sc "official" [("catalog.yaml", Text.replace (upC1 up) c2 yaml)]
  pure c2

-- | A new upstream commit that drops tidy's SKILL.md, and the catalog
-- pinned to it.
repinWithout :: Sc -> Std -> IO Text
repinWithout sc std = do
  let dir = upDir (stUp std) </> "vendor" </> "pack" </> "skills" </> "tidy"
  removeFile (dir </> "SKILL.md")
  _ <- commitFiles (upDir (stUp std)) [("vendor/pack/skills/tidy/notes.md", "no skill file\n")]
  repin sc std

-- | Rewrites the record as Pantry 0.1.0 wrote it.
stripSourceCommit :: Sc -> IO ()
stripSourceCommit sc = do
  let file = installRecordFile (scDirs sc)
  t <- readUtf8 file
  writeUtf8 file (Text.unlines (filter (not . Text.isInfixOf "source_commit:") (Text.lines t)))

statuses :: Sc -> IO [InstallStatus]
statuses sc = installStatus (scDirs sc) >>= either (fail . show) pure

statusOf :: Sc -> Text -> Tool -> IO (Update, [FileChange])
statusOf sc name tool = do
  ss <- statuses sc
  case [ (statusUpdate s, statusChanges s)
       | s <- ss
       , let i = statusInstall s
       , installedCatalog i <> "/" <> installedEntry i == name
       , installedTool i == Just tool
       ] of
    [x] -> pure x
    xs -> fail ("expected one status for " <> show name <> ", got " <> show xs)

updateOf :: Sc -> Text -> Tool -> IO Update
updateOf sc name tool = fst <$> statusOf sc name tool

upReq :: [Text] -> UpgradeRequest
upReq names = UpgradeRequest names False

upForce :: [Text] -> UpgradeRequest
upForce names = UpgradeRequest names True

planUp :: Sc -> UpgradeRequest -> IO ([UpgradeNote], [UpgradeItem])
planUp sc r =
  planUpgrade (scDirs sc) r >>= \case
    Right x -> pure x
    Left ps -> fail ("planUpgrade failed: " <> show ps)

planUpProblems :: Sc -> UpgradeRequest -> IO [UpgradeProblem]
planUpProblems sc r =
  planUpgrade (scDirs sc) r >>= \case
    Left ps -> pure ps
    Right (_, items) -> fail ("planUpgrade succeeded with " <> show (map upgradeName items))

upgradeName :: UpgradeItem -> Text
upgradeName = itemName . upgradePlan

-- | Plans and runs an upgrade, and fails the test when either fails.
upgradeOk :: Sc -> UpgradeRequest -> IO ([UpgradeNote], [Installed])
upgradeOk sc r = do
  (notes, items) <- planUp sc r
  runUpgrade (scDirs sc) items >>= \case
    Right (xs, _) -> pure (notes, xs)
    Left ps -> fail ("runUpgrade failed: " <> show ps)

-- | Table rows without trailing spaces.
rows :: Text -> [Text]
rows = map Text.stripEnd . Text.lines

inst :: Text -> Text -> Tool -> Installed
inst entry catalog tool =
  Installed entry catalog Nothing (Just tool) ("/h/" <> Text.unpack entry <> "/" <> show tool) Map.empty Nothing Skill Nothing Nothing Nothing

st :: Text -> Text -> Tool -> Update -> [FileChange] -> InstallStatus
st entry catalog tool u cs = InstallStatus (inst entry catalog tool) u cs Nothing Nothing

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
  recordSpec
  statusSpec
  statusUnavailableSpec
  renderStatusSpec
  renderStatusSpansSpec
  planNoNamesSpec
  planNamesSpec
  planToolsSpec
  planChecksSpec
  runSpec'
  renderPlanSpec
  noticeRenderSpec
  noticeStatusSpec
  noticeUpgradeSpec
  versionRenderSpec
  versionStatusSpec

-- ---------------------------------------------------------------------

recordSpec :: Spec
recordSpec = describe "the install record" $ do
  it "records source_commit for a referenced entry" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      installed <- installOk sc env (req ["official/tidy"])
      map installedSourceCommit installed `shouldBe` [Just (upC1 (stUp std))]
      map installedSourceCommit <$> readInstalls (scDirs sc)
        `shouldReturn` [Just (upC1 (stUp std))]
      readUtf8 (installRecordFile (scDirs sc))
        >>= (`shouldSatisfy` Text.isInfixOf ("source_commit: " <> upC1 (stUp std)))

  it "records no source_commit for a stored entry" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      installed <- installOk sc env (req ["official/restate"])
      map installedSourceCommit installed `shouldBe` [Nothing, Nothing]
      map installedSourceCommit <$> readInstalls (scDirs sc) `shouldReturn` [Nothing, Nothing]
      readUtf8 (installRecordFile (scDirs sc))
        >>= (`shouldSatisfy` (not . Text.isInfixOf "source_commit"))

  it "still reads a record without source_commit, as Pantry 0.1.0 wrote it" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      beforeRecs <- installOk sc env (req ["official/tidy"])
      stripSourceCommit sc
      afterRecs <- readInstalls (scDirs sc)
      afterRecs `shouldBe` map (\i -> i {installedSourceCommit = Nothing}) beforeRecs

  it "reads source_commit when the record has it" $
    withScene $ \sc -> do
      createDirectoryIfMissing True (takeDirectory (installRecordFile (scDirs sc)))
      let hash = Text.replicate 64 "a"
          commit = Text.replicate 40 "b"
      writeUtf8 (installRecordFile (scDirs sc)) $
        Text.unlines
          [ "format: 1"
          , "installs:"
          , "  - entry: tidy"
          , "    catalog: official"
          , "    catalog_commit: " <> commit
          , "    source_commit: " <> commit
          , "    tool: codex"
          , "    folder: /home/you/.agents/skills/tidy"
          , "    files:"
          , "      SKILL.md: " <> hash
          ]
      readInstalls (scDirs sc)
        `shouldReturn` [ Installed "tidy" "official" (Just commit) (Just Codex) "/home/you/.agents/skills/tidy" (Map.fromList [("SKILL.md", hash)]) (Just commit) Skill Nothing Nothing Nothing
                       ]

-- ---------------------------------------------------------------------

statusSpec :: Spec
statusSpec = describe "installStatus" $ do
  it "returns nothing when nothing is installed" $
    withScene $ \sc -> do
      _ <- simple sc
      installStatus (scDirs sc) `shouldReturn` Right []

  it "is Left when the subscriptions file has problems" $
    withScene $ \sc -> do
      _ <- simple sc
      writeUtf8 (dirsSubscriptions (scDirs sc)) "format: 99\ncatalogs: nonsense\n"
      r <- installStatus (scDirs sc)
      r `shouldSatisfy` isLeft

  it "says up to date, with no changes, right after install" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      ss <- statuses sc
      map statusUpdate ss `shouldBe` [UpToDate, UpToDate]
      map statusChanges ss `shouldBe` [[], []]
      map (installedTool . statusInstall) ss `shouldBe` [Just ClaudeCode, Just Codex]

  it "says up to date for a referenced entry right after install" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/tidy"])
      statusOf sc "official/tidy" ClaudeCode `shouldReturn` (UpToDate, [])

  it "says up to date for a referenced entry although upstream has newer commits" $
    withScene $ \sc -> do
      -- The upstream repo has a second commit; the entry pins the first.
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      _ <- bump sc "official" [("README.md", "More words.\n")]
      updateOf sc "official/tidy" ClaudeCode `shouldReturn` UpToDate

  it "says update available when a newer catalog commit changed the entry's folder" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpdateAvailable
      updateOf sc "official/restate" Codex `shouldReturn` UpdateAvailable

  it "says update available when the new commit adds a file to the entry's folder" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bump sc "official" [("components/restate/extra.md", "new\n")]
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpdateAvailable

  it "says update available when the new commit deletes a file from the entry's folder" $
    withScene $ \sc -> do
      void (addCat sc "official" simpleEntries [("components/restate/refs/guide.md", guide)])
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      removeFile (catRepo sc "official" </> "components" </> "restate" </> "refs" </> "guide.md")
      _ <- bump sc "official" []
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpdateAvailable

  it "says up to date when a newer catalog commit doesn't touch the entry's folder" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <-
        bump
          sc
          "official"
          [ ("components/claude-only/SKILL.md", skillMd "claude-only" <> "Changed.\n")
          , ("NOTES.md", "Not an entry.\n")
          ]
      statusOf sc "official/restate" ClaudeCode `shouldReturn` (UpToDate, [])
      statusOf sc "official/restate" Codex `shouldReturn` (UpToDate, [])

  it "judges each entry by its own folder" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      _ <- bump sc "official" [("components/claude-only/SKILL.md", skillMd "claude-only" <> "Changed.\n")]
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpToDate
      updateOf sc "official/claude-only" ClaudeCode `shouldReturn` UpdateAvailable

  it "says update available for a referenced entry whose source.commit changed" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/tidy"])
      _ <- repin sc std
      updateOf sc "official/tidy" ClaudeCode `shouldReturn` UpdateAvailable
      updateOf sc "official/tidy" Codex `shouldReturn` UpdateAvailable

  it "says update available for a path catalog entry edited after install" $
    withScene $ \sc -> do
      dir <- mkPathCat sc "local" [stored "mine"]
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["local/mine"])
      statusOf sc "local/mine" ClaudeCode `shouldReturn` (UpToDate, [])
      writeUtf8 (dir </> "components" </> "mine" </> "SKILL.md") (skillMd "mine" <> "Edited.\n")
      updateOf sc "local/mine" ClaudeCode `shouldReturn` UpdateAvailable

  describe "a referenced entry installed by Pantry 0.1.0, without source_commit" $ do
    it "compares hashes with the sources cache: up to date when they match" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/tidy"])
        stripSourceCommit sc
        statusOf sc "official/tidy" ClaudeCode `shouldReturn` (UpToDate, [])

    it "is unknown when the sources cache is deleted" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/tidy"])
        stripSourceCommit sc
        removePathForcibly (sourcesCache (scDirs sc))
        statusOf sc "official/tidy" ClaudeCode `shouldReturn` (UpdateUnknown, [])

    it "is unknown, and also reports changed files" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/tidy"])
        stripSourceCommit sc
        removePathForcibly (sourcesCache (scDirs sc))
        writeUtf8 (claudeSkills sc </> "tidy" </> "notes.md") "mine\n"
        statusOf sc "official/tidy" ClaudeCode
          `shouldReturn` (UpdateUnknown, [FileChanged "notes.md"])

    it "is unknown when the catalog moves to an upstream commit Pantry hasn't fetched" $
      withScene $ \sc -> do
        std <- standard sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/tidy"])
        stripSourceCommit sc
        _ <- repin sc std
        statusOf sc "official/tidy" ClaudeCode `shouldReturn` (UpdateUnknown, [])

    it "upgrades that install without names, with no old commit" $
      withScene $ \sc -> do
        std <- standard sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/tidy"])
        stripSourceCommit sc
        c2 <- repin sc std
        (notes, items) <- planUp sc (upReq [])
        notes `shouldBe` []
        map upgradeName items `shouldBe` ["tidy"]
        map upgradeWas items `shouldBe` [Nothing]
        (_, installed) <- upgradeOk sc (upReq [])
        map installedSourceCommit installed `shouldBe` [Just c2]

    it "skips that install without names when its files changed" $
      withScene $ \sc -> do
        std <- standard sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/tidy"])
        stripSourceCommit sc
        _ <- repin sc std
        writeUtf8 (claudeSkills sc </> "tidy" </> "notes.md") "mine\n"
        statusOf sc "official/tidy" ClaudeCode
          `shouldReturn` (UpdateUnknown, [FileChanged "notes.md"])
        planUp sc (upReq [])
          `shouldReturn` ([SkippedChanged "official/tidy" (Just ClaudeCode) (claudeSkills sc </> "tidy")], [])

    it "is not unknown when the record has source_commit, even with the cache deleted" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/tidy"])
        removePathForcibly (sourcesCache (scDirs sc))
        updateOf sc "official/tidy" ClaudeCode `shouldReturn` UpToDate

  it "never says unknown for a stored entry" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      removePathForcibly (sourcesCache (scDirs sc))
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpToDate

  describe "changed files" $ do
    it "lists changed, added, and deleted files sorted by path" $
      withScene $ \sc -> do
        void (addCat sc "official" simpleEntries [("components/restate/refs/guide.md", guide)])
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        let folder = claudeSkills sc </> "restate"
        writeUtf8 (folder </> "SKILL.md") "edited\n"
        writeUtf8 (folder </> "extra.txt") "added\n"
        removeFile (folder </> "refs" </> "guide.md")
        statusOf sc "official/restate" ClaudeCode
          `shouldReturn` ( UpToDate
                         , [FileChanged "SKILL.md", FileAdded "extra.txt", FileDeleted "refs/guide.md"]
                         )

    it "reports a file added in a new subfolder with its relative path" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        let folder = claudeSkills sc </> "restate"
        createDirectoryIfMissing True (folder </> "new")
        writeUtf8 (folder </> "new" </> "f.txt") "x\n"
        statusOf sc "official/restate" ClaudeCode `shouldReturn` (UpToDate, [FileAdded "new/f.txt"])

    it "reports a whole folder that is gone as deleted files" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        removePathForcibly (claudeSkills sc </> "restate")
        statusOf sc "official/restate" ClaudeCode
          `shouldReturn` (UpToDate, [FileDeleted "LICENSE", FileDeleted "SKILL.md"])

    it "reports changes of one tool's folder only" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        writeUtf8 (codexSkills sc </> "restate" </> "SKILL.md") "edited\n"
        statusOf sc "official/restate" ClaudeCode `shouldReturn` (UpToDate, [])
        statusOf sc "official/restate" Codex `shouldReturn` (UpToDate, [FileChanged "SKILL.md"])

    it "reports an update and changed files together" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        writeUtf8 (claudeSkills sc </> "restate" </> "LICENSE") "mine\n"
        _ <- bumpRestate sc
        statusOf sc "official/restate" ClaudeCode
          `shouldReturn` (UpdateAvailable, [FileChanged "LICENSE"])

  describe "the order" $ do
    it "sorts by catalog, then entry, then tool" $
      withScene $ \sc -> do
        _ <- simple sc
        void (addCat sc "zeta" [stored "alpha"] [])
        env <- withTools sc
        -- Install in an order that is not the sorted one.
        _ <- installOk sc env (req ["zeta/alpha"])
        _ <- installOk sc env (req ["official/restate"])
        _ <- installOk sc env (onTool ClaudeCode ["official/claude-only"])
        ss <- statuses sc
        -- cli.md: sorted by catalog, entry, then tool.
        [ (installedCatalog i, installedEntry i, installedTool i)
          | s <- ss
          , let i = statusInstall s
          ]
          `shouldBe` [ ("official", "claude-only", Just ClaudeCode)
                     , ("official", "restate", Just ClaudeCode)
                     , ("official", "restate", Just Codex)
                     , ("zeta", "alpha", Just ClaudeCode)
                     , ("zeta", "alpha", Just Codex)
                     ]

-- ---------------------------------------------------------------------

statusUnavailableSpec :: Spec
statusUnavailableSpec = describe "installStatus when the install can't be made from the catalog" $ do
  let -- Install restate for Claude Code, break the catalog, and check the
      -- state, with and without a changed file.
      scenario name breakIt expected =
        describe name $ do
          it "gives the state" $
            withScene $ \sc -> do
              _ <- simple sc
              env <- withClaudeOnly sc
              _ <- installOk sc env (req ["official/restate"])
              _ <- breakIt sc
              statusOf sc "official/restate" ClaudeCode `shouldReturn` (Unavailable expected, [])
          it "reports changed files alongside" $
            withScene $ \sc -> do
              _ <- simple sc
              env <- withClaudeOnly sc
              _ <- installOk sc env (req ["official/restate"])
              _ <- breakIt sc
              writeUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") "edited\n"
              statusOf sc "official/restate" ClaudeCode
                `shouldReturn` (Unavailable expected, [FileChanged "SKILL.md"])

  scenario "the catalog was removed from the subscriptions" (\sc -> removeCatalog (scDirs sc) "official" `shouldReturn` Right ()) CatalogRemoved

  scenario "the catalog's fetched copy is missing" (\sc -> removePathForcibly (dirsCache (scDirs sc) </> "official")) CatalogNotFetched

  scenario "the catalog has no recorded commit" (\sc -> removePathForcibly (dirsState (scDirs sc))) CatalogNotFetched

  scenario
    "the entry was removed from the catalog"
    (\sc -> void (setEntries sc [(stored "claude-only") {eTools = ["claude-code"]}]))
    EntryRemoved

  scenario
    "the entry is now planned"
    (\sc -> void (setEntries sc (planned "restate" : drop 1 simpleEntries)))
    NowPlanned

  scenario
    "the entry is no longer a skill"
    ( \sc ->
        void $
          bump
            sc
            "official"
            [ ("catalog.yaml", catalogYaml ((stored "restate") {eType = "agent"} : drop 1 simpleEntries))
            , ("components/restate/agent.md", "---\nname: restate\ndescription: Restates.\n---\nBody\n")
            , ("components/restate/agent.toml", "name = \"restate\"\ndescription = \"Restates.\"\ndeveloper_instructions = \"Body\"\n")
            ]
    )
    (NoLongerA Skill)

  scenario
    "the entry no longer works with the tool"
    (\sc -> void (setEntries sc ((stored "restate") {eTools = ["codex"]} : drop 1 simpleEntries)))
    (NoLongerWorksWith ClaudeCode)

  it "says the catalog has problems for a path catalog that fails validation" $
    withScene $ \sc -> do
      dir <- mkPathCat sc "local" [stored "mine"]
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["local/mine"])
      writeUtf8 (dir </> "catalog.yaml") "format: 99\n"
      statusOf sc "local/mine" ClaudeCode `shouldReturn` (Unavailable CatalogHasProblems, [])

  it "reports changed files with a path catalog that has problems" $
    withScene $ \sc -> do
      dir <- mkPathCat sc "local" [stored "mine"]
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["local/mine"])
      writeUtf8 (dir </> "catalog.yaml") "format: 99\n"
      writeUtf8 (claudeSkills sc </> "mine" </> "SKILL.md") "edited\n"
      statusOf sc "local/mine" ClaudeCode
        `shouldReturn` (Unavailable CatalogHasProblems, [FileChanged "SKILL.md"])

  it "judges each tool on its own when works_with drops one" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- setEntries sc ((stored "restate") {eTools = ["claude-code"]} : drop 1 simpleEntries)
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpToDate
      updateOf sc "official/restate" Codex `shouldReturn` Unavailable (NoLongerWorksWith Codex)

  it "judges each install on its own when one catalog is gone" $
    withScene $ \sc -> do
      _ <- simple sc
      void (addCat sc "zeta" [stored "alpha"] [])
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "zeta/alpha"])
      removeCatalog (scDirs sc) "zeta" `shouldReturn` Right ()
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpToDate
      updateOf sc "zeta/alpha" ClaudeCode `shouldReturn` Unavailable CatalogRemoved

  it "uses the entry removal even when the catalog also moved on" $
    withScene $ \sc -> do
      -- SPEC GAP: installs.md checks the entry before comparing versions, so
      -- a removed entry is never "update available".
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      _ <- setEntries sc (drop 1 simpleEntries)
      updateOf sc "official/restate" ClaudeCode `shouldReturn` Unavailable EntryRemoved

-- ---------------------------------------------------------------------

renderStatusSpec :: Spec
renderStatusSpec = describe "renderStatus" $ do
  it "prints the header and aligned columns of cli.md" $
    rows
      ( renderStatus
          [ st "sharpen" "mine" ClaudeCode UpToDate [FileChanged "SKILL.md"]
          , st "restate" "official" ClaudeCode UpdateAvailable []
          , st "restate" "official" Codex UpToDate []
          ]
      )
      `shouldBe` [ "ENTRY             TOOL         VERSION  STATE"
                 , "mine/sharpen      claude-code  -        changed"
                 , "official/restate  claude-code  -        update available"
                 , "official/restate  codex        -        up to date"
                 ]

  it "widens the columns to the longest value" $
    rows (renderStatus [st "a" "b" Codex UpToDate [], st "much-longer-entry" "catalog-name" ClaudeCode UpToDate []])
      `shouldBe` [ Text.justifyLeft 32 ' ' "ENTRY" <> "TOOL         VERSION  STATE"
                 , Text.justifyLeft 32 ' ' "b/a" <> "codex        -        up to date"
                 , "catalog-name/much-longer-entry  claude-code  -        up to date"
                 ]

  it "prints nothing installed for an empty record" $
    Text.strip (renderStatus []) `shouldBe` "nothing installed"

  it "prints no header for an empty record" $
    renderStatus [] `shouldSatisfy` (not . Text.isInfixOf "ENTRY")

  it "writes update available, changed" $
    stateColumn (st "a" "c" Codex UpdateAvailable [FileAdded "x"]) `shouldBe` "update available, changed"

  it "writes unknown" $
    stateColumn (st "a" "c" Codex UpdateUnknown []) `shouldBe` "unknown"

  it "writes each state about the catalog or the entry, alone and with , changed" $
    forM_
      [ (CatalogRemoved, "catalog removed")
      , (CatalogNotFetched, "catalog not fetched")
      , (CatalogHasProblems, "catalog has problems")
      , (EntryRemoved, "entry removed")
      , (NowPlanned, "now planned")
      , (NoLongerA Skill, "no longer a skill")
      , (NoLongerWorksWith Codex, "no longer works with codex")
      , (NoLongerWorksWith ClaudeCode, "no longer works with claude-code")
      ]
      $ \(u, text) -> do
        stateColumn (st "a" "c" Codex (Unavailable u) []) `shouldBe` text
        stateColumn (st "a" "c" Codex (Unavailable u) [FileDeleted "x"]) `shouldBe` text <> ", changed"
        unavailableText u `shouldBe` text
  where
    stateColumn s = case rows (renderStatus [s]) of
      [_, row] -> Text.strip (last (Text.splitOn "  " row))
      other -> error ("expected a header and one row: " <> show other)

-- ---------------------------------------------------------------------

renderStatusSpansSpec :: Spec
renderStatusSpansSpec = describe "renderStatusSpans" $ do
  let styled spans = [(s, Text.strip t) | Span (Just s) t <- spans]
      stateParts spans = filter ((/= Bold) . fst) (styled spans)
      one u cs = stateParts (renderStatusSpans [st "a" "c" Codex u cs])
      changedFile = [FileChanged "x"]
      samples =
        [ []
        , [st "sharpen" "mine" ClaudeCode UpToDate [FileChanged "SKILL.md"]]
        , [ st "restate" "official" ClaudeCode UpdateAvailable []
          , st "restate" "official" Codex UpToDate []
          , st "much-longer-entry" "catalog-name" Codex UpdateUnknown changedFile
          , st "x" "y" Codex (Unavailable EntryRemoved) changedFile
          ]
        ]

  it "has the text of renderStatus" $
    mapM_ (\ss -> spansText (renderStatusSpans ss) `shouldBe` renderStatus ss) samples

  it "has the text nothing installed for an empty record" $
    spansText (renderStatusSpans []) `shouldBe` "nothing installed\n"

  it "colors nothing for an empty record" $
    styled (renderStatusSpans []) `shouldBe` []

  -- SPEC GAP: the header may be one bold span or one per word.
  it "makes the header words bold" $
    concatMap (Text.words . snd) (filter ((== Bold) . fst) (styled (renderStatusSpans [st "a" "c" Codex UpToDate []])))
      `shouldBe` ["ENTRY", "TOOL", "VERSION", "STATE"]

  it "colors up to date green" $
    one UpToDate [] `shouldBe` [(Green, "up to date")]

  it "colors update available and unknown yellow" $ do
    one UpdateAvailable [] `shouldBe` [(Yellow, "update available")]
    one UpdateUnknown [] `shouldBe` [(Yellow, "unknown")]

  it "colors an up to date install with changed files as just changed, yellow" $
    one UpToDate changedFile `shouldBe` [(Yellow, "changed")]

  it "colors each part of update available, changed yellow, with the comma plain" $ do
    one UpdateAvailable changedFile `shouldBe` [(Yellow, "update available"), (Yellow, "changed")]
    let spans = renderStatusSpans [st "a" "c" Codex UpdateAvailable changedFile]
    spansText spans `shouldSatisfy` Text.isInfixOf "update available, changed"
    [t | Span (Just _) t <- spans] `shouldSatisfy` all (not . Text.isInfixOf ",")

  it "colors every other state red, alone and with changed" $
    forM_ [CatalogRemoved, CatalogNotFetched, CatalogHasProblems, EntryRemoved, NowPlanned, NoLongerA Agent, NoLongerWorksWith Codex] $ \u -> do
      one (Unavailable u) [] `shouldBe` [(Red, unavailableText u)]
      one (Unavailable u) changedFile `shouldBe` [(Red, unavailableText u), (Yellow, "changed")]

  it "colors entry removed, changed as red then yellow" $
    one (Unavailable EntryRemoved) changedFile `shouldBe` [(Red, "entry removed"), (Yellow, "changed")]

  it "colors the state of each row on its own" $
    stateParts
      ( renderStatusSpans
          [ st "a" "c" Codex UpToDate []
          , st "b" "c" Codex UpdateAvailable []
          , st "c" "c" Codex (Unavailable CatalogRemoved) []
          ]
      )
      `shouldBe` [(Green, "up to date"), (Yellow, "update available"), (Red, "catalog removed")]

-- ---------------------------------------------------------------------

planNoNamesSpec :: Spec
planNoNamesSpec = describe "planUpgrade with no names" $ do
  it "returns no items and no notes when nothing needs upgrading" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      planUp sc (upReq []) `shouldReturn` ([], [])

  it "returns no items when nothing is installed" $
    withScene $ \sc -> do
      _ <- simple sc
      planUp sc (upReq []) `shouldReturn` ([], [])

  it "plans an install with an update, for the tools it is installed in, remembering the old commit" $
    withScene $ \sc -> do
      old <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      (notes, items) <- planUp sc (upReq [])
      notes `shouldBe` []
      map upgradeName items `shouldBe` ["restate"]
      map (planTools . upgradePlan) items `shouldBe` [[ClaudeCode, Codex]]
      map (planFolders . upgradePlan) items
        `shouldBe` [[claudeSkills sc </> "restate", codexSkills sc </> "restate"]]
      map upgradeWas items `shouldBe` [Just old]

  it "plans only the installs with an update" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      _ <- bumpRestate sc
      (_, items) <- planUp sc (upReq [])
      map upgradeName items `shouldBe` ["restate"]

  it "plans an unknown install, with no old commit" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      stripSourceCommit sc
      removePathForcibly (sourcesCache (scDirs sc))
      (notes, items) <- planUp sc (upReq [])
      notes `shouldBe` []
      map upgradeName items `shouldBe` ["tidy"]
      map upgradeWas items `shouldBe` [Nothing]

  it "plans a referenced entry with the upstream commit it was installed at as the old one" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      _ <- repin sc std
      (_, items) <- planUp sc (upReq [])
      map upgradeName items `shouldBe` ["tidy"]
      map upgradeWas items `shouldBe` [Just (upC1 (stUp std))]

  it "skips an install whose files changed, with SkippedChanged, and plans nothing" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      let folder = claudeSkills sc </> "restate"
      writeUtf8 (folder </> "LICENSE") "mine\n"
      planUp sc (upReq []) `shouldReturn` ([SkippedChanged "official/restate" (Just ClaudeCode) folder], [])

  it "skips only the changed tool's folder and upgrades the other tool" $
    withScene $ \sc -> do
      -- SPEC GAP: the docs say the skip is per install, "NAME for TOOL", so
      -- the unchanged tool's folder is still upgraded.
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      writeUtf8 (claudeSkills sc </> "restate" </> "LICENSE") "mine\n"
      (notes, items) <- planUp sc (upReq [])
      notes `shouldBe` [SkippedChanged "official/restate" (Just ClaudeCode) (claudeSkills sc </> "restate")]
      map (planTools . upgradePlan) items `shouldBe` [[Codex]]
      map (planFolders . upgradePlan) items `shouldBe` [[codexSkills sc </> "restate"]]

  it "doesn't mention an up-to-date install whose files changed" $
    withScene $ \sc -> do
      -- SPEC GAP: only installs in the state "update available" or
      -- "unknown" are candidates, so there is nothing to skip.
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      writeUtf8 (claudeSkills sc </> "restate" </> "LICENSE") "mine\n"
      planUp sc (upReq []) `shouldReturn` ([], [])

  it "skips an install whose entry was removed, with SkippedUnavailable, and upgrades the rest" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      _ <- bump sc "official" [("components/claude-only/SKILL.md", skillMd "claude-only" <> "New.\n")]
      _ <- setEntries sc (drop 1 simpleEntries)
      (notes, items) <- planUp sc (upReq [])
      notes `shouldBe` [SkippedUnavailable "official/restate" EntryRemoved]
      map upgradeName items `shouldBe` ["claude-only"]

  it "skips an install whose catalog was removed" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      removeCatalog (scDirs sc) "official" `shouldReturn` Right ()
      planUp sc (upReq []) `shouldReturn` ([SkippedUnavailable "official/restate" CatalogRemoved], [])

  it "leaves the installed folder and the record alone, planning only" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      beforeRecs <- readInstalls (scDirs sc)
      void (planUp sc (upReq []))
      readInstalls (scDirs sc) `shouldReturn` beforeRecs
      readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"

-- ---------------------------------------------------------------------

planNamesSpec :: Spec
planNamesSpec = describe "planUpgrade with names" $ do
  it "says AlreadyUpToDate for an up-to-date entry" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      planUp sc (upReq ["official/restate"]) `shouldReturn` ([AlreadyUpToDate "official/restate"], [])

  it "finds an entry by its bare name, and reports it as CATALOG/ENTRY" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      planUp sc (upReq ["restate"]) `shouldReturn` ([AlreadyUpToDate "official/restate"], [])

  it "plans only the named entry" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      _ <- bump sc "official" [("components/claude-only/SKILL.md", skillMd "claude-only" <> "New.\n"), ("components/restate/SKILL.md", newRestateSkill)]
      (notes, items) <- planUp sc (upReq ["claude-only"])
      notes `shouldBe` []
      map upgradeName items `shouldBe` ["claude-only"]

  it "says AlreadyUpToDate for one name and plans another" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      _ <- bump sc "official" [("components/claude-only/SKILL.md", skillMd "claude-only" <> "New.\n")]
      (notes, items) <- planUp sc (upReq ["restate", "claude-only"])
      notes `shouldBe` [AlreadyUpToDate "official/restate"]
      map upgradeName items `shouldBe` ["claude-only"]

  it "plans a named referenced entry whose source.commit changed" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      _ <- repin sc std
      (notes, items) <- planUp sc (upReq ["official/tidy"])
      notes `shouldBe` []
      map upgradeName items `shouldBe` ["tidy"]

  it "plans an unknown install when it is named" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      stripSourceCommit sc
      removePathForcibly (sourcesCache (scDirs sc))
      (_, items) <- planUp sc (upReq ["tidy"])
      map upgradeName items `shouldBe` ["tidy"]

  describe "a folder whose files changed" $ do
    it "gives UpgradeFolderChanged without --force" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        _ <- bumpRestate sc
        writeUtf8 (claudeSkills sc </> "restate" </> "LICENSE") "mine\n"
        planUpProblems sc (upReq ["official/restate"])
          `shouldReturn` [UpgradeFolderChanged (claudeSkills sc </> "restate")]

    it "plans the upgrade with --force" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        _ <- bumpRestate sc
        writeUtf8 (claudeSkills sc </> "restate" </> "LICENSE") "mine\n"
        (notes, items) <- planUp sc (upForce ["official/restate"])
        notes `shouldBe` []
        map upgradeName items `shouldBe` ["restate"]

    it "stops the whole upgrade when one of two named folders changed, without --force" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate", "official/claude-only"])
        _ <- bump sc "official" [("components/claude-only/SKILL.md", skillMd "claude-only" <> "New.\n"), ("components/restate/SKILL.md", newRestateSkill)]
        writeUtf8 (claudeSkills sc </> "restate" </> "LICENSE") "mine\n"
        planUpProblems sc (upReq ["restate", "claude-only"])
          `shouldReturn` [UpgradeFolderChanged (claudeSkills sc </> "restate")]

    it "upgrades with --force when the folder was deleted" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        _ <- bumpRestate sc
        removePathForcibly (claudeSkills sc </> "restate")
        (_, items) <- planUp sc (upForce ["official/restate"])
        map upgradeName items `shouldBe` ["restate"]

  describe "an entry that can't be installed from its catalog" $ do
    it "gives CantUpgrade for a removed entry" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        _ <- setEntries sc (drop 1 simpleEntries)
        planUpProblems sc (upReq ["official/restate"])
          `shouldReturn` [CantUpgrade "official/restate" EntryRemoved]

    it "gives CantUpgrade for a removed catalog, even with --force" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        removeCatalog (scDirs sc) "official" `shouldReturn` Right ()
        planUpProblems sc (upForce ["restate"])
          `shouldReturn` [CantUpgrade "official/restate" CatalogRemoved]

    it "gives CantUpgrade for an entry that is now planned" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        _ <- setEntries sc (planned "restate" : drop 1 simpleEntries)
        planUpProblems sc (upReq ["restate"]) `shouldReturn` [CantUpgrade "official/restate" NowPlanned]

    it "gives CantUpgrade for a catalog that isn't fetched" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        removePathForcibly (dirsCache (scDirs sc) </> "official")
        planUpProblems sc (upReq ["restate"])
          `shouldReturn` [CantUpgrade "official/restate" CatalogNotFetched]

    it "reports one problem per unavailable name" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate", "official/claude-only"])
        _ <- bump sc "official" (("catalog.yaml", catalogYaml [stored "other"]) : defaultFiles (stored "other"))
        ps <- planUpProblems sc (upReq ["restate", "claude-only"])
        ps
          `shouldMatchList` [ CantUpgrade "official/restate" EntryRemoved
                            , CantUpgrade "official/claude-only" EntryRemoved
                            ]

  describe "a name that can't be found" $ do
    it "gives UpgradeNotInstalled with the name as given" $
      withScene $ \sc -> do
        _ <- simple sc
        planUpProblems sc (upReq ["official/restate"])
          `shouldReturn` [UpgradeNotInstalled "official/restate"]
        planUpProblems sc (upReq ["nope"]) `shouldReturn` [UpgradeNotInstalled "nope"]

    it "looks in the install record, not the catalog" $
      withScene $ \sc -> do
        _ <- simple sc
        -- In the catalog, but not installed.
        planUpProblems sc (upReq ["claude-only"]) `shouldReturn` [UpgradeNotInstalled "claude-only"]

    it "reports every problem and upgrades nothing" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        _ <- bumpRestate sc
        planUpProblems sc (upReq ["restate", "ghost", "phantom"])
          `shouldReturn` [UpgradeNotInstalled "ghost", UpgradeNotInstalled "phantom"]
        readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"

    it "gives UpgradeAmbiguous for a bare name installed from two catalogs, sorted" $
      withScene $ \sc -> do
        _ <- simple sc
        void (addCat sc "extra" [stored "restate"] [])
        env <- withTools sc
        _ <- installOk sc env (onTool ClaudeCode ["official/restate"])
        _ <- installOk sc env (onTool Codex ["extra/restate"])
        planUpProblems sc (upReq ["restate"])
          `shouldReturn` [UpgradeAmbiguous "restate" ["extra/restate", "official/restate"]]

    it "accepts CATALOG/ENTRY when the bare name is ambiguous" $
      withScene $ \sc -> do
        _ <- simple sc
        void (addCat sc "extra" [stored "restate"] [])
        env <- withTools sc
        _ <- installOk sc env (onTool ClaudeCode ["official/restate"])
        _ <- installOk sc env (onTool Codex ["extra/restate"])
        planUp sc (upReq ["extra/restate"]) `shouldReturn` ([AlreadyUpToDate "extra/restate"], [])

-- ---------------------------------------------------------------------

planToolsSpec :: Spec
planToolsSpec = describe "tools" $ do
  it "installs only into the recorded tools, never a new tool" $
    withScene $ \sc -> do
      _ <- simple sc
      envClaude <- withClaudeOnly sc
      _ <- installOk sc envClaude (req ["official/restate"])
      -- Codex shows up later.
      createDirectoryIfMissing True (home sc </> ".codex")
      _ <- bumpRestate sc
      (_, items) <- planUp sc (upReq [])
      map (planTools . upgradePlan) items `shouldBe` [[ClaudeCode]]
      (_, installed) <- upgradeOk sc (upReq [])
      map installedTool installed `shouldBe` [Just ClaudeCode]
      doesPathExist (codexSkills sc </> "restate") `shouldReturn` False
      map installedTool <$> readInstalls (scDirs sc) `shouldReturn` [Just ClaudeCode]

  it "plans only the tools still in the record after one tool's copy was uninstalled" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      -- Uninstalling one tool's copy leaves the other recorded.
      _ <- uninstallOk sc (ureq ["restate"]) {uninstallTool = Just Codex}
      (_, items) <- planUp sc (upReq [])
      map (planTools . upgradePlan) items `shouldBe` [[ClaudeCode]]

  it "leaves a tool's folder alone and notes ToolDropped when works_with drops the tool" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <-
        bump
          sc
          "official"
          [ ("catalog.yaml", catalogYaml ((stored "restate") {eTools = ["claude-code"]} : drop 1 simpleEntries))
          , ("components/restate/SKILL.md", newRestateSkill)
          ]
      let codexFolder = codexSkills sc </> "restate"
      beforeRecs <- filter ((== Just Codex) . installedTool) <$> readInstalls (scDirs sc)
      (notes, items) <- planUp sc (upReq [])
      notes `shouldBe` [ToolDropped "official/restate" Codex codexFolder]
      map (planTools . upgradePlan) items `shouldBe` [[ClaudeCode]]
      map (planFolders . upgradePlan) items `shouldBe` [[claudeSkills sc </> "restate"]]
      _ <- upgradeOk sc (upReq [])
      readUtf8 (codexFolder </> "SKILL.md") `shouldReturn` skillMd "restate"
      readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` newRestateSkill
      afterRecs <- filter ((== Just Codex) . installedTool) <$> readInstalls (scDirs sc)
      afterRecs `shouldBe` beforeRecs

  it "notes ToolDropped for a named entry too" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <-
        bump
          sc
          "official"
          [ ("catalog.yaml", catalogYaml ((stored "restate") {eTools = ["claude-code"]} : drop 1 simpleEntries))
          , ("components/restate/SKILL.md", newRestateSkill)
          ]
      (notes, items) <- planUp sc (upReq ["official/restate"])
      notes `shouldBe` [ToolDropped "official/restate" Codex (codexSkills sc </> "restate")]
      map (planTools . upgradePlan) items `shouldBe` [[ClaudeCode]]

  it "doesn't touch the dropped tool's folder even when its files changed" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <-
        bump
          sc
          "official"
          [ ("catalog.yaml", catalogYaml ((stored "restate") {eTools = ["claude-code"]} : drop 1 simpleEntries))
          , ("components/restate/SKILL.md", newRestateSkill)
          ]
      writeUtf8 (codexSkills sc </> "restate" </> "SKILL.md") "mine\n"
      _ <- upgradeOk sc (upReq ["official/restate"])
      readUtf8 (codexSkills sc </> "restate" </> "SKILL.md") `shouldReturn` "mine\n"

  it "fails for a named entry that works with none of the tools it's installed for" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/restate"])
      _ <-
        bump
          sc
          "official"
          [ ("catalog.yaml", catalogYaml ((stored "restate") {eTools = ["claude-code"]} : drop 1 simpleEntries))
          , ("components/restate/SKILL.md", newRestateSkill)
          ]
      planUpProblems sc (upReq ["official/restate"])
        `shouldReturn` [CantUpgrade "official/restate" (NoLongerWorksWith Codex)]
      readUtf8 (codexSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"

  it "only notes ToolDropped without names, even when every tool is dropped" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/restate"])
      _ <-
        bump
          sc
          "official"
          [ ("catalog.yaml", catalogYaml ((stored "restate") {eTools = ["claude-code"]} : drop 1 simpleEntries))
          , ("components/restate/SKILL.md", newRestateSkill)
          ]
      planUp sc (upReq [])
        `shouldReturn` ([ToolDropped "official/restate" Codex (codexSkills sc </> "restate")], [])

-- ---------------------------------------------------------------------

planChecksSpec :: Spec
planChecksSpec = describe "the checks of pantry install on the new version" $ do
  -- Catalogs that fail validation are never fetched, so a stored entry can't
  -- lose its SKILL.md. A referenced entry can: upstream isn't validated.
  it "gives UpgradeCheckFailed for a new version without SKILL.md, with no names" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      _ <- repinWithout sc std
      planUpProblems sc (upReq []) `shouldReturn` [UpgradeCheckFailed (NoSkillMd "official/tidy")]

  it "gives UpgradeCheckFailed for a new version without SKILL.md, with a name" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      _ <- repinWithout sc std
      planUpProblems sc (upReq ["tidy"]) `shouldReturn` [UpgradeCheckFailed (NoSkillMd "official/tidy")]

  it "gives UpgradeCheckFailed for a new requires that isn't installed" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <-
        bump
          sc
          "official"
          [ ("catalog.yaml", catalogYaml ((stored "restate") {eRequires = ["claude-only"]} : drop 1 simpleEntries))
          , ("components/restate/SKILL.md", newRestateSkill)
          ]
      planUpProblems sc (upReq [])
        `shouldReturn` [UpgradeCheckFailed (MissingRequires "official/restate" (Just ClaudeCode) ["claude-only"])]

  it "accepts a new requires that is installed" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      _ <-
        bump
          sc
          "official"
          [ ("catalog.yaml", catalogYaml ((stored "restate") {eRequires = ["claude-only"]} : drop 1 simpleEntries))
          , ("components/restate/SKILL.md", newRestateSkill)
          ]
      (_, installed) <- upgradeOk sc (upReq ["restate"])
      map installedEntry installed `shouldBe` ["restate"]

  it "gives UpgradeCheckFailed for a new version with a symlink" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      createFileLink "SKILL.md" (upDir (stUp std) </> "vendor" </> "pack" </> "skills" </> "tidy" </> "link")
      _ <- commitFiles (upDir (stUp std)) []
      _ <- repin sc std
      planUpProblems sc (upReq ["tidy"])
        `shouldReturn` [UpgradeCheckFailed (HasSymlink "official/tidy" "link")]

  it "upgrades nothing when one of two upgrades fails a check" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/tidy"])
      beforeRecs <- readInstalls (scDirs sc)
      _ <- repinWithout sc std
      _ <- bumpRestate sc
      planUpProblems sc (upReq [])
        `shouldReturn` [UpgradeCheckFailed (NoSkillMd "official/tidy")]
      readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"
      readUtf8 (claudeSkills sc </> "tidy" </> "SKILL.md") `shouldReturn` tidyMd "c1"
      readInstalls (scDirs sc) `shouldReturn` beforeRecs

  it "reports the check failure of a named entry along with a named entry that is fine" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/tidy"])
      _ <- repinWithout sc std
      _ <- bumpRestate sc
      planUpProblems sc (upReq ["restate", "tidy"])
        `shouldReturn` [UpgradeCheckFailed (NoSkillMd "official/tidy")]

-- ---------------------------------------------------------------------

runSpec' :: Spec
runSpec' = describe "runUpgrade" $ do
  it "replaces the folder with the new version: changed, added, and deleted files" $
    withScene $ \sc -> do
      void (addCat sc "official" simpleEntries [("components/restate/refs/guide.md", guide)])
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      removeFile (catRepo sc "official" </> "components" </> "restate" </> "refs" </> "guide.md")
      _ <- bump sc "official" [("components/restate/SKILL.md", newRestateSkill), ("components/restate/extra.md", "added\n")]
      _ <- upgradeOk sc (upReq [])
      let folder = claudeSkills sc </> "restate"
      readUtf8 (folder </> "SKILL.md") `shouldReturn` newRestateSkill
      readUtf8 (folder </> "extra.md") `shouldReturn` "added\n"
      doesFileExist (folder </> "refs" </> "guide.md") `shouldReturn` False
      readUtf8 (folder </> "LICENSE") `shouldReturn` mit

  it "records the new hashes and catalog_commit, and returns the records" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      oldRecords <- installOk sc env (req ["official/restate"])
      new <- bumpRestate sc
      (_, installed) <- upgradeOk sc (upReq [])
      map installedCatalogCommit installed `shouldBe` [Just new, Just new]
      map installedSourceCommit installed `shouldBe` [Nothing, Nothing]
      map installedFiles installed `shouldNotBe` map installedFiles oldRecords
      map (Map.keys . installedFiles) installed `shouldBe` replicate 2 ["LICENSE", "SKILL.md"]
      -- Only SKILL.md has a new hash.
      [ [k | (k, h) <- Map.toList (installedFiles n), Map.lookup k (installedFiles o) /= Just h]
        | (o, n) <- zip oldRecords installed
        ]
        `shouldBe` replicate 2 ["SKILL.md"]
      readInstalls (scDirs sc) >>= (`shouldMatchList` installed)

  it "leaves the folder up to date and unchanged by the next status" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      _ <- upgradeOk sc (upReq [])
      statusOf sc "official/restate" ClaudeCode `shouldReturn` (UpToDate, [])
      statusOf sc "official/restate" Codex `shouldReturn` (UpToDate, [])
      planUp sc (upReq []) `shouldReturn` ([], [])

  it "leaves other installs in the record as they were" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      others <- filter ((== "claude-only") . installedEntry) <$> readInstalls (scDirs sc)
      _ <- bumpRestate sc
      _ <- upgradeOk sc (upReq [])
      filter ((== "claude-only") . installedEntry) <$> readInstalls (scDirs sc) `shouldReturn` others
      length <$> readInstalls (scDirs sc) `shouldReturn` 2

  it "leaves no temporary folder beside the upgraded one" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      _ <- upgradeOk sc (upReq [])
      listDirectory (claudeSkills sc) `shouldReturn` ["restate"]

  it "upgrades a referenced entry: new files, the new source_commit, and the new catalog_commit" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      c2 <- repin sc std
      new <- Text.strip . Text.pack <$> git (catRepo sc "official") ["rev-parse", "HEAD"]
      (_, installed) <- upgradeOk sc (upReq [])
      map installedSourceCommit installed `shouldBe` [Just c2]
      map installedCatalogCommit installed `shouldBe` [Just new]
      let folder = claudeSkills sc </> "tidy"
      readUtf8 (folder </> "SKILL.md") `shouldReturn` tidyMd "c2"
      readUtf8 (folder </> "new.md") `shouldReturn` "added at c2\n"
      statusOf sc "official/tidy" ClaudeCode `shouldReturn` (UpToDate, [])

  it "upgrades a legacy referenced record with an unknown state, and records source_commit" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      stripSourceCommit sc
      removePathForcibly (sourcesCache (scDirs sc))
      (_, installed) <- upgradeOk sc (upReq [])
      map installedSourceCommit installed `shouldBe` [Just (upC1 (stUp std))]
      statusOf sc "official/tidy" ClaudeCode `shouldReturn` (UpToDate, [])

  it "upgrades a path catalog entry and records no catalog_commit" $
    withScene $ \sc -> do
      dir <- mkPathCat sc "local" [stored "mine"]
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["local/mine"])
      writeUtf8 (dir </> "components" </> "mine" </> "SKILL.md") (skillMd "mine" <> "Edited.\n")
      (_, installed) <- upgradeOk sc (upReq [])
      map installedCatalogCommit installed `shouldBe` [Nothing]
      readUtf8 (claudeSkills sc </> "mine" </> "SKILL.md") `shouldReturn` (skillMd "mine" <> "Edited.\n")

  it "replaces a folder whose files changed with --force, dropping the extra files" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- bumpRestate sc
      let folder = claudeSkills sc </> "restate"
      writeUtf8 (folder </> "LICENSE") "mine\n"
      writeUtf8 (folder </> "mine.txt") "mine\n"
      _ <- upgradeOk sc (upForce ["restate"])
      readUtf8 (folder </> "LICENSE") `shouldReturn` mit
      readUtf8 (folder </> "SKILL.md") `shouldReturn` newRestateSkill
      doesFileExist (folder </> "mine.txt") `shouldReturn` False
      statusOf sc "official/restate" ClaudeCode `shouldReturn` (UpToDate, [])

  it "doesn't touch a skipped, changed folder when upgrading the rest" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate", "official/claude-only"])
      _ <- bump sc "official" [("components/claude-only/SKILL.md", skillMd "claude-only" <> "New.\n"), ("components/restate/SKILL.md", newRestateSkill)]
      writeUtf8 (claudeSkills sc </> "restate" </> "LICENSE") "mine\n"
      (notes, _) <- upgradeOk sc (upReq [])
      notes `shouldBe` [SkippedChanged "official/restate" (Just ClaudeCode) (claudeSkills sc </> "restate")]
      readUtf8 (claudeSkills sc </> "restate" </> "LICENSE") `shouldReturn` "mine\n"
      readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"
      readUtf8 (claudeSkills sc </> "claude-only" </> "SKILL.md") `shouldReturn` (skillMd "claude-only" <> "New.\n")

  it "upgrades nothing when a copy fails for one of two entries" $
    withScene $ \sc -> do
      dir <- mkPathCat sc "local" [stored "one", stored "two"]
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["local/one", "local/two"])
      writeUtf8 (dir </> "components" </> "one" </> "SKILL.md") (skillMd "one" <> "New.\n")
      writeUtf8 (dir </> "components" </> "two" </> "SKILL.md") (skillMd "two" <> "New.\n")
      (_, items) <- planUp sc (upReq [])
      sort (map upgradeName items) `shouldBe` ["one", "two"]
      beforeRecs <- readInstalls (scDirs sc)
      -- The source of one entry goes away between the plan and the run.
      removePathForcibly (dir </> "components" </> "two")
      r <- runUpgrade (scDirs sc) items
      r `shouldSatisfy` isLeft
      readUtf8 (claudeSkills sc </> "one" </> "SKILL.md") `shouldReturn` skillMd "one"
      readUtf8 (claudeSkills sc </> "two" </> "SKILL.md") `shouldReturn` skillMd "two"
      readInstalls (scDirs sc) `shouldReturn` beforeRecs
      sort <$> listDirectory (claudeSkills sc) `shouldReturn` ["one", "two"]

  it "does nothing for no items" $
    withScene $ \sc -> do
      _ <- simple sc
      env <- withClaudeOnly sc
      installed <- installOk sc env (req ["official/restate"])
      runUpgrade (scDirs sc) [] `shouldReturn` Right ([], [])
      readInstalls (scDirs sc) `shouldReturn` installed
      doesDirectoryExist (claudeSkills sc </> "restate") `shouldReturn` True

-- ---------------------------------------------------------------------

renderPlanSpec :: Spec
renderPlanSpec = describe "renderUpgradePlan" $ do
  let old = "5ac8ead0123456789abcdef0123456789abcdef0"
  it "prints from with the catalog commit and was OLD for a stored entry of a url catalog" $
    withScene $ \sc -> do
      commit <- simple sc
      e <- entryOf sc "official/restate"
      let item = UpgradeItem (PlanItem e [claudeSkills sc </> "restate"] [ClaudeCode] Nothing) (Just old)
      renderUpgradePlan [item]
        `shouldBe` Text.unlines
          [ "upgrade official/restate"
          , "  from: the catalog official at " <> Text.take 7 commit <> ", components/restate, was 5ac8ead"
          , "  into: " <> Text.pack (claudeSkills sc </> "restate") <> " (claude-code)"
          ]

  it "lists every folder and its tool, one per line" $
    withScene $ \sc -> do
      commit <- simple sc
      e <- entryOf sc "official/restate"
      let item =
            UpgradeItem
              (PlanItem e [claudeSkills sc </> "restate", codexSkills sc </> "restate"] [ClaudeCode, Codex] Nothing)
              (Just old)
      renderUpgradePlan [item]
        `shouldBe` Text.unlines
          [ "upgrade official/restate"
          , "  from: the catalog official at " <> Text.take 7 commit <> ", components/restate, was 5ac8ead"
          , "  into: " <> Text.pack (claudeSkills sc </> "restate") <> " (claude-code)"
          , "        " <> Text.pack (codexSkills sc </> "restate") <> " (codex)"
          ]

  it "prints the upstream commit for a referenced entry" $
    withScene $ \sc -> do
      std <- standard sc
      e <- entryOf sc "official/tidy"
      let item = UpgradeItem (PlanItem e [claudeSkills sc </> "tidy"] [ClaudeCode] Nothing) (Just old)
      -- SPEC GAP: cli.md says "from is the same as for pantry install,
      -- followed by was OLD", and shows ", was OLD" for a stored entry. The
      -- same ", was" separator is assumed for a referenced entry.
      renderUpgradePlan [item]
        `shouldBe` Text.unlines
          [ "upgrade official/tidy"
          , "  from: " <> upstreamUrl (upDir (stUp std)) <> " vendor/pack/skills/tidy at " <> Text.take 7 (upC1 (stUp std)) <> ", was 5ac8ead"
          , "  into: " <> Text.pack (claudeSkills sc </> "tidy") <> " (claude-code)"
          ]

  it "leaves out was when the old commit is unknown" $
    withScene $ \sc -> do
      commit <- simple sc
      e <- entryOf sc "official/restate"
      let item = UpgradeItem (PlanItem e [claudeSkills sc </> "restate"] [ClaudeCode] Nothing) Nothing
      renderUpgradePlan [item]
        `shouldBe` Text.unlines
          [ "upgrade official/restate"
          , "  from: the catalog official at " <> Text.take 7 commit <> ", components/restate"
          , "  into: " <> Text.pack (claudeSkills sc </> "restate") <> " (claude-code)"
          ]

  it "leaves out was for a path catalog" $
    withScene $ \sc -> do
      dir <- mkPathCat sc "local" [stored "mine"]
      e <- entryOf sc "local/mine"
      let item = UpgradeItem (PlanItem e [claudeSkills sc </> "mine"] [ClaudeCode] Nothing) Nothing
      renderUpgradePlan [item]
        `shouldBe` Text.unlines
          [ "upgrade local/mine"
          , "  from: the catalog local in " <> Text.pack dir <> ", components/mine"
          , "  into: " <> Text.pack (claudeSkills sc </> "mine") <> " (claude-code)"
          ]

  it "prints one block per entry, in order" $
    withScene $ \sc -> do
      commit <- simple sc
      a <- entryOf sc "official/claude-only"
      b <- entryOf sc "official/restate"
      let block e n = UpgradeItem (PlanItem e [claudeSkills sc </> n] [ClaudeCode] Nothing) (Just old)
          text = renderUpgradePlan [block a "claude-only", block b "restate"]
      rows text
        `shouldBe` [ "upgrade official/claude-only"
                   , "  from: the catalog official at " <> Text.take 7 commit <> ", components/claude-only, was 5ac8ead"
                   , "  into: " <> Text.pack (claudeSkills sc </> "claude-only") <> " (claude-code)"
                   , "upgrade official/restate"
                   , "  from: the catalog official at " <> Text.take 7 commit <> ", components/restate, was 5ac8ead"
                   , "  into: " <> Text.pack (claudeSkills sc </> "restate") <> " (claude-code)"
                   ]

  it "prints nothing for no items" $
    renderUpgradePlan [] `shouldBe` ""

  it "shortens the old commit to 7 characters, and keeps a shorter one whole" $
    withScene $ \sc -> do
      _ <- simple sc
      e <- entryOf sc "official/restate"
      let item w = UpgradeItem (PlanItem e [claudeSkills sc </> "restate"] [ClaudeCode] Nothing) (Just w)
          wasPart = Text.takeWhileEnd (/= ',') . (!! 1) . Text.lines . renderUpgradePlan . pure . item
      wasPart (Text.replicate 40 "a") `shouldBe` " was aaaaaaa"
      wasPart "abc" `shouldBe` " was abc"

-- ---------------------------------------------------------------------
-- Statuses: broken, deprecated, and retired installs (issue #10)

-- | @restate@ with a status, caveats, and @replaced_by@, beside
-- @claude-only@, which it can be replaced by.
withStatus :: Text -> Maybe Text -> Maybe Text -> Text
withStatus s caveats replacedBy =
  addReplacedBy (catalogYaml [(stored "restate") {eStatus = Just s, eCaveats = caveats}, (stored "claude-only") {eTools = ["claude-code"]}])
  where
    -- The fixture has no replaced_by, so it goes right after the name.
    addReplacedBy = case replacedBy of
      Nothing -> id
      Just r -> Text.replace "  - name: restate\n" ("  - name: restate\n    replaced_by: " <> r <> "\n")

-- | Gives @restate@ that status in a new catalog commit, and a new
-- SKILL.md too when the 'Bool' is 'True'.
setStatus :: Sc -> Bool -> Text -> Maybe Text -> Maybe Text -> IO ()
setStatus sc newVersion s caveats replacedBy =
  void . bump sc "official" $
    ("catalog.yaml", withStatus s caveats replacedBy)
      : [("components/restate/SKILL.md", newRestateSkill) | newVersion]

-- | The catalog @official@ with @restate@ installed for Claude Code.
installedRestate :: Sc -> IO ()
installedRestate sc = do
  _ <- simple sc
  env <- withClaudeOnly sc
  void (installOk sc env (req ["official/restate"]))

noticeOf :: Sc -> IO (Maybe Notice)
noticeOf sc =
  statuses sc >>= \case
    [s] -> pure (statusNotice s)
    ss -> fail ("expected one status, got " <> show ss)

noticeRenderSpec :: Spec
noticeRenderSpec = describe "renderStatus with a notice" $ do
  let withNotice n u cs = (st "a" "c" Codex u cs) {statusNotice = Just n}
      stateColumn s = case rows (renderStatus [s]) of
        [header, row] -> Text.strip (Text.drop (Text.length (fst (Text.breakOn "STATE" header))) row)
        other -> error ("expected a header and one row: " <> show other)
      stateParts s = [(c, t) | Span (Just c) t <- renderStatusSpans [s], c /= Bold]
      notices =
        [ (NowBroken, "broken", Red)
        , (NowDeprecated Nothing, "deprecated", Yellow)
        , (NowDeprecated (Just "plain"), "deprecated, use plain", Yellow)
        , (NowRetired Nothing, "retired", Red)
        , (NowRetired (Just "plain"), "retired, use plain", Red)
        ]
      updates =
        [ (UpToDate, [], "up to date")
        , (UpdateAvailable, [], "update available")
        , (UpdateUnknown, [], "unknown")
        , (Unavailable EntryRemoved, [], "entry removed")
        , (Unavailable (NoLongerWorksWith Codex), [], "no longer works with codex")
        , (UpToDate, [FileChanged "x"], "changed")
        , (UpdateAvailable, [FileChanged "x"], "update available, changed")
        ]

  it "appends each notice after each update state" $
    forM_ notices $ \(n, nt, _) -> forM_ updates $ \(u, cs, ut) ->
      stateColumn (withNotice n u cs) `shouldBe` ut <> ", " <> nt

  it "writes update available, deprecated, use plain" $
    stateColumn (withNotice (NowDeprecated (Just "plain")) UpdateAvailable []) `shouldBe` "update available, deprecated, use plain"

  it "renders the notice text with noticeText" $
    forM_ notices $ \(n, nt, _) -> noticeText n `shouldBe` nt

  it "colors broken and retired red and deprecated yellow, as one span after the update state" $
    forM_ notices $ \(n, nt, c) -> do
      stateParts (withNotice n UpdateAvailable []) `shouldBe` [(Yellow, "update available"), (c, nt)]
      stateParts (withNotice n UpToDate [FileChanged "x"]) `shouldBe` [(Yellow, "changed"), (c, nt)]

  it "has the text of renderStatus" $
    forM_ notices $ \(n, _, _) -> forM_ updates $ \(u, cs, _) ->
      spansText (renderStatusSpans [withNotice n u cs]) `shouldBe` renderStatus [withNotice n u cs]

noticeStatusSpec :: Spec
noticeStatusSpec = describe "installStatus and the entry's status" $ do
  it "has no notice for a ready entry" $
    withScene $ \sc -> do
      installedRestate sc
      noticeOf sc `shouldReturn` Nothing

  it "has no notice for needs-work and experimental entries" $
    withScene $ \sc -> do
      installedRestate sc
      setStatus sc False "needs-work" (Just "Slow.") Nothing
      noticeOf sc `shouldReturn` Nothing
      setStatus sc False "experimental" Nothing Nothing
      noticeOf sc `shouldReturn` Nothing

  it "says NowBroken for a broken entry, with the update state as before" $
    withScene $ \sc -> do
      installedRestate sc
      setStatus sc True "broken" (Just "Fails on Linux.") Nothing
      noticeOf sc `shouldReturn` Just NowBroken
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpdateAvailable

  it "says NowDeprecated with replaced_by, or without" $
    withScene $ \sc -> do
      installedRestate sc
      setStatus sc False "deprecated" Nothing (Just "claude-only")
      noticeOf sc `shouldReturn` Just (NowDeprecated (Just "claude-only"))
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpToDate
      setStatus sc False "deprecated" (Just "Old.") Nothing
      noticeOf sc `shouldReturn` Just (NowDeprecated Nothing)

  it "says NowRetired with replaced_by, or without" $
    withScene $ \sc -> do
      installedRestate sc
      setStatus sc False "retired" Nothing (Just "claude-only")
      noticeOf sc `shouldReturn` Just (NowRetired (Just "claude-only"))
      setStatus sc False "retired" (Just "Gone.") Nothing
      noticeOf sc `shouldReturn` Just (NowRetired Nothing)

  it "keeps the notice when the entry no longer works with the tool" $
    withScene $ \sc -> do
      installedRestate sc
      let yaml = Text.replace "works_with: [claude-code, codex]\n    invocation: manual\n    description: About restate." "works_with: [codex]\n    invocation: manual\n    description: About restate." (withStatus "retired" Nothing (Just "claude-only"))
      _ <- bump sc "official" [("catalog.yaml", yaml)]
      noticeOf sc `shouldReturn` Just (NowRetired (Just "claude-only"))
      updateOf sc "official/restate" ClaudeCode `shouldReturn` Unavailable (NoLongerWorksWith ClaudeCode)

  it "shows the notice in the rendered table" $
    withScene $ \sc -> do
      installedRestate sc
      setStatus sc True "deprecated" Nothing (Just "claude-only")
      ss <- statuses sc
      rows (renderStatus ss)
        `shouldBe` [ "ENTRY             TOOL         VERSION  STATE"
                   , "official/restate  claude-code  -        update available, deprecated, use claude-only"
                   ]

noticeUpgradeSpec :: Spec
noticeUpgradeSpec = describe "planUpgrade and the entry's status" $ do
  describe "a broken entry" $ do
    it "is skipped with SkippedBroken without names and without --force" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "broken" (Just "Fails on Linux.") Nothing
        planUp sc (upReq []) `shouldReturn` ([SkippedBroken "official/restate"], [])

    it "is upgraded with --force and no names" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "broken" (Just "Fails on Linux.") Nothing
        (notes, items) <- upgradeOk sc (upForce [])
        notes `shouldBe` []
        map installedEntry items `shouldBe` ["restate"]
        readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` newRestateSkill

    it "gives UpgradeBroken when named, without --force" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "broken" (Just "Fails on Linux.") Nothing
        planUpProblems sc (upReq ["restate"]) `shouldReturn` [UpgradeBroken "official/restate"]

    it "is upgraded when named with --force" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "broken" (Just "Fails on Linux.") Nothing
        (_, items) <- planUp sc (upForce ["restate"])
        map upgradeName items `shouldBe` ["restate"]

    it "is not mentioned without an update" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc False "broken" (Just "Fails on Linux.") Nothing
        planUp sc (upReq []) `shouldReturn` ([], [])
        planUp sc (upReq ["restate"]) `shouldReturn` ([AlreadyUpToDate "official/restate"], [])

  describe "a retired entry" $ do
    it "is never upgraded without names, even with --force, and is noted with its replacement" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "retired" Nothing (Just "claude-only")
        planUp sc (upReq []) `shouldReturn` ([SkippedRetired "official/restate" (Just "official/claude-only")], [])
        planUp sc (upForce []) `shouldReturn` ([SkippedRetired "official/restate" (Just "official/claude-only")], [])

    it "is noted without names even when up to date, and without replaced_by" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc False "retired" (Just "Gone.") Nothing
        planUp sc (upReq []) `shouldReturn` ([SkippedRetired "official/restate" Nothing], [])

    it "gives UpgradeRetired when named, even with --force" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "retired" Nothing (Just "claude-only")
        planUpProblems sc (upReq ["restate"]) `shouldReturn` [UpgradeRetired "official/restate" (Just "official/claude-only")]
        planUpProblems sc (upForce ["official/restate"]) `shouldReturn` [UpgradeRetired "official/restate" (Just "official/claude-only")]

    it "leaves the folder and the record alone" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "retired" Nothing (Just "claude-only")
        beforeRecs <- readInstalls (scDirs sc)
        (_, items) <- planUp sc (upForce [])
        runUpgrade (scDirs sc) items >>= either (fail . show) (const (pure ()))
        readInstalls (scDirs sc) `shouldReturn` beforeRecs
        readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"

  describe "a deprecated entry" $ do
    it "is upgraded without names, with an UpgradingDeprecated note naming replaced_by" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "deprecated" Nothing (Just "claude-only")
        (notes, items) <- upgradeOk sc (upReq [])
        notes `shouldBe` [UpgradingDeprecated "official/restate" (Just "official/claude-only") Nothing]
        map installedEntry items `shouldBe` ["restate"]
        readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` newRestateSkill

    it "is upgraded when named, with the note carrying the caveats when replaced_by isn't set" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc True "deprecated" (Just "Use something else.") Nothing
        (notes, items) <- planUp sc (upReq ["restate"])
        notes `shouldBe` [UpgradingDeprecated "official/restate" Nothing (Just "Use something else.")]
        map upgradeName items `shouldBe` ["restate"]

    it "gives one note for an entry installed for two tools" $
      withScene $ \sc -> do
        _ <- simple sc
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        setStatus sc True "deprecated" Nothing (Just "claude-only")
        (notes, items) <- planUp sc (upReq [])
        notes `shouldBe` [UpgradingDeprecated "official/restate" (Just "official/claude-only") Nothing]
        map (planTools . upgradePlan) items `shouldBe` [[ClaudeCode, Codex]]

    it "is not mentioned without an update" $
      withScene $ \sc -> do
        installedRestate sc
        setStatus sc False "deprecated" Nothing (Just "claude-only")
        planUp sc (upReq []) `shouldReturn` ([], [])

-- ---------------------------------------------------------------------

-- | The catalog YAML with @restate@ at this version, if any.
withVersion :: Maybe Text -> Text -> Text
withVersion v = case v of
  Nothing -> id
  Just x -> Text.replace "  - name: restate\n" ("  - name: restate\n    version: " <> x <> "\n")

-- | The catalog @official@ with @restate@ at version 0.1.0, installed for
-- Claude Code.
installedVersioned :: Sc -> IO ()
installedVersioned sc = do
  _ <- simple sc
  _ <- bump sc "official" [("catalog.yaml", withVersion (Just "0.1.0") (catalogYaml simpleEntries))]
  env <- withClaudeOnly sc
  void (installOk sc env (req ["official/restate"]))

-- | A new catalog commit with @restate@ at this version, and a new
-- SKILL.md too when the 'Bool' is 'True'.
setVersion :: Sc -> Bool -> Maybe Text -> IO ()
setVersion sc newFiles v =
  void . bump sc "official" $
    ("catalog.yaml", withVersion v (catalogYaml simpleEntries))
      : [("components/restate/SKILL.md", newRestateSkill) | newFiles]

versionRenderSpec :: Spec
versionRenderSpec = describe "renderStatus with versions" $ do
  let versioned old new u cs =
        (st "a" "c" Codex u cs)
          { statusInstall = (statusInstall (st "a" "c" Codex u cs)) {installedVersion = old}
          , statusNewVersion = new
          }
      stateColumn s = case rows (renderStatus [s]) of
        [header, row] -> Text.strip (Text.drop (Text.length (fst (Text.breakOn "STATE" header))) row)
        other -> error ("expected a header and one row: " <> show other)
      versionColumn s = case rows (renderStatus [s]) of
        [header, row] -> Text.takeWhile (/= ' ') (Text.drop (Text.length (fst (Text.breakOn "VERSION" header))) row)
        other -> error ("expected a header and one row: " <> show other)
      stateParts s = [(c, t) | Span (Just c) t <- renderStatusSpans [s], c /= Bold]

  it "shows the installed version, or - without one" $ do
    versionColumn (versioned (Just "1.2.0") Nothing UpToDate []) `shouldBe` "1.2.0"
    versionColumn (versioned Nothing (Just "1.2.0") UpToDate []) `shouldBe` "-"

  it "names the new version with an update" $ do
    stateColumn (versioned (Just "0.1.0") (Just "0.2.0") UpdateAvailable []) `shouldBe` "update available (0.2.0)"
    stateColumn (versioned Nothing (Just "0.2.0") UpdateAvailable [FileChanged "x"]) `shouldBe` "update available (0.2.0), changed"

  it "says just update available when the catalog's entry has no version" $
    stateColumn (versioned (Just "0.1.0") Nothing UpdateAvailable []) `shouldBe` "update available"

  it "names no version in any other state" $
    forM_ [UpToDate, UpdateUnknown, Unavailable EntryRemoved] $ \u ->
      stateColumn (versioned (Just "0.1.0") (Just "0.2.0") u []) `shouldSatisfy` (not . Text.isInfixOf "0.2.0")

  it "puts the new version before changed and each notice" $ do
    let s = (versioned Nothing (Just "0.2.0") UpdateAvailable []) {statusNotice = Just (NowDeprecated (Just "plain"))}
    stateColumn s `shouldBe` "update available (0.2.0), deprecated, use plain"
    stateColumn s {statusChanges = [FileChanged "x"], statusNotice = Just NowBroken}
      `shouldBe` "update available (0.2.0), changed, broken"

  it "colors the update and its version as one yellow span" $
    stateParts (versioned Nothing (Just "0.2.0") UpdateAvailable [])
      `shouldBe` [(Yellow, "update available (0.2.0)")]

  it "leaves the version uncolored, and has the text of renderStatus" $ do
    let s = versioned (Just "0.1.0") (Just "0.2.0") UpdateAvailable []
    [t | Span Nothing t <- renderStatusSpans [s], Text.strip t == "0.1.0"] `shouldNotBe` []
    spansText (renderStatusSpans [s]) `shouldBe` renderStatus [s]

versionStatusSpec :: Spec
versionStatusSpec = describe "installStatus and the entry's version" $ do
  it "records the version at install time and shows it in VERSION" $
    withScene $ \sc -> do
      installedVersioned sc
      record <- readUtf8 (installRecordFile (scDirs sc))
      Text.lines record `shouldContain` ["    version: \"0.1.0\""]
      map installedVersion <$> readInstalls (scDirs sc) `shouldReturn` [Just "0.1.0"]
      ss <- statuses sc
      rows (renderStatus ss)
        `shouldBe` [ "ENTRY             TOOL         VERSION  STATE"
                   , "official/restate  claude-code  0.1.0    up to date"
                   ]

  it "writes no version line and shows - for an entry without a version" $
    withScene $ \sc -> do
      installedRestate sc
      record <- readUtf8 (installRecordFile (scDirs sc))
      record `shouldSatisfy` (not . Text.isInfixOf "version")
      ss <- statuses sc
      rows (renderStatus ss)
        `shouldBe` [ "ENTRY             TOOL         VERSION  STATE"
                   , "official/restate  claude-code  -        up to date"
                   ]

  it "shows - for an install recorded before versions, though the entry has one now" $
    withScene $ \sc -> do
      installedRestate sc
      setVersion sc True (Just "0.2.0")
      ss <- statuses sc
      rows (renderStatus ss)
        `shouldBe` [ "ENTRY             TOOL         VERSION  STATE"
                   , "official/restate  claude-code  -        update available (0.2.0)"
                   ]

  it "names the new version with an update, and keeps the installed one" $
    withScene $ \sc -> do
      installedVersioned sc
      setVersion sc True (Just "0.2.0")
      ss <- statuses sc
      map statusNewVersion ss `shouldBe` [Just "0.2.0"]
      rows (renderStatus ss)
        `shouldBe` [ "ENTRY             TOOL         VERSION  STATE"
                   , "official/restate  claude-code  0.1.0    update available (0.2.0)"
                   ]

  it "says just update available when the new entry has no version" $
    withScene $ \sc -> do
      installedVersioned sc
      setVersion sc True Nothing
      ss <- statuses sc
      map (last . Text.splitOn "  " . Text.stripEnd) (drop 1 (Text.lines (renderStatus ss))) `shouldBe` ["update available"]

  it "doesn't count a new version without new files as an update" $
    withScene $ \sc -> do
      installedVersioned sc
      setVersion sc False (Just "0.2.0")
      updateOf sc "official/restate" ClaudeCode `shouldReturn` UpToDate

  it "puts the new version before the notice" $
    withScene $ \sc -> do
      installedVersioned sc
      void . bump sc "official" $
        [ ("catalog.yaml", withVersion (Just "0.2.0") (withStatus "deprecated" Nothing (Just "claude-only")))
        , ("components/restate/SKILL.md", newRestateSkill)
        ]
      ss <- statuses sc
      rows (renderStatus ss)
        `shouldBe` [ "ENTRY             TOOL         VERSION  STATE"
                   , "official/restate  claude-code  0.1.0    update available (0.2.0), deprecated, use claude-only"
                   ]

  it "records the new version after an upgrade" $
    withScene $ \sc -> do
      installedVersioned sc
      setVersion sc True (Just "0.2.0")
      _ <- upgradeOk sc (upReq [])
      map installedVersion <$> readInstalls (scDirs sc) `shouldReturn` [Just "0.2.0"]
