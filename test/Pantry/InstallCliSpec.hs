-- | Tests for installing, checking, upgrading, and removing CLIs, written
-- from docs/installs.md, docs/cli.md ("pantry install", "pantry
-- uninstall", "pantry status", "pantry upgrade"), docs/catalog-format.md
-- ("CLI files"), and docs/design.md ("How CLIs install"), not from any
-- implementation.
--
-- Scenes are real git repositories in a scratch directory, as in
-- "Pantry.InstallHookSpec". Where the docs are silent, a test carries a
-- @SPEC GAP:@ comment that says what it assumes.
module Pantry.InstallCliSpec (spec) where

import Control.Monad (forM_, void)
import Data.ByteString qualified as BS
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog (ComponentType (..), Tool (..))
import Pantry.Catalogs (updateCatalogs)
import Pantry.Cli (pathNotes)
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Upgrade
import System.Directory
  ( createDirectoryIfMissing
  , doesFileExist
  , doesPathExist
  , executable
  , getPermissions
  , removeFile
  , setOwnerExecutable
  , setPermissions
  )
import System.FilePath ((</>))
import System.Process (readProcess)
import Test.Hspec

-- ---------------------------------------------------------------------
-- Fixtures

cliE :: Text -> E
cliE n = (stored n) {eType = "cli", eTools = ["claude-code"]}

-- | A program that prints its arguments and the first line of the
-- prompt beside it, found from its own path.
program :: Text -> Text
program rev =
  "#!/bin/sh\nhere=\"$(cd \"$(dirname \"$0\")/..\" && pwd)\"\necho \"" <> rev <> " ran with: $*\"\nhead -1 \"$here/prompt.md\"\n"

-- | The files of a stored CLI at @components/NAME@.
cliFiles :: Text -> Text -> [(FilePath, Text)]
cliFiles n rev =
  [ (base </> "bin" </> Text.unpack n, program rev)
  , (base </> "prompt.md", "Prompt of " <> n <> ".\n")
  , (base </> "LICENSE", mit)
  ]
  where
    base = "components" </> Text.unpack n

-- | A catalog repo with these entries and files, where each @bin/@ file
-- is executable, added as a url catalog. Returns the repo.
addCliCatalog :: Sc -> Text -> [E] -> [(FilePath, Text)] -> IO FilePath
addCliCatalog sc name es files = do
  let dir = scRoot sc </> "repos" </> (Text.unpack name <> "-catalog")
  createDirectoryIfMissing True dir
  forM_ [["init", "-q", "-b", "main"], ["config", "user.email", "test@example.com"], ["config", "user.name", "Test"], ["config", "commit.gpgsign", "false"]] (void . git dir)
  writeCli dir (("catalog.yaml", catalogYaml es) : files)
  void (git dir ["commit", "-q", "-m", "catalog"])
  addUrl sc name dir
  pure dir

-- | Writes files into a repo and stages them, making each @bin/@ file
-- executable.
writeCli :: FilePath -> [(FilePath, Text)] -> IO ()
writeCli dir files = do
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (dir </> reverse (dropWhile (/= '/') (reverse file)))
    writeUtf8 (dir </> file) contents
    if "/bin/" `Text.isInfixOf` Text.pack file then setRunnable (dir </> file) True else pure ()
  void (git dir ["add", "-A"])

setRunnable :: FilePath -> Bool -> IO ()
setRunnable file on = getPermissions file >>= setPermissions file . setOwnerExecutable on

-- | Commits a change to the catalog repo and fetches it.
changeCatalog :: Sc -> FilePath -> [(FilePath, Text)] -> IO ()
changeCatalog sc dir files = do
  writeCli dir files
  void (git dir ["commit", "-q", "-m", "change"])
  void (updateAll sc)

updateAll :: Sc -> IO ()
updateAll sc = void (updateCatalogs (scDirs sc) ["official"])

-- | The catalog @official@ with the CLI @standup@, which works with
-- Claude Code.
standupCatalog :: Sc -> IO FilePath
standupCatalog sc = addCliCatalog sc "official" [cliE "standup"] (cliFiles "standup" "v1")

cliFolder, cliCommand :: Sc -> Text -> FilePath
cliFolder sc n = home sc </> ".local" </> "share" </> "pantry" </> "cli" </> Text.unpack n
cliCommand sc n = home sc </> ".local" </> "bin" </> Text.unpack n

launcherFor :: FilePath -> Text
launcherFor folder = "#!/bin/sh\nexec '" <> Text.pack folder <> "' \"$@\"\n"

run :: FilePath -> [String] -> IO String
run cmd args = readProcess cmd args ""

statusOk :: Sc -> IO [InstallStatus]
statusOk sc =
  installStatus (scDirs sc) >>= \case
    Right s -> pure s
    Left err -> fail (show err)

statusOf :: Sc -> Text -> IO InstallStatus
statusOf sc n =
  statusOk sc >>= \ss -> case [s | s <- ss, installedEntry (statusInstall s) == n] of
    s : _ -> pure s
    [] -> fail ("no status for " <> Text.unpack n)

upgradeOk :: Sc -> UpgradeRequest -> IO [Installed]
upgradeOk sc r =
  planUpgrade (scDirs sc) r >>= \case
    Left ps -> fail ("planUpgrade failed: " <> show ps)
    Right (_, items) ->
      runUpgrade (scDirs sc) items >>= \case
        Right (xs, _) -> pure xs
        Left ps -> fail ("runUpgrade failed: " <> show ps)

spec :: Spec
spec = do
  installSpec
  placesSpec
  recordSpec
  refusalSpec
  requiresSpec
  statusSpec
  upgradeSpec
  uninstallSpec
  pathSpec

-- ---------------------------------------------------------------------

installSpec :: Spec
installSpec = describe "installing a stored CLI" $ do
  it "copies the folder to ~/.local/share/pantry/cli/ENTRY" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      filesIn (cliFolder sc "standup") `shouldReturn` ["LICENSE", "bin/standup", "prompt.md"]
      readUtf8 (cliFolder sc "standup" </> "bin" </> "standup") `shouldReturn` program "v1"

  it "writes a launcher in ~/.local/bin that runs bin/ENTRY from the folder" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      readUtf8 (cliCommand sc "standup") `shouldReturn` launcherFor (cliFolder sc "standup" </> "bin" </> "standup")

  it "makes bin/ENTRY and the command executable" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      executable <$> getPermissions (cliFolder sc "standup" </> "bin" </> "standup") `shouldReturn` True
      executable <$> getPermissions (cliCommand sc "standup") `shouldReturn` True

  it "runs the program with the same arguments, and the program finds the files beside it" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      run (cliCommand sc "standup") ["a", "b c"] `shouldReturn` "v1 ran with: a b c\nPrompt of standup.\n"

  it "installs when Pantry finds neither tool" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      doesPathExist (home sc </> ".claude") `shouldReturn` False
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      doesFileExist (cliCommand sc "standup") `shouldReturn` True

  it "plans one folder and the command, and no tool" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      (_, items) <- planOk sc (bareEnv sc) (req ["official/standup"])
      map planFolders items `shouldBe` [[cliFolder sc "standup"]]
      map planTools items `shouldBe` [[]]
      map planCommand items `shouldBe` [Just (cliCommand sc "standup")]

  it "shows the folder and the command on the plan's into line" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      (_, items) <- planOk sc (bareEnv sc) (req ["official/standup"])
      Text.lines (renderPlan items)
        `shouldSatisfy` elem ("  into: " <> Text.pack (cliFolder sc "standup") <> " (command: " <> Text.pack (cliCommand sc "standup") <> ")")

  it "installs a CLI and a skill in one command" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [cliE "standup", stored "restate"] (cliFiles "standup" "v1" <> [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")]))
      env <- withClaudeOnly sc
      installed <- installOk sc env (req ["official/standup", "official/restate"])
      sort (map installedEntry installed) `shouldBe` ["restate", "standup"]

  it "copies a license from above a referenced CLI's folder as LICENSE" $
    withScene $ \sc -> do
      (up, c1) <- mkRepo sc "cli-upstream" [("LICENSE", "Root license\n"), ("tools/standup/prompt.md", "Prompt of standup.\n")]
      writeCli up [("tools/standup/bin/standup", program "up")]
      void (git up ["commit", "-q", "-m", "bin"])
      c2 <- Text.strip . Text.pack <$> git up ["rev-parse", "HEAD"]
      c1 `shouldNotBe` c2
      void (addCliCatalog sc "official" [(cliE "standup") {ePath = Nothing, eSource = Just (upstreamUrl up, "tools/standup", Just c2)}] [])
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      filesIn (cliFolder sc "standup") `shouldReturn` ["LICENSE", "bin/standup", "prompt.md"]
      readUtf8 (cliFolder sc "standup" </> "LICENSE") `shouldReturn` "Root license\n"
      run (cliCommand sc "standup") [] `shouldReturn` "up ran with: \nPrompt of standup.\n"

placesSpec :: Spec
placesSpec = describe "where a CLI goes" $ do
  it "uses $XDG_DATA_HOME for the folder and $PANTRY_BIN_DIR for the command" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      let env = (bareEnv sc) {envXdgDataHome = Just (scRoot sc </> "data"), envPantryBinDir = Just (scRoot sc </> "bin")}
      void (installOk sc env (req ["official/standup"]))
      doesFileExist (scRoot sc </> "data" </> "pantry" </> "cli" </> "standup" </> "bin" </> "standup") `shouldReturn` True
      readUtf8 (scRoot sc </> "bin" </> "standup")
        `shouldReturn` launcherFor (scRoot sc </> "data" </> "pantry" </> "cli" </> "standup" </> "bin" </> "standup")

  it "cliPlace defaults to ~/.local/share/pantry/cli and ~/.local/bin" $
    withScene $ \sc ->
      cliPlace (bareEnv sc) `shouldBe` CliPlace (home sc </> ".local" </> "share" </> "pantry" </> "cli") (home sc </> ".local" </> "bin")

  it "quotes a folder with a single quote in the launcher so it still runs" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      let env = (bareEnv sc) {envXdgDataHome = Just (scRoot sc </> "it's data")}
      void (installOk sc env (req ["official/standup"]))
      run (cliCommand sc "standup") ["x"] `shouldReturn` "v1 ran with: x\nPrompt of standup.\n"

recordSpec :: Spec
recordSpec = describe "the install record of a CLI" $ do
  it "records the CLI with no tool, its type, and its command with the launcher's hash" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      [i] <- readInstalls (scDirs sc)
      installedTool i `shouldBe` Nothing
      installedType i `shouldBe` Cli
      launcherBytes <- BS.readFile (cliCommand sc "standup")
      installedCommand i `shouldBe` Just (cliCommand sc "standup", hexHash launcherBytes)
      Map.keys (installedFiles i) `shouldBe` ["LICENSE", "bin/standup", "prompt.md"]

  it "keeps CLIs in installed-cli.yaml and out of installed.yaml" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [cliE "standup", stored "restate"] (cliFiles "standup" "v1" <> [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")]))
      env <- withClaudeOnly sc
      void (installOk sc env (req ["official/standup", "official/restate"]))
      tools <- readUtf8 (installRecordFile (scDirs sc))
      tools `shouldSatisfy` Text.isInfixOf "\"restate\""
      tools `shouldNotSatisfy` Text.isInfixOf "standup"
      clis <- readUtf8 (cliRecordFile (scDirs sc))
      clis `shouldSatisfy` Text.isInfixOf "\"standup\""
      clis `shouldSatisfy` Text.isInfixOf ("command: \"" <> Text.pack (cliCommand sc "standup") <> "\"")
      clis `shouldNotSatisfy` Text.isInfixOf "type:"
      clis `shouldNotSatisfy` Text.isInfixOf "tool:"

  -- Pantry 0.6.0 reads installed.yaml with these fields only, and treats
  -- a file it can't read as empty.
  it "writes installed.yaml with only the fields Pantry 0.6.0 reads" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [cliE "standup", stored "restate"] (cliFiles "standup" "v1" <> [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")]))
      env <- withClaudeOnly sc
      void (installOk sc env (req ["official/standup", "official/restate"]))
      tools <- readUtf8 (installRecordFile (scDirs sc))
      let keys = sort [k | l <- Text.lines tools, let (k, _) = Text.breakOn ":" (Text.strip (Text.dropWhile (== '-') (Text.strip l))), k `elem` ["entry", "type", "catalog", "catalog_commit", "source_commit", "tool", "folder", "files", "hooks", "command", "command_sha256", "format", "installs"]]
      keys `shouldBe` sort ["format", "installs", "entry", "type", "catalog", "catalog_commit", "tool", "folder", "files"]

  it "doesn't create installed-cli.yaml when no CLI was installed" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [stored "restate"] [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")])
      env <- withClaudeOnly sc
      void (installOk sc env (req ["official/restate"]))
      doesFileExist (cliRecordFile (scDirs sc)) `shouldReturn` False

  it "reads back both files after a write" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [cliE "standup", stored "restate"] (cliFiles "standup" "v1" <> [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")]))
      env <- withClaudeOnly sc
      installed <- installOk sc env (req ["official/standup", "official/restate"])
      sort (map installedEntry installed) `shouldBe` ["restate", "standup"]
      recorded <- readInstalls (scDirs sc)
      sort (map installedEntry recorded) `shouldBe` ["restate", "standup"]
      sort [(installedEntry i, show (installedTool i)) | i <- recorded] `shouldBe` [("restate", show (Just ClaudeCode)), ("standup", show (Nothing :: Maybe Tool))]

refusalSpec :: Spec
refusalSpec = describe "checks before installing a CLI" $ do
  it "refuses --tool for a CLI" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      planProblems sc (bareEnv sc) (onTool ClaudeCode ["official/standup"]) `shouldReturn` [CliWithTool "official/standup"]

  it "refuses a referenced CLI with no bin/ENTRY" $
    withScene $ \sc -> do
      (up, c1) <- mkRepo sc "cli-upstream" [("LICENSE", "MIT\n"), ("tools/standup/standup", program "up")]
      void (addCliCatalog sc "official" [(cliE "standup") {ePath = Nothing, eSource = Just (upstreamUrl up, "tools/standup", Just c1)}] [])
      planProblems sc (bareEnv sc) (req ["official/standup"]) `shouldReturn` [NoCliProgram "official/standup"]

  it "refuses a referenced CLI whose bin/ENTRY isn't executable" $
    withScene $ \sc -> do
      (up, c1) <- mkRepo sc "cli-upstream" [("LICENSE", "MIT\n"), ("tools/standup/bin/standup", program "up")]
      void (addCliCatalog sc "official" [(cliE "standup") {ePath = Nothing, eSource = Just (upstreamUrl up, "tools/standup", Just c1)}] [])
      planProblems sc (bareEnv sc) (req ["official/standup"]) `shouldReturn` [CliNotExecutable "official/standup"]

  it "still refuses scripts and libraries" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [(stored "scripty") {eType = "script"}] [("components/scripty/LICENSE", mit), ("components/scripty/run.sh", "x\n")])
      planProblems sc (bareEnv sc) (req ["official/scripty"]) `shouldReturn` [NotInstallable "official/scripty" Script]

  it "refuses a command Pantry didn't write, and replaces it with --force" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      createDirectoryIfMissing True (home sc </> ".local" </> "bin")
      writeUtf8 (cliCommand sc "standup") "#!/bin/sh\necho mine\n"
      planProblems sc (bareEnv sc) (req ["official/standup"]) `shouldReturn` [FolderNotOurs (cliCommand sc "standup")]
      readUtf8 (cliCommand sc "standup") `shouldReturn` "#!/bin/sh\necho mine\n"
      void (installOk sc (bareEnv sc) (forced ["official/standup"]))
      readUtf8 (cliCommand sc "standup") `shouldReturn` launcherFor (cliFolder sc "standup" </> "bin" </> "standup")

  it "refuses a folder Pantry didn't write" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      createDirectoryIfMissing True (cliFolder sc "standup")
      planProblems sc (bareEnv sc) (req ["official/standup"]) `shouldReturn` [FolderNotOurs (cliFolder sc "standup")]

  it "refuses to reinstall over a command you edited, and reports only the command" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      writeUtf8 (cliCommand sc "standup") "#!/bin/sh\necho edited\n"
      planProblems sc (bareEnv sc) (req ["official/standup"]) `shouldReturn` [FolderChanged (cliCommand sc "standup")]

  it "reinstalls over an unchanged install" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      length <$> readInstalls (scDirs sc) `shouldReturn` 1

  it "refuses the same name from another catalog, for the folder and the command" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      void (addCliCatalog sc "other" [cliE "standup"] (cliFiles "standup" "other"))
      planProblems sc (bareEnv sc) (req ["other/standup"])
        `shouldReturn` [OtherCatalogFolder (cliFolder sc "standup") "official/standup", OtherCatalogFolder (cliCommand sc "standup") "official/standup"]

requiresSpec :: Spec
requiresSpec = describe "requires and CLIs" $ do
  let helper = [("components/helper/LICENSE", mit), ("components/helper/SKILL.md", skillMd "helper")]
  it "refuses a CLI whose required skill isn't installed, naming no tool" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [(cliE "standup") {eRequires = ["helper"]}, stored "helper"] (cliFiles "standup" "v1" <> helper))
      env <- withClaudeOnly sc
      planProblems sc env (req ["official/standup"]) `shouldReturn` [MissingRequires "official/standup" Nothing ["helper"]]

  it "accepts the required skill named in the same command" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [(cliE "standup") {eRequires = ["helper"]}, stored "helper"] (cliFiles "standup" "v1" <> helper))
      env <- withClaudeOnly sc
      void (installOk sc env (req ["official/standup", "official/helper"]))

  it "accepts a required skill installed for a tool in the CLI's works_with" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [(cliE "standup") {eRequires = ["helper"]}, stored "helper"] (cliFiles "standup" "v1" <> helper))
      env <- withTools sc
      void (installOk sc env (onTool ClaudeCode ["official/helper"]))
      void (installOk sc env (req ["official/standup"]))

  it "doesn't count a required skill installed only for a tool the CLI doesn't work with" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [(cliE "standup") {eRequires = ["helper"]}, stored "helper"] (cliFiles "standup" "v1" <> helper))
      env <- withTools sc
      void (installOk sc env (onTool Codex ["official/helper"]))
      planProblems sc env (req ["official/standup"]) `shouldReturn` [MissingRequires "official/standup" Nothing ["helper"]]

  it "counts a required CLI once it's installed, for any tool" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [cliE "standup", (stored "helper") {eRequires = ["standup"]}] (cliFiles "standup" "v1" <> helper))
      env <- withTools sc
      planProblems sc env (req ["official/helper"])
        `shouldReturn` [MissingRequires "official/helper" (Just ClaudeCode) ["standup"], MissingRequires "official/helper" (Just Codex) ["standup"]]
      void (installOk sc env (req ["official/standup"]))
      void (installOk sc env (req ["official/helper"]))

statusSpec :: Spec
statusSpec = describe "pantry status for a CLI" $ do
  it "is up to date after install, with - in the TOOL column" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      st <- statusOf sc "standup"
      statusUpdate st `shouldBe` UpToDate
      statusChanges st `shouldBe` []
      ss <- statusOk sc
      map Text.words (Text.lines (renderStatus ss)) `shouldBe` [["ENTRY", "TOOL", "VERSION", "STATE"], ["official/standup", "-", "-", "up", "to", "date"]]

  it "is changed when the command was edited" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      writeUtf8 (cliCommand sc "standup") "#!/bin/sh\necho edited\n"
      statusChanges <$> statusOf sc "standup" `shouldReturn` [CommandChanged (cliCommand sc "standup")]

  it "is changed when the command is gone" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      removeFile (cliCommand sc "standup")
      statusChanges <$> statusOf sc "standup" `shouldReturn` [CommandDeleted (cliCommand sc "standup")]

  it "is changed when bin/ENTRY lost its executable bit" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      -- Clear every execute bit: root counts a file as executable when any is set.
      void (readProcess "chmod" ["a-x", cliFolder sc "standup" </> "bin" </> "standup"] "")
      statusChanges <$> statusOf sc "standup" `shouldReturn` [FileChanged "bin/standup"]

  it "has an update when the catalog changes the CLI's files" $
    withScene $ \sc -> do
      dir <- standupCatalog sc
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      changeCatalog sc dir [("components/standup/prompt.md", "Prompt v2.\n")]
      statusUpdate <$> statusOf sc "standup" `shouldReturn` UpdateAvailable

  it "says when the entry is no longer a CLI" $
    withScene $ \sc -> do
      dir <- standupCatalog sc
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      changeCatalog sc dir [("catalog.yaml", catalogYaml [(stored "standup") {eTools = ["claude-code"]}]), ("components/standup/SKILL.md", skillMd "standup")]
      statusUpdate <$> statusOf sc "standup" `shouldReturn` Unavailable (NoLongerA Cli)

upgradeSpec :: Spec
upgradeSpec = describe "pantry upgrade for a CLI" $ do
  it "installs the new version in the same places, and the command runs it" $
    withScene $ \sc -> do
      dir <- standupCatalog sc
      let env = (bareEnv sc) {envPantryBinDir = Just (scRoot sc </> "bin")}
      void (installOk sc env (req ["official/standup"]))
      changeCatalog sc dir (cliFiles "standup" "v2")
      upgraded <- upgradeOk sc (UpgradeRequest [] False)
      map installedEntry upgraded `shouldBe` ["standup"]
      run (scRoot sc </> "bin" </> "standup") [] `shouldReturn` "v2 ran with: \nPrompt of standup.\n"
      statusUpdate <$> statusOf sc "standup" `shouldReturn` UpToDate
      doesPathExist (cliCommand sc "standup") `shouldReturn` False

  it "skips a CLI whose command you edited, naming no tool" $
    withScene $ \sc -> do
      dir <- standupCatalog sc
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      writeUtf8 (cliCommand sc "standup") "#!/bin/sh\necho edited\n"
      changeCatalog sc dir (cliFiles "standup" "v2")
      planUpgrade (scDirs sc) (UpgradeRequest [] False) >>= \case
        Right (notes, items) -> do
          notes `shouldBe` [SkippedChanged "official/standup" Nothing (cliFolder sc "standup")]
          items `shouldBe` []
        Left ps -> expectationFailure (show ps)

  it "replaces an edited command with --force" $
    withScene $ \sc -> do
      dir <- standupCatalog sc
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      writeUtf8 (cliCommand sc "standup") "#!/bin/sh\necho edited\n"
      changeCatalog sc dir (cliFiles "standup" "v2")
      void (upgradeOk sc (UpgradeRequest ["official/standup"] True))
      readUtf8 (cliCommand sc "standup") `shouldReturn` launcherFor (cliFolder sc "standup" </> "bin" </> "standup")

uninstallSpec :: Spec
uninstallSpec = describe "pantry uninstall for a CLI" $ do
  it "deletes the folder and the command, and the record" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      uninstallOk sc (ureq ["official/standup"]) `shouldReturn` [Uninstalled "official/standup" [] (Just (cliCommand sc "standup"))]
      doesPathExist (cliFolder sc "standup") `shouldReturn` False
      doesPathExist (cliCommand sc "standup") `shouldReturn` False
      readInstalls (scDirs sc) `shouldReturn` []

  it "refuses when the command was edited, listing it, and deletes it with --force" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      writeUtf8 (cliCommand sc "standup") "#!/bin/sh\necho edited\n"
      uninstallProblems sc (ureq ["official/standup"])
        `shouldReturn` [FolderDiffers (cliFolder sc "standup") [CommandChanged (cliCommand sc "standup")]]
      doesPathExist (cliCommand sc "standup") `shouldReturn` True
      void (uninstallOk sc (UninstallRequest ["official/standup"] Nothing True))
      doesPathExist (cliCommand sc "standup") `shouldReturn` False

  it "removes a CLI whose command is already gone" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      removeFile (cliCommand sc "standup")
      void (uninstallOk sc (ureq ["official/standup"]))
      readInstalls (scDirs sc) `shouldReturn` []

  it "doesn't match a CLI with --tool" $
    withScene $ \sc -> do
      void (standupCatalog sc)
      void (installOk sc (bareEnv sc) (req ["official/standup"]))
      uninstallProblems sc (UninstallRequest ["official/standup"] (Just ClaudeCode) False)
        `shouldReturn` [NotInstalled "official/standup" (Just ClaudeCode)]

  it "leaves installed-cli.yaml empty, and installed.yaml alone" $
    withScene $ \sc -> do
      void (addCliCatalog sc "official" [cliE "standup", stored "restate"] (cliFiles "standup" "v1" <> [("components/restate/LICENSE", mit), ("components/restate/SKILL.md", skillMd "restate")]))
      env <- withClaudeOnly sc
      void (installOk sc env (req ["official/standup", "official/restate"]))
      recordBefore <- readUtf8 (installRecordFile (scDirs sc))
      void (uninstallOk sc (ureq ["official/standup"]))
      readUtf8 (installRecordFile (scDirs sc)) `shouldReturn` recordBefore
      readUtf8 (cliRecordFile (scDirs sc)) `shouldReturn` "format: 1\ninstalls: []\n"

pathSpec :: Spec
pathSpec = describe "the note when the command's folder isn't on PATH" $ do
  it "says nothing when the folder is on PATH, with or without a trailing slash" $ do
    pathNotes ["/usr/bin", "/home/you/.local/bin/"] ["/home/you/.local/bin/standup"] `shouldBe` []
    pathNotes ["/home/you/.local/bin"] ["/home/you/.local/bin/standup"] `shouldBe` []

  it "names the folder and the commands in it" $
    pathNotes ["/usr/bin"] ["/home/you/.local/bin/standup", "/home/you/.local/bin/other"]
      `shouldBe` ["note: /home/you/.local/bin isn't on your PATH; add it to run standup, other by name"]

  it "says nothing when no CLI was installed" $
    pathNotes [] [] `shouldBe` []
