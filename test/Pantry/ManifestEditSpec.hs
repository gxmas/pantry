-- | Tests for how @pantry install@ and @pantry uninstall@ edit the
-- manifest, written from the manifest proposal (now docs/design.md, "The
-- manifest"), the unit's verification plan, and the item's spec in
-- backlog/manifest/items/pr08.md.
--
-- Each test runs the real command line in a scratch home folder, and reads
-- the files it leaves.
--
-- Where the spec is silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.ManifestEditSpec (spec) where

import Control.Exception (bracket, finally, try)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.List ((\\))
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Options.Applicative (ParserResult (..))
import Pantry.Catalog (Tool (..))
import Pantry.Catalogs
import Pantry.Cli (Command (..), parseArgs)
import Pantry.Cli qualified as Cli
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Manifest
import Pantry.ManifestState
import Pantry.Sync
import System.Directory
import System.Environment (lookupEnv, setEnv, unsetEnv, withArgs)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (IOMode (..), hClose, hFlush, openFile, stderr, stdout)
import Test.Hspec hiding (after, before)

spec :: Spec
spec = do
  parseSpec
  installSpec
  installToolSpec
  catalogSpec
  clashSpec
  samePlaceSpec
  uninstallSpec
  untouchedSpec
  problemSpec

-- ---------------------------------------------------------------------
-- Helpers

data Ran = Ran {ranExit :: ExitCode, ranOut :: Text, ranErr :: Text}
  deriving stock (Show)

-- | Runs pantry in this process with the scene's folders.
pantry :: Sc -> [String] -> IO Ran
pantry sc args = withVars vars $ do
  let outFile = scRoot sc </> "stdout.txt"
      errFile = scRoot sc </> "stderr.txt"
  result <- redirected stdout outFile . redirected stderr errFile $ try (withArgs args Cli.main)
  Ran (either id (const ExitSuccess) result) <$> readUtf8 outFile <*> readUtf8 errFile
  where
    vars =
      [ ("HOME", Just (home sc))
      , ("XDG_CONFIG_HOME", Just (scRoot sc </> "config"))
      , ("XDG_STATE_HOME", Just (scRoot sc </> "state"))
      , ("XDG_CACHE_HOME", Just (scRoot sc </> "cache"))
      , ("XDG_DATA_HOME", Just (scRoot sc </> "data"))
      , ("PANTRY_NO_UPDATE_NOTIFIER", Just "1")
      , ("CLAUDE_CONFIG_DIR", Nothing)
      , ("CODEX_HOME", Nothing)
      , ("PANTRY_BIN_DIR", Nothing)
      ]
    redirected h file action = do
      hFlush h
      saved <- hDuplicate h
      target <- openFile file WriteMode
      hDuplicateTo target h
      hClose target
      action `finally` (hFlush h >> hDuplicateTo saved h >> hClose saved)

withVars :: [(String, Maybe String)] -> IO a -> IO a
withVars vars action = bracket (mapM (lookupEnv . fst) vars <* set vars) restore (const action)
  where
    restore old = set (zip (map fst vars) old)
    set = mapM_ (\(name, value) -> maybe (unsetEnv name) (setEnv name) value)

pantryOk :: Sc -> [String] -> IO Ran
pantryOk sc args = do
  r <- pantry sc args
  (ranExit r, r) `shouldSatisfy` ((== ExitSuccess) . fst)
  pure r

install :: Sc -> [String] -> IO Ran
install sc args = pantryOk sc (["install", "--yes"] <> args)

remove :: Sc -> [String] -> IO Ran
remove sc args = pantryOk sc ("uninstall" : args)

manifestPath :: Sc -> FilePath
manifestPath sc = scRoot sc </> "config" </> "pantry" </> "manifest.yaml"

writeManifest :: Sc -> [Text] -> IO ()
writeManifest sc = writeUtf8 (manifestPath sc) . Text.unlines

manifestLines :: Sc -> IO [Text]
manifestLines sc = Text.lines <$> readUtf8 (manifestPath sc)

-- | Each record, as its folder and @CATALOG/ENTRY@.
records :: Sc -> IO [(FilePath, Text)]
records sc = map (\m -> (managedFolder m, managedCatalog m <> "/" <> managedEntry m)) <$> readManaged (scDirs sc)

-- | Whether @pantry sync@ would have nothing to do and nothing to report.
shouldBeInSync :: Sc -> Expectation
shouldBeInSync sc =
  readManifest (manifestPath sc) >>= \case
    Right (Just m) -> do
      p <- planSync (scDirs sc) (bareEnv sc) (SyncRequest False) m
      p `shouldSatisfy` syncPlanIsEmpty
      syncSkipped p `shouldBe` []
    other -> expectationFailure ("the manifest doesn't read: " <> show other)

-- | Both tools, and the catalog @official@ with three skills.
scene :: (Sc -> FilePath -> IO ()) -> IO ()
scene action = withScene $ \sc -> do
  void (withTools sc)
  (dir, _) <- addCat sc "official" [stored "restate", stored "sharpen", (stored "claude-only") {eTools = ["claude-code"]}] []
  action sc dir

-- | A manifest with comments, listing nothing from @official@.
commented :: FilePath -> [Text]
commented dir =
  [ "# What I use."
  , "format: 1"
  , ""
  , "components:   # keep sorted"
  , "  # Writing."
  , "  - 'team/standup'   # daily"
  , ""
  , "catalogs:"
  , "  team: https://git.example.com/team/catalog   # work"
  , "  # Mine."
  , "  official: " <> urlOf dir
  , "# The end."
  ]

-- | The manifest text for @official@ and these component lines.
listing :: FilePath -> [Text] -> [Text]
listing dir comps = ["format: 1", "catalogs:", "  official: " <> urlOf dir, "components:"] <> comps

-- ---------------------------------------------------------------------

parseSpec :: Spec
parseSpec = describe "--no-manifest" $ do
  it "is off unless given, for install and uninstall" $ do
    parsed ["install", "a"] `shouldBe` Just (Install ["a"] Nothing False False False)
    parsed ["install", "a", "--no-manifest"] `shouldBe` Just (Install ["a"] Nothing False False True)
    parsed ["uninstall", "a"] `shouldBe` Just (Uninstall ["a"] Nothing False False)
    parsed ["uninstall", "--no-manifest", "a"] `shouldBe` Just (Uninstall ["a"] Nothing False True)

  it "isn't an option of upgrade" $
    parsed ["upgrade", "--no-manifest"] `shouldBe` Nothing
  where
    parsed args = case parseArgs args of
      Success c -> Just c
      _ -> Nothing

installSpec :: Spec
installSpec = describe "install" $ do
  it "adds one component line and the records, and keeps every other line" $
    scene $ \sc dir -> do
      writeManifest sc (commented dir)
      r <- install sc ["restate"]
      after <- manifestLines sc
      after \\ commented dir `shouldBe` ["  - official/restate"]
      filter (/= "  - official/restate") after `shouldBe` commented dir
      records sc `shouldReturn` [(codexSkills sc </> "restate", "official/restate"), (claudeSkills sc </> "restate", "official/restate")]
      Text.lines (ranOut r) `shouldContain` ["updated the manifest, " <> Text.pack (manifestPath sc)]
      ranErr r `shouldBe` ""

  it "adds every entry of one command, with the catalog once" $
    scene $ \sc dir -> do
      writeManifest sc ["format: 1", "catalogs: {}", "components: []"]
      void $ install sc ["restate", "official/sharpen"]
      manifestLines sc `shouldReturn` listing dir ["  - official/restate", "  - official/sharpen"]
      shouldBeInSync sc

  it "changes nothing in the manifest when it already lists the entry, and records the install" $
    scene $ \sc dir -> do
      writeManifest sc (listing dir ["  - official/claude-only"])
      r <- install sc ["claude-only"]
      manifestLines sc `shouldReturn` listing dir ["  - official/claude-only"]
      records sc `shouldReturn` [(claudeSkills sc </> "claude-only", "official/claude-only")]
      ranOut r `shouldNotSatisfy` Text.isInfixOf "updated the manifest"

  it "leaves installed.yaml as an install without a manifest writes it" $
    scene $ \sc dir -> do
      let file = scRoot sc </> "state" </> "pantry" </> "installed.yaml"
      void $ install sc ["restate"]
      plain <- ByteString.readFile file
      void $ remove sc ["restate"]
      writeManifest sc (listing dir ["  - official/sharpen"])
      void $ install sc ["restate"]
      ByteString.readFile file `shouldReturn` plain

  it "lists a CLI without tools, and removes it" $
    scene $ \sc dir -> do
      void $
        commitFiles dir $
          [ ("catalog.yaml", catalogYaml [(stored "standup") {eType = "cli"}])
          , ("components/standup/LICENSE", mit)
          , ("components/standup/bin/standup", "#!/bin/sh\n")
          ]
      void (git dir ["update-index", "--chmod=+x", "components/standup/bin/standup"])
      void (git dir ["commit", "-q", "-m", "executable"])
      void (updateCatalogs (scDirs sc) ["official"])
      writeManifest sc ["format: 1", "catalogs: {}", "components: []"]
      void $ install sc ["standup"]
      manifestLines sc `shouldReturn` listing dir ["  - official/standup"]
      map snd <$> records sc `shouldReturn` ["official/standup"]
      void $ remove sc ["standup"]
      manifestLines sc `shouldReturn` ["format: 1", "catalogs:", "  official: " <> urlOf dir, "components: []"]
      records sc `shouldReturn` []

installToolSpec :: Spec
installToolSpec = describe "install --tool" $ do
  it "lists the tool on a new line" $
    scene $ \sc dir -> do
      writeManifest sc ["format: 1", "catalogs: {}", "components: []"]
      void $ install sc ["restate", "--tool", "claude-code"]
      manifestLines sc `shouldReturn` listing dir ["  - name: official/restate", "    tools: [claude-code]"]
      shouldBeInSync sc

  it "adds the tool to a list, once" $
    scene $ \sc dir -> do
      writeManifest sc ["format: 1", "catalogs: {}", "components: []"]
      void $ install sc ["restate", "--tool", "codex"]
      void $ install sc ["restate", "--tool", "claude-code"]
      let both = listing dir ["  - name: official/restate", "    tools: [codex, claude-code]"]
      manifestLines sc `shouldReturn` both
      shouldBeInSync sc
      void $ install sc ["restate", "--tool", "claude-code"]
      manifestLines sc `shouldReturn` both

  it "leaves a line without a list" $
    scene $ \sc dir -> do
      writeManifest sc (listing dir ["  - official/restate  # short"])
      void $ install sc ["restate", "--tool", "codex"]
      manifestLines sc `shouldReturn` listing dir ["  - official/restate  # short"]

  it "drops the list when installing without --tool" $
    scene $ \sc dir -> do
      writeManifest sc (listing dir ["  - name: official/restate", "    tools: [codex]", "  # Last."])
      void $ install sc ["restate"]
      manifestLines sc `shouldReturn` listing dir ["  - name: official/restate", "  # Last."]
      shouldBeInSync sc

catalogSpec :: Spec
catalogSpec = describe "the entry's catalog" $ do
  it "is used under the manifest's own short name" $
    scene $ \sc dir -> do
      writeManifest sc ["format: 1", "catalogs:", "  gx: " <> urlOf dir <> "/", "components: []"]
      void $ install sc ["restate"]
      manifestLines sc `shouldReturn` ["format: 1", "catalogs:", "  gx: " <> urlOf dir <> "/", "components:", "  - gx/restate"]
      map snd <$> records sc `shouldReturn` ["official/restate", "official/restate"]
      shouldBeInSync sc
      void $ remove sc ["restate"]
      manifestLines sc `shouldReturn` ["format: 1", "catalogs:", "  gx: " <> urlOf dir <> "/", "components: []"]

  it "gets a free short name when another catalog has its name" $
    scene $ \sc dir -> do
      writeManifest sc ["format: 1", "catalogs:", "  official: https://git.example.com/other", "components: []"]
      void $ install sc ["restate"]
      manifestLines sc
        `shouldReturn` ["format: 1", "catalogs:", "  official: https://git.example.com/other", "  official-2: " <> urlOf dir, "components:", "  - official-2/restate"]
      shouldBeInSync sc

  it "gets a path block and a note when it's a folder" $
    scene $ \sc dir -> do
      addPath sc "here" dir
      writeManifest sc ["format: 1", "catalogs: {}", "components: []"]
      r <- install sc ["here/restate"]
      manifestLines sc `shouldReturn` ["format: 1", "catalogs:", "  here:", "    path: " <> Text.pack dir, "components:", "  - here/restate"]
      ranErr r `shouldSatisfy` Text.isInfixOf "so this manifest won't work on another machine"
      shouldBeInSync sc
      -- SPEC GAP: the note comes with the block, so the next install from
      -- the catalog doesn't repeat it.
      again <- install sc ["here/sharpen"]
      ranErr again `shouldBe` ""

  -- SPEC GAP: the spec matches catalogs by location alone. When the user
  -- follows one repository at two refs, this assumes the ref decides,
  -- because the line would otherwise name the other catalog's entry.
  it "is declared again when the manifest has the repository at another followed ref" $
    scene $ \sc dir -> do
      void (git dir ["branch", "dev"])
      addCatalog (scDirs sc) (AddRequest (urlOf dir) (Just "dev") (Just "dev")) >>= either (fail . show) (const (pure ()))
      writeManifest sc (listing dir ["  - official/sharpen"])
      void $ install sc ["dev/restate"]
      manifestLines sc
        `shouldReturn` [ "format: 1", "catalogs:", "  official: " <> urlOf dir, "  dev:", "    url: " <> urlOf dir, "    ref: dev"
                       , "components:", "  - official/sharpen", "  - dev/restate"
                       ]
      void $ remove sc ["dev/restate"]
      drop 6 <$> manifestLines sc `shouldReturn` ["components:", "  - official/sharpen"]

-- SPEC GAP: a manifest can't list one entry name from two catalogs, and the
-- spec doesn't say what installing the second with --force does.
clashSpec :: Spec
clashSpec = describe "the same entry name from another catalog" $ do
  it "takes the place of the one it replaced" $
    scene $ \sc dir -> do
      (other, _) <- addCat sc "other" [stored "restate"] []
      writeManifest sc ["format: 1", "catalogs: {}", "components: []"]
      void $ install sc ["official/restate"]
      void $ install sc ["other/restate", "--force"]
      manifestLines sc
        `shouldReturn` ["format: 1", "catalogs:", "  official: " <> urlOf dir, "  other: " <> urlOf other, "components:", "  - other/restate"]
      map snd <$> records sc `shouldReturn` ["other/restate", "other/restate"]
      shouldBeInSync sc

  it "isn't added, with a warning, while the listed one is still in another tool" $
    scene $ \sc dir -> do
      void $ addCat sc "other" [stored "restate"] []
      writeManifest sc ["format: 1", "catalogs: {}", "components: []"]
      void $ install sc ["official/restate"]
      r <- install sc ["other/restate", "--tool", "codex", "--force"]
      manifestLines sc `shouldReturn` listing dir ["  - official/restate"]
      ranErr r `shouldSatisfy` Text.isInfixOf "warning: other/restate wasn't added to the manifest"
      map snd <$> records sc `shouldReturn` ["official/restate", "official/restate"]

-- | A manifest names a catalog by its location, so of two followed catalogs
-- in one place it means the one 'resolveManifest' picks.
samePlaceSpec :: Spec
samePlaceSpec = describe "a catalog followed under two names" $ do
  it "isn't declared for the name the manifest wouldn't mean, with a warning" $
    twice $ \sc dir -> do
      let empty = ["format: 1", "catalogs: {}", "components: []"]
      writeManifest sc empty
      r <- install sc ["beta/restate"]
      manifestLines sc `shouldReturn` empty
      records sc `shouldReturn` []
      Text.lines (ranErr r) `shouldBe` [warning]
      ranOut r `shouldNotSatisfy` Text.isInfixOf "updated the manifest"
      shouldBeInSync sc
      void $ install sc ["alpha/sharpen"]
      manifestLines sc `shouldReturn` declaring "alpha" dir ["components:", "  - alpha/sharpen"]
      shouldBeInSync sc

  it "isn't listed under a short name that means the other one" $
    twice $ \sc dir -> do
      let gx = declaring "gx" dir
      writeManifest sc (gx ["components: []"])
      r <- install sc ["beta/restate"]
      manifestLines sc `shouldReturn` gx ["components: []"]
      records sc `shouldReturn` []
      Text.lines (ranErr r) `shouldBe` [warning]
      void $ install sc ["alpha/sharpen"]
      manifestLines sc `shouldReturn` gx ["components:", "  - gx/sharpen"]
      shouldBeInSync sc

  it "keeps the other one's line and records on install and uninstall" $
    twice $ \sc dir -> do
      writeManifest sc (declaring "alpha" dir ["components: []"])
      void $ install sc ["alpha/restate", "--tool", "claude-code"]
      let listed = declaring "alpha" dir ["components:", "  - name: alpha/restate", "    tools: [claude-code]"]
          unchanged = do
            manifestLines sc `shouldReturn` listed
            records sc `shouldReturn` [(claudeSkills sc </> "restate", "alpha/restate")]
            shouldBeInSync sc
      unchanged
      r <- install sc ["beta/restate", "--tool", "codex"]
      Text.lines (ranErr r) `shouldBe` [warning]
      unchanged
      removed <- remove sc ["beta/restate"]
      ranOut removed `shouldNotSatisfy` Text.isInfixOf "updated the manifest"
      unchanged
      void $ remove sc ["alpha/restate"]
      manifestLines sc `shouldReturn` declaring "alpha" dir ["components: []"]
      records sc `shouldReturn` []
  where
    twice action = scene $ \sc dir -> do
      addPath sc "alpha" dir
      addPath sc "beta" dir
      action sc dir
    declaring name dir rest = ["format: 1", "catalogs:", "  " <> name <> ":", "    path: " <> Text.pack dir] <> rest
    warning = "warning: beta/restate wasn't added to the manifest, because the catalogs beta and alpha are in the same place"

uninstallSpec :: Spec
uninstallSpec = describe "uninstall" $ do
  it "removes the line and the records, and keeps every other line" $
    scene $ \sc dir -> do
      writeManifest sc (commented dir)
      void $ install sc ["restate"]
      r <- remove sc ["restate"]
      manifestLines sc `shouldReturn` commented dir
      records sc `shouldReturn` []
      Text.lines (ranOut r) `shouldContain` ["updated the manifest, " <> Text.pack (manifestPath sc)]

  it "--tool lists the tools that are left" $
    scene $ \sc dir -> do
      writeManifest sc (listing dir ["  - official/restate"])
      void $ install sc ["restate"]
      void $ remove sc ["restate", "--tool", "codex"]
      manifestLines sc `shouldReturn` listing dir ["  - name: official/restate", "    tools: [claude-code]"]
      records sc `shouldReturn` [(claudeSkills sc </> "restate", "official/restate")]
      shouldBeInSync sc

  it "--tool removes the line with the last tool" $
    scene $ \sc dir -> do
      writeManifest sc (listing dir ["  - official/sharpen"])
      void $ install sc ["restate", "--tool", "codex"]
      void $ remove sc ["restate", "--tool", "codex"]
      manifestLines sc `shouldReturn` listing dir ["  - official/sharpen"]
      records sc `shouldReturn` []

  it "changes nothing in the manifest when the entry isn't listed" $
    scene $ \sc dir -> do
      void $ install sc ["restate", "--no-manifest"]
      writeManifest sc (commented dir)
      r <- remove sc ["restate"]
      manifestLines sc `shouldReturn` commented dir
      ranOut r `shouldNotSatisfy` Text.isInfixOf "updated the manifest"

  it "leaves a listed entry of the same name from another catalog" $
    scene $ \sc _ -> do
      let other = ["format: 1", "catalogs:", "  official: https://git.example.com/other", "components:", "  - official/restate"]
      void $ install sc ["restate"]
      writeManifest sc other
      void $ remove sc ["restate"]
      manifestLines sc `shouldReturn` other

  -- SPEC GAP: without the subscription, the catalog's location isn't
  -- known. This assumes the record of manifest installs decides.
  it "works after the user stops following the catalog" $
    scene $ \sc dir -> do
      let gx comps = ["format: 1", "catalogs:", "  gx: " <> urlOf dir, "components:"] <> comps
      writeManifest sc (gx ["  - gx/sharpen"])
      void $ install sc ["restate"]
      removeCatalog (scDirs sc) "official" >>= either (fail . show) pure
      void $ remove sc ["restate"]
      manifestLines sc `shouldReturn` gx ["  - gx/sharpen"]
      records sc `shouldReturn` []

untouchedSpec :: Spec
untouchedSpec = describe "the manifest stays as it is" $ do
  it "with --no-manifest, along with the records" $
    scene $ \sc dir -> do
      writeManifest sc (commented dir)
      void $ install sc ["sharpen"]
      before <- (,) <$> manifestLines sc <*> records sc
      let unchanged = ((,) <$> manifestLines sc <*> records sc) `shouldReturn` before
      void $ install sc ["restate", "--no-manifest"]
      unchanged
      void $ remove sc ["restate", "--no-manifest"]
      unchanged

  it "missing, when there is none" $
    scene $ \sc _ -> do
      forM_ [["install", "--yes", "restate"], ["uninstall", "restate"]] $ \args -> do
        r <- pantryOk sc args
        ranErr r `shouldBe` ""
        ranOut r `shouldNotSatisfy` Text.isInfixOf "manifest"
        doesFileExist (manifestPath sc) `shouldReturn` False
        doesFileExist (managedFile (scDirs sc)) `shouldReturn` False

  it "after an install that fails" $
    scene $ \sc dir -> do
      writeManifest sc (commented dir)
      before <- ByteString.readFile (manifestPath sc)
      createDirectoryIfMissing True (claudeSkills sc </> "restate")
      r <- pantry sc ["install", "--yes", "restate"]
      ranExit r `shouldBe` ExitFailure 1
      ByteString.readFile (manifestPath sc) `shouldReturn` before
      records sc `shouldReturn` []

  it "after an uninstall that fails" $
    scene $ \sc dir -> do
      writeManifest sc (commented dir)
      void $ install sc ["restate"]
      before <- (,) <$> manifestLines sc <*> records sc
      writeUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") "edited\n"
      r <- pantry sc ["uninstall", "restate"]
      ranExit r `shouldBe` ExitFailure 1
      ((,) <$> manifestLines sc <*> records sc) `shouldReturn` before

-- SPEC GAP: the spec doesn't say what happens when the manifest can't be
-- changed. The install is done by then and exit code 1 means nothing was
-- installed, so this assumes a warning and exit code 0.
problemSpec :: Spec
problemSpec = describe "a manifest that can't be changed" $ do
  it "is reported when it can't be written, and the command succeeds" $
    scene $ \sc dir -> do
      writeManifest sc (commented dir)
      -- Pantry writes this file first, and can't while it's a folder.
      createDirectory (manifestPath sc <> ".tmp")
      r <- install sc ["restate"]
      ranErr r `shouldSatisfy` Text.isInfixOf "warning: couldn't update the manifest: "
      manifestLines sc `shouldReturn` commented dir
      records sc `shouldReturn` []

  it "stays as it is, with a warning, and the command succeeds" $
    scene $ \sc _ -> do
      let broken = ["format: 1", "catalogs: {}", "components: [nope]"]
      writeManifest sc broken
      r <- install sc ["restate"]
      ranErr r `shouldSatisfy` Text.isInfixOf "warning: the manifest wasn't changed"
      ranErr r `shouldSatisfy` Text.isInfixOf "manifest.yaml:3:"
      records sc `shouldReturn` []
      map installedTool <$> readInstalls (scDirs sc) `shouldReturn` [Just ClaudeCode, Just Codex]
      void $ remove sc ["restate"]
      manifestLines sc `shouldReturn` broken

  it "doesn't keep the records of an uninstall" $
    scene $ \sc dir -> do
      writeManifest sc (commented dir)
      void $ install sc ["restate"]
      let broken = ["format: 1", "catalogs: {}", "components: [nope]"]
      writeManifest sc broken
      r <- remove sc ["restate"]
      ranErr r `shouldSatisfy` Text.isInfixOf "warning: the manifest wasn't changed"
      manifestLines sc `shouldReturn` broken
      records sc `shouldReturn` []
