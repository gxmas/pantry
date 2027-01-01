-- | Tests for @pantry manifest init@, written from the manifest
-- proposal (now docs/design.md, "The manifest") and the item's spec in
-- backlog/manifest/items/pr09.md, not from the implementation.
--
-- Where the spec is silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.ManifestInitSpec (spec) where

import Control.Exception (bracket, bracket_, finally, try)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import GHC.IO.Handle (hDuplicate, hDuplicateTo)
import Options.Applicative (ParserResult (..))
import Pantry.Catalog (Tool (..))
import Pantry.Catalogs
import Pantry.Cli (Command (..), main, noticeAllowed, parseArgs)
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Manifest
import Pantry.ManifestInit
import Pantry.ManifestState
import Pantry.Subscriptions (Location (..))
import Pantry.Sync
import System.Directory
import System.Environment (lookupEnv, setEnv, unsetEnv, withArgs)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO
import Test.Hspec

spec :: Spec
spec = do
  parseSpec
  acceptanceSpec
  toolsSpec
  leftOutSpec
  refuseSpec
  commandSpec

-- ---------------------------------------------------------------------
-- Helpers

manifestPath :: Sc -> FilePath
manifestPath sc = scRoot sc </> "config" </> "pantry" </> "manifest.yaml"

initOk :: Sc -> Env -> IO InitResult
initOk sc env =
  initManifest (scDirs sc) env (manifestPath sc) >>= either (fail . show) pure

readBack :: Sc -> IO Manifest
readBack sc =
  readManifest (manifestPath sc) >>= \case
    Right (Just m) -> pure m
    other -> fail ("no manifest: " <> show other)

-- | Each component in the file, and its tools.
components :: Manifest -> [(Text, Maybe [Tool])]
components m = [(compCatalog c <> "/" <> compEntry c, compTools c) | c <- manifestComponents m]

-- | The record every one of these installs should have.
recordsOf :: [Installed] -> [Managed]
recordsOf is = sort [Managed (installedFolder i) (installedCatalog i) (installedEntry i) | i <- is]

shouldPlanNothing :: Sc -> Env -> Expectation
shouldPlanNothing sc env = do
  p <- planSync (scDirs sc) env (SyncRequest False) =<< readBack sc
  p `shouldSatisfy` syncPlanIsEmpty
  syncSkipped p `shouldBe` []

-- | A catalog in a folder, followed by path.
addFolder :: Sc -> Text -> [E] -> IO FilePath
addFolder sc name es = do
  (dir, _) <- mkRepo sc (Text.unpack name <> "-folder") (("catalog.yaml", catalogYaml es) : concatMap defaultFiles es)
  addPath sc name dir
  pure dir

-- | Runs @pantry@ with these arguments in the scene. Returns its exit code,
-- standard output, and standard error.
pantry :: Sc -> [String] -> IO (ExitCode, Text, Text)
pantry sc args = withVars vars $ do
  (code, err) <- capture "err" stderr $ capture "out" stdout (either id (const ExitSuccess) <$> try (withArgs args main))
  let (c, out) = code
  pure (c, out, err)
  where
    vars =
      [ ("HOME", Just (home sc))
      , ("XDG_CONFIG_HOME", Just (scRoot sc </> "config"))
      , ("XDG_STATE_HOME", Just (scRoot sc </> "state"))
      , ("XDG_CACHE_HOME", Just (scRoot sc </> "cache"))
      , ("XDG_DATA_HOME", Nothing)
      , ("PANTRY_BIN_DIR", Nothing)
      , ("CLAUDE_CONFIG_DIR", Nothing)
      , ("CODEX_HOME", Nothing)
      , ("PANTRY_NO_UPDATE_NOTIFIER", Just "1")
      ]
    capture name h action = do
      let file = scRoot sc </> name
      r <- bracket (hFlush h >> hDuplicate h) (\old -> hDuplicateTo old h >> hClose old) $ \_ ->
        withFile file WriteMode (`hDuplicateTo` h) >> action `finally` hFlush h
      (,) r <$> readUtf8 file

withVars :: [(String, Maybe String)] -> IO a -> IO a
withVars vars action = do
  saved <- mapM (\(n, _) -> (,) n <$> lookupEnv n) vars
  bracket_ (set vars) (set saved) action
  where
    set vs = forM_ vs $ \(n, v) -> maybe (unsetEnv n) (setEnv n) v

-- ---------------------------------------------------------------------

parseSpec :: Spec
parseSpec = describe "the command line" $ do
  it "parses manifest init, with and without --file" $ do
    parsed ["manifest", "init"] `shouldBe` Just (ManifestInit Nothing)
    parsed ["manifest", "init", "--file", "mine.yaml"] `shouldBe` Just (ManifestInit (Just "mine.yaml"))

  it "needs the init subcommand, and takes no argument" $ do
    parsed ["manifest"] `shouldBe` Nothing
    parsed ["manifest", "init", "mine.yaml"] `shouldBe` Nothing

  it "allows the update notice" $
    noticeAllowed (ManifestInit Nothing) `shouldBe` True
  where
    parsed args = case parseArgs args of
      Success c -> Just c
      _ -> Nothing

acceptanceSpec :: Spec
acceptanceSpec = describe "the manifest written" $ do
  it "lists installs from a git and a path catalog once each, and records them all" $
    withScene $ \sc -> do
      env <- withTools sc
      (gitDir, _) <- addCat sc "official" [stored "restate", stored "sharpen"] []
      folder <- addFolder sc "mine" [stored "local"]
      void $ installOk sc env (req ["restate", "local"])
      void $ installOk sc env (onTool Codex ["sharpen"])
      r <- initOk sc env
      m <- readBack sc
      [(mcName c, mcLocation c) | c <- manifestCatalogs m]
        `shouldBe` [("mine", LocalPath folder), ("official", GitUrl (urlOf gitDir) Nothing)]
      components m
        `shouldMatchList` [("mine/local", Nothing), ("official/restate", Nothing), ("official/sharpen", Just [Codex])]
      initLeftOut r `shouldBe` []
      installs <- readInstalls (scDirs sc)
      length installs `shouldBe` 5
      sort <$> readManaged (scDirs sc) `shouldReturn` recordsOf installs
      shouldPlanNothing sc env

  it "keeps the ref a catalog is followed at" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- mkRepo sc "reffed" (("catalog.yaml", catalogYaml [stored "restate"]) : defaultFiles (stored "restate"))
      addCatalog (scDirs sc) (AddRequest (urlOf dir) (Just "team") (Just "main")) >>= either (fail . show) (const (pure ()))
      void $ installOk sc env (req ["restate"])
      void $ initOk sc env
      map mcLocation . manifestCatalogs <$> readBack sc `shouldReturn` [GitUrl (urlOf dir) (Just "main")]
      shouldPlanNothing sc env

  it "starts with one comment line, and has no other" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["restate"])
      void $ initOk sc env
      ls <- Text.lines <$> readUtf8 (manifestPath sc)
      map (Text.isPrefixOf "#") ls `shouldBe` True : map (const False) (drop 1 ls)
      doesFileExist (manifestPath sc <> ".tmp") `shouldReturn` False

  -- SPEC GAP: whether a followed catalog with nothing installed is
  -- declared. The proposal says "the catalogs they come from".
  it "leaves out catalogs nothing is installed from, and can be empty" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "official" [stored "restate"] []
      void $ initOk sc env
      m <- readBack sc
      manifestCatalogs m `shouldBe` []
      components m `shouldBe` []
      shouldPlanNothing sc env

toolsSpec :: Spec
toolsSpec = describe "tools" $ do
  it "gives none to an entry in every tool it works with" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "official" [(stored "claude-only") {eTools = ["claude-code"]}] []
      void $ installOk sc env (req ["claude-only"])
      void $ initOk sc env
      components <$> readBack sc `shouldReturn` [("official/claude-only", Nothing)]
      shouldPlanNothing sc env

  it "gives none when the only other tool isn't on the machine" $
    withScene $ \sc -> do
      env <- withClaudeOnly sc
      void $ addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["restate"])
      void $ initOk sc env
      components <$> readBack sc `shouldReturn` [("official/restate", Nothing)]
      shouldPlanNothing sc env

  it "gives a list when a tool was added to the machine after the install" $
    withScene $ \sc -> do
      claudeOnly <- withClaudeOnly sc
      void $ addCat sc "official" [stored "restate"] []
      void $ installOk sc claudeOnly (req ["restate"])
      env <- withTools sc
      void $ initOk sc env
      components <$> readBack sc `shouldReturn` [("official/restate", Just [ClaudeCode])]
      shouldPlanNothing sc env

  it "gives none to a CLI" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <-
        mkRepo sc "clis" $
          [ ("catalog.yaml", catalogYaml [(stored "standup") {eType = "cli"}])
          , ("components/standup/LICENSE", mit)
          , ("components/standup/bin/standup", "#!/bin/sh\n")
          ]
      let program = dir </> "components" </> "standup" </> "bin" </> "standup"
      getPermissions program >>= setPermissions program . setOwnerExecutable True
      addPath sc "team" dir
      is <- installOk sc env (req ["standup"])
      void $ initOk sc env
      components <$> readBack sc `shouldReturn` [("team/standup", Nothing)]
      readManaged (scDirs sc) `shouldReturn` recordsOf is
      shouldPlanNothing sc env

  -- SPEC GAP: where an entry its catalog no longer has would install. The
  -- list keeps it where it is, should the entry come back.
  it "gives a list to an entry gone from its catalog and in one tool only" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "other"] []
      void $ installOk sc env (onTool ClaudeCode ["restate"])
      void $ commitFiles dir [("catalog.yaml", catalogYaml [stored "other"])]
      void $ updateCatalogs (scDirs sc) ["official"]
      void $ initOk sc env
      components <$> readBack sc `shouldReturn` [("official/restate", Just [ClaudeCode])]

leftOutSpec :: Spec
leftOutSpec = describe "installs left out" $ do
  it "leaves out an install whose catalog is no longer followed" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "official" [stored "restate"] []
      void $ addCat sc "old" [stored "gone"] []
      kept <- installOk sc env (req ["restate"])
      void $ installOk sc env (req ["gone"])
      void $ removeCatalog (scDirs sc) "old"
      r <- initOk sc env
      initLeftOut r `shouldBe` [CatalogNotFollowed "old/gone" "old"]
      m <- readBack sc
      map mcName (manifestCatalogs m) `shouldBe` ["official"]
      components m `shouldBe` [("official/restate", Nothing)]
      sort <$> readManaged (scDirs sc) `shouldReturn` recordsOf kept

  -- SPEC GAP: a manifest can't hold two entries with one name, and both can
  -- be installed, in different tools. The first by catalog name is listed.
  it "lists one of two installs that share an entry name" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "aa" [stored "restate"] []
      void $ addCat sc "bb" [stored "restate"] []
      kept <- installOk sc env (onTool Codex ["aa/restate"])
      void $ installOk sc env (onTool ClaudeCode ["bb/restate"])
      r <- initOk sc env
      initLeftOut r `shouldBe` [SameEntryName "bb/restate" "aa/restate"]
      components <$> readBack sc `shouldReturn` [("aa/restate", Just [Codex])]
      readManaged (scDirs sc) `shouldReturn` recordsOf kept
      shouldPlanNothing sc env

  -- SPEC GAP: one catalog followed under two names. A manifest matches
  -- catalogs by location, so it can mean only one of them.
  it "leaves out an install from a second name for the same catalog" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "aa" [stored "restate", stored "sharpen"] []
      addUrl sc "bb" dir
      void $ installOk sc env (req ["aa/restate", "bb/sharpen"])
      r <- initOk sc env
      initLeftOut r `shouldBe` [SamePlace "bb/sharpen" "bb" "aa"]
      shouldPlanNothing sc env

refuseSpec :: Spec
refuseSpec = describe "refusing" $ do
  it "leaves an existing file and the records alone" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["restate"])
      writeUtf8 (manifestPath sc) "not a manifest\n"
      initManifest (scDirs sc) env (manifestPath sc) `shouldReturn` Left ManifestExists
      readUtf8 (manifestPath sc) `shouldReturn` "not a manifest\n"
      readManaged (scDirs sc) `shouldReturn` []

  -- SPEC GAP: a link to a missing file, as from a dotfiles folder that
  -- isn't there yet. Replacing it would lose the link.
  it "counts a link to a missing file as existing" $
    withScene $ \sc -> do
      env <- withTools sc
      createFileLink (scRoot sc </> "nowhere.yaml") (manifestPath sc)
      initManifest (scDirs sc) env (manifestPath sc) `shouldReturn` Left ManifestExists
      pathIsSymbolicLink (manifestPath sc) `shouldReturn` True

  it "writes nothing when catalogs.yaml can't be read" $
    withScene $ \sc -> do
      env <- withTools sc
      writeUtf8 (dirsSubscriptions (scDirs sc)) "format: 1\ncatalogs: 3\n"
      initManifest (scDirs sc) env (manifestPath sc) >>= \case
        Left (InitLoadFailed (SubscriptionsProblems _)) -> pure ()
        other -> expectationFailure (show other)
      doesPathExist (manifestPath sc) `shouldReturn` False

commandSpec :: Spec
commandSpec = describe "pantry manifest init" $ do
  it "writes the default file and exits 0, then refuses with 1 and keeps its bytes" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "old" [stored "gone"] []
      folder <- addFolder sc "mine" [stored "local"]
      void $ installOk sc env (req ["local", "gone"])
      void $ removeCatalog (scDirs sc) "old"
      (code, out, err) <- pantry sc ["manifest", "init"]
      code `shouldBe` ExitSuccess
      out `shouldBe` "wrote " <> Text.pack (manifestPath sc) <> ": 1 component from 1 catalog\n"
      Text.lines err
        `shouldBe` [ "note: catalog mine is the folder " <> Text.pack folder <> ", so this manifest won't work on another machine"
                   , "note: left out old/gone, because you no longer follow the catalog old"
                   ]
      written <- ByteString.readFile (manifestPath sc)
      (code2, out2, err2) <- pantry sc ["manifest", "init"]
      (code2, out2) `shouldBe` (ExitFailure 1, "")
      err2 `shouldBe` "error: " <> Text.pack (manifestPath sc) <> " already exists, so Pantry didn't write a manifest\n"
      ByteString.readFile (manifestPath sc) `shouldReturn` written

  it "writes to --file, creating its folder, and not to the default place" $
    withScene $ \sc -> do
      let file = scRoot sc </> "dotfiles" </> "mine.yaml"
      (code, _, _) <- pantry sc ["manifest", "init", "--file", file]
      code `shouldBe` ExitSuccess
      doesFileExist file `shouldReturn` True
      doesPathExist (manifestPath sc) `shouldReturn` False

  it "exits 1 when catalogs.yaml can't be read" $
    withScene $ \sc -> do
      writeUtf8 (dirsSubscriptions (scDirs sc)) "format: 1\ncatalogs: 3\n"
      (code, _, _) <- pantry sc ["manifest", "init"]
      code `shouldBe` ExitFailure 1
