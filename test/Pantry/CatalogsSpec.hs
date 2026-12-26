-- | Tests for adding, removing, and updating catalogs, written from
-- docs/subscriptions.md and the haddocks of "Pantry.Catalogs", not from any
-- implementation.
--
-- Every fixture is built at runtime in a fresh scratch directory: local git
-- repositories made with the @git@ program and referred to by
-- @file:///absolute/path@ URLs, plus plain directories for @path@ catalogs.
-- The 'Dirs' always point inside the scratch directory, so the real XDG
-- directories are never touched. The @defaultDirs@ test changes @XDG_*@
-- environment variables, so nothing here is marked @parallel@.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.CatalogsSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Catalogs
import Pantry.Diagnostic (Diagnostic)
import Pantry.Entries (Skipped (..), loadEntries)
import Pantry.Subscriptions
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  , setOwnerExecutable
  , setPermissions
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcess)
import Test.Hspec

-- ---------------------------------------------------------------------
-- Scratch environment

-- | A scratch directory and the 'Dirs' inside it.
data Env = Env
  { envRoot :: FilePath
  , envDirs :: Dirs
  }

withEnv :: (Env -> IO a) -> IO a
withEnv action =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-catalogs"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly
    ( \root -> do
        createDirectoryIfMissing True (root </> "config" </> "pantry")
        action
          Env
            { envRoot = root
            , envDirs =
                Dirs
                  { dirsSubscriptions = root </> "config" </> "pantry" </> "catalogs.yaml"
                  , dirsState = root </> "state" </> "pantry" </> "catalogs.yaml"
                  , dirsCache = root </> "cache" </> "pantry" </> "catalogs"
                  }
            }
    )

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

readUtf8 :: FilePath -> IO Text
readUtf8 path = Encoding.decodeUtf8 <$> ByteString.readFile path

-- | Write the subscriptions file.
writeSubs :: Env -> [Text] -> IO ()
writeSubs env = writeUtf8 (dirsSubscriptions (envDirs env)) . Text.unlines

readSubsText :: Env -> IO Text
readSubsText = readUtf8 . dirsSubscriptions . envDirs

-- | The subscriptions as 'readSubscriptions' sees them. Only call when the
-- file exists, since reading a missing file creates it.
subsOf :: Env -> IO [Subscription]
subsOf env =
  readSubscriptions (dirsSubscriptions (envDirs env)) >>= \case
    Right subs -> pure subs
    Left problems -> expectationFailure' ("subscriptions file has problems: " <> show problems)

expectationFailure' :: String -> IO a
expectationFailure' message = expectationFailure message >> error message

-- | Everything on disk that Pantry owns, for "nothing changed" checks.
data Disk = Disk
  { diskSubs :: Maybe ByteString.ByteString
  , diskState :: Maybe ByteString.ByteString
  , diskCache :: [FilePath]
  }
  deriving stock (Eq, Show)

snapshot :: Env -> IO Disk
snapshot env = do
  let dirs = envDirs env
  subs <- readIfExists (dirsSubscriptions dirs)
  state <- readIfExists (dirsState dirs)
  cacheExists <- doesDirectoryExist (dirsCache dirs)
  cache <- if cacheExists then listDirectory (dirsCache dirs) else pure []
  pure (Disk subs state (sortedNames cache))
  where
    readIfExists path = do
      exists <- doesFileExist path
      if exists then Just <$> ByteString.readFile path else pure Nothing
    sortedNames = Map.keys . Map.fromList . map (\n -> (n, ()))

cachedFile :: Env -> Text -> FilePath -> FilePath
cachedFile env name file = dirsCache (envDirs env) </> Text.unpack name </> file

-- ---------------------------------------------------------------------
-- Fixtures

git :: FilePath -> [String] -> IO String
git dir args = readProcess "git" (["-C", dir] <> args) ""

-- | A catalog.yaml that passes validation. The tag shows up in a category
-- meaning, so two commits can be told apart by reading the copy.
catalogYaml :: Maybe Text -> Text -> Text
catalogYaml name tag =
  Text.unlines $
    ["format: 1"]
      <> maybe [] (\n -> ["name: " <> n]) name
      <> [ "categories:"
         , "  explanation: Help you understand things, " <> tag <> "."
         , "components: []"
         ]

-- | A catalog.yaml that fails validation (unknown top-level field).
invalidYaml :: Text
invalidYaml = "format: 1\nbogus: true\ncategories: {}\ncomponents: []\n"

-- | Write files into a git work tree, commit them, and return the commit.
commitFiles :: FilePath -> [(FilePath, Text)] -> IO Text
commitFiles dir files = do
  forM_ files $ \(file, contents) -> writeUtf8 (dir </> file) contents
  void (git dir ["add", "-A"])
  void (git dir ["commit", "-q", "-m", "change"])
  Text.strip . Text.pack <$> git dir ["rev-parse", "HEAD"]

-- | A new git repository named @name@ under the scratch directory, with one
-- commit holding the given catalog.yaml. Returns its path and the commit.
mkRepo :: Env -> FilePath -> Text -> IO (FilePath, Text)
mkRepo env name yaml = do
  let dir = envRoot env </> "repos" </> name
  createDirectoryIfMissing True dir
  void (git dir ["init", "-q", "-b", "main"])
  void (git dir ["config", "user.email", "test@example.com"])
  void (git dir ["config", "user.name", "Test"])
  void (git dir ["config", "commit.gpgsign", "false"])
  commit <- commitFiles dir [("catalog.yaml", yaml)]
  pure (dir, commit)

-- | A plain directory holding a catalog, for @path@ catalogs.
mkPlainCatalog :: Env -> FilePath -> Text -> IO FilePath
mkPlainCatalog env name yaml = do
  let dir = envRoot env </> "plain" </> name
  createDirectoryIfMissing True dir
  writeUtf8 (dir </> "catalog.yaml") yaml
  pure dir

urlOf :: FilePath -> Text
urlOf dir = "file://" <> Text.pack dir

-- | Subscriptions file lines for a url catalog.
urlEntry :: Text -> FilePath -> Maybe Text -> [Text]
urlEntry name dir ref =
  ["  " <> name <> ":", "    url: " <> urlOf dir] <> maybe [] (\r -> ["    ref: " <> r]) ref

pathEntry :: Text -> FilePath -> [Text]
pathEntry name dir = ["  " <> name <> ":", "    path: " <> Text.pack dir]

subsHeader :: [Text]
subsHeader = ["format: 1", "catalogs:"]

addUrl :: Env -> FilePath -> IO (Either CatalogError Subscription)
addUrl env dir = addCatalog (envDirs env) (AddRequest (urlOf dir) Nothing Nothing)

isHex40 :: Text -> Bool
isHex40 t = Text.length t == 40 && Text.all (\c -> isDigit c || c `elem` ['a' .. 'f']) t

-- | Predicates on errors, ignoring their payloads.
isInvalidName, isInvalidLocation, isCatalogProblems, isSubsProblems, isGitFailed :: CatalogError -> Bool
isInvalidName = \case InvalidName _ -> True; _ -> False
isInvalidLocation = \case InvalidLocation _ -> True; _ -> False
isCatalogProblems = \case CatalogProblems (_ : _) -> True; _ -> False
isSubsProblems = \case SubscriptionsProblems (_ : _) -> True; _ -> False
isGitFailed = \case GitFailed _ -> True; _ -> False

-- | Runs the action with a git template whose post-checkout hook appends
-- the text to the subscriptions file, so the file changes while
-- @catalog add@ clones.
duringClone :: Env -> Text -> IO a -> IO a
duringClone env text action = do
  let template = envRoot env </> "template"
      hook = template </> "hooks" </> "post-checkout"
      extra = envRoot env </> "extra.yaml"
  createDirectoryIfMissing True (template </> "hooks")
  writeUtf8 extra text
  writeFile hook ("#!/bin/sh\ncat '" <> extra <> "' >> '" <> dirsSubscriptions (envDirs env) <> "'\n")
  perms <- getPermissions hook
  setPermissions hook (setOwnerExecutable True perms)
  bracket (setEnv "GIT_TEMPLATE_DIR" template) (const (unsetEnv "GIT_TEMPLATE_DIR")) (const action)

leftWith :: (CatalogError -> Bool) -> Either CatalogError a -> Bool
leftWith p = either p (const False)

resultName :: UpdateResult -> Text
resultName = \case
  Updated n _ _ -> n
  Unchanged n _ -> n
  Kept n _ _ -> n
  Local n -> n
  UpdateFailed n _ -> n

-- | Run an action that must leave the disk exactly as it was.
unchanged :: Env -> IO a -> IO a
unchanged env action = do
  old <- snapshot env
  result <- action
  new <- snapshot env
  new `shouldBe` old
  pure result

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
  addSpec
  removeSpec
  updateSpec
  stateSpec
  fetchedSpec

addSpec :: Spec
addSpec = describe "addCatalog" $ do
  describe "a URL" $ do
    it "returns the subscription, and records it, the commit, and the copy" $ withEnv $ \env -> do
      writeSubs env (subsHeader <> pathEntry "pre" (envRoot env))
      (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      result <- addUrl env repo
      result `shouldBe` Right (Subscription "tools" (GitUrl (urlOf repo) Nothing))
      subs <- subsOf env
      subs `shouldContain` [Subscription "tools" (GitUrl (urlOf repo) Nothing)]
      length subs `shouldBe` 2
      state <- readState (envDirs env)
      Map.lookup "tools" state `shouldSatisfy` maybe False isHex40
      state `shouldBe` Map.fromList [("tools", commit)]
      doesFileExist (cachedFile env "tools" "catalog.yaml") `shouldReturn` True
      readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` Text.isInfixOf "v1")

    describe "when the subscriptions file changes during the clone" $ do
      it "keeps the edit and adds the catalog" $ withEnv $ \env -> do
        writeSubs env (subsHeader <> pathEntry "pre" (envRoot env))
        (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
        late <- mkPlainCatalog env "late" (catalogYaml Nothing "late")
        result <- duringClone env (Text.unlines (pathEntry "late" late)) (addUrl env repo)
        result `shouldBe` Right (Subscription "tools" (GitUrl (urlOf repo) Nothing))
        (map subscriptionName <$> subsOf env) `shouldReturn` ["late", "pre", "tools"]

      it "writes nothing when the edit leaves the file with problems" $ withEnv $ \env -> do
        writeSubs env (subsHeader <> pathEntry "pre" (envRoot env))
        (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
        result <- duringClone env "  broken: [\n" (addUrl env repo)
        result `shouldSatisfy` leftWith isSubsProblems
        readSubsText env >>= (`shouldSatisfy` Text.isSuffixOf "  broken: [\n")

      it "reports NameTaken when the edit adds a catalog with the same name" $ withEnv $ \env -> do
        writeSubs env (subsHeader <> pathEntry "pre" (envRoot env))
        (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
        other <- mkPlainCatalog env "other" (catalogYaml Nothing "other")
        result <- duringClone env (Text.unlines (pathEntry "tools" other)) (addUrl env repo)
        result `shouldBe` Left (NameTaken "tools")
        subsOf env `shouldReturn` [Subscription "pre" (LocalPath (envRoot env)), Subscription "tools" (LocalPath other)]

    it "keeps the state of catalogs already fetched" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (a, commitA) <- mkRepo env "aaa" (catalogYaml Nothing "a")
      (b, commitB) <- mkRepo env "bbb" (catalogYaml Nothing "b")
      _ <- addUrl env a
      _ <- addUrl env b
      readState (envDirs env) `shouldReturn` Map.fromList [("aaa", commitA), ("bbb", commitB)]

    it "follows the given ref and records that branch's commit" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, mainCommit) <- mkRepo env "tools" (catalogYaml Nothing "main-v")
      void (git repo ["checkout", "-q", "-b", "dev"])
      devCommit <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "dev-v")]
      void (git repo ["checkout", "-q", "main"])
      devCommit `shouldNotBe` mainCommit
      result <- addCatalog (envDirs env) (AddRequest (urlOf repo) Nothing (Just "dev"))
      result `shouldBe` Right (Subscription "tools" (GitUrl (urlOf repo) (Just "dev")))
      readState (envDirs env) `shouldReturn` Map.fromList [("tools", devCommit)]
      readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` Text.isInfixOf "dev-v")
      text <- readSubsText env
      text `shouldSatisfy` Text.isInfixOf "dev"
      subsOf env >>= (`shouldContain` [Subscription "tools" (GitUrl (urlOf repo) (Just "dev"))])

    it "follows the default branch without a ref" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "default-v")
      void (git repo ["checkout", "-q", "-b", "other"])
      _ <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "other-v")]
      void (git repo ["checkout", "-q", "main"])
      _ <- addUrl env repo
      readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` Text.isInfixOf "default-v")

    it "fails with GitFailed when the ref doesn't exist, changing nothing" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      result <- unchanged env (addCatalog (envDirs env) (AddRequest (urlOf repo) Nothing (Just "no-such-branch")))
      result `shouldSatisfy` leftWith isGitFailed

    it "fails with GitFailed for a repository that doesn't exist, changing nothing" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      let missing = envRoot env </> "repos" </> "missing"
      result <- unchanged env (addUrl env missing)
      result `shouldSatisfy` leftWith isGitFailed

  describe "a directory" $ do
    it "adds a path catalog without fetching anything" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      dir <- mkPlainCatalog env "mine" (catalogYaml Nothing "v1")
      result <- addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing Nothing)
      result `shouldBe` Right (Subscription "mine" (LocalPath dir))
      subsOf env >>= (`shouldContain` [Subscription "mine" (LocalPath dir)])
      readState (envDirs env) `shouldReturn` Map.empty
      doesDirectoryExist (cachedFile env "mine" "") `shouldReturn` False

    it "rejects --ref with a directory as InvalidLocation, changing nothing" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      dir <- mkPlainCatalog env "mine" (catalogYaml Nothing "v1")
      result <- unchanged env (addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing (Just "main")))
      result `shouldSatisfy` leftWith isInvalidLocation

    it "reports CatalogProblems for a directory without catalog.yaml" $ withEnv $ \env -> do
      -- SPEC GAP: a missing directory is not a separate error in the type, so
      -- it is assumed to surface as validation's missing catalog.yaml problem.
      writeSubs env subsHeader'
      let dir = envRoot env </> "plain" </> "nowhere"
      result <- unchanged env (addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing Nothing))
      result `shouldSatisfy` leftWith isCatalogProblems

    it "reports CatalogProblems for an invalid directory catalog, changing nothing" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      dir <- mkPlainCatalog env "bad" invalidYaml
      result <- unchanged env (addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing Nothing))
      result `shouldSatisfy` leftWith isCatalogProblems

  describe "name resolution" $ do
    it "prefers --name over the catalog's own name and the URL" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "from-url" (catalogYaml (Just "from-catalog") "v1")
      result <- addCatalog (envDirs env) (AddRequest (urlOf repo) (Just "from-flag") Nothing)
      fmap subscriptionName result `shouldBe` Right "from-flag"
      doesFileExist (cachedFile env "from-flag" "catalog.yaml") `shouldReturn` True
      Map.keys <$> readState (envDirs env) `shouldReturn` ["from-flag"]

    it "prefers the catalog's own name over the last part of the URL" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "from-url" (catalogYaml (Just "from-catalog") "v1")
      result <- addUrl env repo
      fmap subscriptionName result `shouldBe` Right "from-catalog"

    it "falls back to the last part of the URL" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "from-url" (catalogYaml Nothing "v1")
      result <- addUrl env repo
      fmap subscriptionName result `shouldBe` Right "from-url"

    it "drops a trailing .git from the last part of the URL" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools.git" (catalogYaml Nothing "v1")
      result <- addUrl env repo
      fmap subscriptionName result `shouldBe` Right "tools"

    it "uses the catalog's own name for a directory" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      dir <- mkPlainCatalog env "dirname" (catalogYaml (Just "suggested") "v1")
      result <- addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing Nothing)
      fmap subscriptionName result `shouldBe` Right "suggested"

    it "falls back to the last part of a directory" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      dir <- mkPlainCatalog env "dirname" (catalogYaml Nothing "v1")
      result <- addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing Nothing)
      fmap subscriptionName result `shouldBe` Right "dirname"

    it "reports NameTaken when another catalog has the name, changing nothing" $ withEnv $ \env -> do
      dir <- mkPlainCatalog env "tools" (catalogYaml Nothing "v1")
      writeSubs env (subsHeader <> pathEntry "tools" dir)
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v2")
      result <- unchanged env (addUrl env repo)
      -- SPEC GAP: the payload is assumed to be the clashing name.
      result `shouldBe` Left (NameTaken "tools")

    it "lets --name get around NameTaken" $ withEnv $ \env -> do
      dir <- mkPlainCatalog env "tools" (catalogYaml Nothing "v1")
      writeSubs env (subsHeader <> pathEntry "tools" dir)
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v2")
      result <- addCatalog (envDirs env) (AddRequest (urlOf repo) (Just "tools-2") Nothing)
      fmap subscriptionName result `shouldBe` Right "tools-2"

    it "reports NameTaken for the catalog's own name too" $ withEnv $ \env -> do
      dir <- mkPlainCatalog env "taken" (catalogYaml Nothing "v1")
      writeSubs env (subsHeader <> pathEntry "taken" dir)
      (repo, _) <- mkRepo env "other" (catalogYaml (Just "taken") "v2")
      result <- unchanged env (addUrl env repo)
      result `shouldBe` Left (NameTaken "taken")

    forM_ ["Upper", "under_score", "has space", "", "-", "-tools"] $ \bad ->
      it ("rejects --name " <> show bad) $ withEnv $ \env -> do
        writeSubs env subsHeader'
        (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
        let request = AddRequest (urlOf repo) (Just (Text.pack bad)) Nothing
        result <- unchanged env (addCatalog (envDirs env) request)
        result `shouldSatisfy` leftWith isInvalidName

    it "rejects a catalog name that isn't lowercase, changing nothing" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      -- the catalog's own invalid name is a catalog problem under validate
      -- rules, an invalid name under add rules: either way nothing is added.
      (repo, _) <- mkRepo env "tools" (catalogYaml (Just "Official") "v1")
      result <- unchanged env (addUrl env repo)
      -- SPEC GAP: both InvalidName and CatalogProblems are defensible, since
      -- validate rejects an uppercase catalog name. Either is accepted.
      result `shouldSatisfy` leftWith (\e -> isInvalidName e || isCatalogProblems e)

    it "rejects a last URL part that isn't a valid name, changing nothing" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "My_Repo" (catalogYaml Nothing "v1")
      result <- unchanged env (addUrl env repo)
      result `shouldSatisfy` leftWith isInvalidName

    it "accepts --name with digits and hyphens" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      result <- addCatalog (envDirs env) (AddRequest (urlOf repo) (Just "my-cat-2") Nothing)
      fmap subscriptionName result `shouldBe` Right "my-cat-2"

  describe "bad locations" $ do
    forM_ ["https://", "https:///no-host", "://nothing", "ssh://", "http://bad host/repo"] $ \bad ->
      it ("rejects the URL " <> show bad <> " as InvalidLocation, changing nothing") $ withEnv $ \env -> do
        writeSubs env subsHeader'
        result <- unchanged env (addCatalog (envDirs env) (AddRequest (Text.pack bad) (Just "x") Nothing))
        result `shouldSatisfy` leftWith isInvalidLocation

  describe "validation" $ do
    it "reports CatalogProblems for an invalid cloned catalog, changing nothing" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "bad" invalidYaml
      result <- unchanged env (addUrl env repo)
      result `shouldSatisfy` leftWith isCatalogProblems

    it "reports CatalogProblems for a repository with no catalog.yaml" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "empty" (catalogYaml Nothing "v1")
      void (git repo ["rm", "-q", "catalog.yaml"])
      void (git repo ["commit", "-q", "-m", "remove"])
      result <- unchanged env (addUrl env repo)
      result `shouldSatisfy` leftWith isCatalogProblems

    it "reports the same problems as validating in place" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "bad" invalidYaml
      result <- addUrl env repo
      case result of
        Left (CatalogProblems problems) -> length (problems :: [Diagnostic]) `shouldSatisfy` (>= 1)
        other -> expectationFailure ("expected CatalogProblems, got " <> show other)

  describe "the subscriptions file" $ do
    it "reports SubscriptionsProblems when the file is broken, changing nothing" $ withEnv $ \env -> do
      writeSubs env ["format: 1", "catalogs:", "  bad:", "    url: https://example.com/x", "    unknown: 1"]
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      result <- unchanged env (addUrl env repo)
      result `shouldSatisfy` leftWith isSubsProblems

    it "reports SubscriptionsProblems for an unsupported format" $ withEnv $ \env -> do
      writeSubs env ["format: 2", "catalogs: {}"]
      dir <- mkPlainCatalog env "mine" (catalogYaml Nothing "v1")
      result <- unchanged env (addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing Nothing))
      result `shouldSatisfy` leftWith isSubsProblems

    it "keeps comments and the existing block, adding the new block at the end" $ withEnv $ \env -> do
      let original =
            [ "# my catalogs"
            , "format: 1"
            , ""
            , "# the first one"
            , "catalogs:"
            , "  # stored on disk"
            , "  pre:"
            , "    path: " <> Text.pack (envRoot env)
            ]
      writeSubs env original
      old <- readSubsText env
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      new <- readSubsText env
      new `shouldSatisfy` Text.isPrefixOf old
      new `shouldSatisfy` Text.isInfixOf "tools:"
      new `shouldSatisfy` Text.isInfixOf (urlOf repo)
      map subscriptionName <$> subsOf env `shouldReturn` ["pre", "tools"]

    it "creates the subscriptions file when it doesn't exist" $ withEnv $ \env -> do
      -- SPEC GAP: reading a missing file creates the default one with
      -- "official" first, and add then goes on from there.
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      result <- addUrl env repo
      fmap subscriptionName result `shouldBe` Right "tools"
      map subscriptionName <$> subsOf env `shouldReturn` ["official", "tools"]

    it "rewrites the whole file for flow style, keeping every catalog" $ withEnv $ \env -> do
      dir <- mkPlainCatalog env "pre" (catalogYaml Nothing "v1")
      writeSubs env ["format: 1", "catalogs: {pre: {path: " <> Text.pack dir <> "}}"]
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      subs <- subsOf env
      subs `shouldBe` [Subscription "pre" (LocalPath dir), Subscription "tools" (GitUrl (urlOf repo) Nothing)]

    it "adds after a catalogs key that isn't the last in the file by keeping every catalog" $ withEnv $ \env -> do
      dir <- mkPlainCatalog env "pre" (catalogYaml Nothing "v1")
      writeSubs env ["catalogs:", "  pre:", "    path: " <> Text.pack dir, "format: 1"]
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      map subscriptionName <$> subsOf env `shouldReturn` ["pre", "tools"]

removeSpec :: Spec
removeSpec = describe "removeCatalog" $ do
  it "cleans the subscriptions file, the state file, and the cache" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (a, _) <- mkRepo env "aaa" (catalogYaml Nothing "a")
    (b, commitB) <- mkRepo env "bbb" (catalogYaml Nothing "b")
    _ <- addUrl env a
    _ <- addUrl env b
    removeCatalog (envDirs env) "aaa" `shouldReturn` Right ()
    map subscriptionName <$> subsOf env `shouldReturn` ["bbb"]
    readState (envDirs env) `shouldReturn` Map.fromList [("bbb", commitB)]
    doesDirectoryExist (cachedFile env "aaa" "") `shouldReturn` False
    doesFileExist (cachedFile env "bbb" "catalog.yaml") `shouldReturn` True

  it "reports UnknownCatalog, changing nothing" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (a, _) <- mkRepo env "aaa" (catalogYaml Nothing "a")
    _ <- addUrl env a
    result <- unchanged env (removeCatalog (envDirs env) "nope")
    result `shouldBe` Left (UnknownCatalog "nope")

  it "keeps the file when the last catalog goes, and it stays empty" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (a, _) <- mkRepo env "aaa" (catalogYaml Nothing "a")
    _ <- addUrl env a
    removeCatalog (envDirs env) "aaa" `shouldReturn` Right ()
    doesFileExist (dirsSubscriptions (envDirs env)) `shouldReturn` True
    subsOf env `shouldReturn` []
    readState (envDirs env) `shouldReturn` Map.empty
    -- removing "official" doesn't bring it back on the next read
    subsOf env `shouldReturn` []

  it "removes the default catalog and leaves it removed" $ withEnv $ \env -> do
    -- SPEC GAP: "official" has no state or cache here, so removing it must
    -- not fail on their absence.
    writeSubs env ["format: 1", "catalogs:", "  official:", "    url: https://github.com/gxmas/pantry-catalog", "    ref: main"]
    removeCatalog (envDirs env) "official" `shouldReturn` Right ()
    subsOf env `shouldReturn` []

  it "removes a path catalog and leaves other state alone" $ withEnv $ \env -> do
    dir <- mkPlainCatalog env "mine" (catalogYaml Nothing "v1")
    writeSubs env (subsHeader <> pathEntry "mine" dir)
    (a, commitA) <- mkRepo env "aaa" (catalogYaml Nothing "a")
    _ <- addUrl env a
    removeCatalog (envDirs env) "mine" `shouldReturn` Right ()
    map subscriptionName <$> subsOf env `shouldReturn` ["aaa"]
    readState (envDirs env) `shouldReturn` Map.fromList [("aaa", commitA)]
    -- the catalog directory itself is the user's, and stays
    doesFileExist (dir </> "catalog.yaml") `shouldReturn` True

  it "keeps comments and the other catalogs' lines" $ withEnv $ \env -> do
    dirA <- mkPlainCatalog env "aaa" (catalogYaml Nothing "a")
    dirB <- mkPlainCatalog env "bbb" (catalogYaml Nothing "b")
    dirC <- mkPlainCatalog env "ccc" (catalogYaml Nothing "c")
    writeSubs
      env
      ( [ "# top comment"
        , "format: 1"
        , "catalogs:"
        ]
          <> pathEntry "aaa" dirA
          <> pathEntry "bbb" dirB
          <> ["  # about ccc"]
          <> pathEntry "ccc" dirC
          <> ["# trailing comment"]
      )
    removeCatalog (envDirs env) "bbb" `shouldReturn` Right ()
    text <- readSubsText env
    text `shouldSatisfy` Text.isInfixOf "# top comment"
    text `shouldSatisfy` Text.isInfixOf "# about ccc"
    text `shouldSatisfy` Text.isInfixOf "# trailing comment"
    text `shouldSatisfy` (not . Text.isInfixOf (Text.pack dirB))
    map subscriptionName <$> subsOf env `shouldReturn` ["aaa", "ccc"]

  it "reports SubscriptionsProblems when the file is broken, changing nothing" $ withEnv $ \env -> do
    writeSubs env ["format: 1", "catalogs:", "  a:", "    url: https://example.com/a", "    path: /x"]
    result <- unchanged env (removeCatalog (envDirs env) "a")
    result `shouldSatisfy` leftWith isSubsProblems

  it "works for a catalog that was never fetched" $ withEnv $ \env -> do
    (a, _) <- mkRepo env "aaa" (catalogYaml Nothing "a")
    writeSubs env (subsHeader <> urlEntry "aaa" a Nothing <> urlEntry "zzz" a Nothing)
    removeCatalog (envDirs env) "aaa" `shouldReturn` Right ()
    map subscriptionName <$> subsOf env `shouldReturn` ["zzz"]

updateSpec :: Spec
updateSpec = describe "updateCatalogs" $ do
  it "reports Updated after a new commit, recording it and refreshing the cache" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, old) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    new <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "v2")]
    new `shouldNotBe` old
    updateCatalogs (envDirs env) [] `shouldReturn` Right [Updated "tools" (Just old) new]
    readState (envDirs env) `shouldReturn` Map.fromList [("tools", new)]
    readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` Text.isInfixOf "v2")

  it "reports Unchanged when there is no new commit" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    updateCatalogs (envDirs env) ["tools"] `shouldReturn` Right [Unchanged "tools" commit]
    readState (envDirs env) `shouldReturn` Map.fromList [("tools", commit)]

  it "reports Unchanged on a second update right after an Updated one" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    new <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "v2")]
    _ <- updateCatalogs (envDirs env) []
    updateCatalogs (envDirs env) [] `shouldReturn` Right [Unchanged "tools" new]

  it "keeps the old commit when the new commit fails validation" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, old) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    _ <- commitFiles repo [("catalog.yaml", invalidYaml)]
    stateBefore <- ByteString.readFile (dirsState (envDirs env))
    result <- updateCatalogs (envDirs env) []
    case result of
      Right [Kept "tools" (Just recorded) problems] -> do
        recorded `shouldBe` old
        problems `shouldSatisfy` (not . null)
      other -> expectationFailure ("expected one Kept, got " <> show other)
    ByteString.readFile (dirsState (envDirs env)) `shouldReturn` stateBefore
    readState (envDirs env) `shouldReturn` Map.fromList [("tools", old)]
    readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` Text.isInfixOf "v1")
    readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` (not . Text.isInfixOf "bogus"))

  it "recovers with Updated once the catalog is fixed after a Kept" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, old) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    _ <- commitFiles repo [("catalog.yaml", invalidYaml)]
    _ <- updateCatalogs (envDirs env) []
    fixed <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "v3")]
    updateCatalogs (envDirs env) [] `shouldReturn` Right [Updated "tools" (Just old) fixed]

  it "reports Local for a path catalog and touches nothing" $ withEnv $ \env -> do
    dir <- mkPlainCatalog env "mine" (catalogYaml Nothing "v1")
    writeSubs env (subsHeader <> pathEntry "mine" dir)
    result <- unchanged env (updateCatalogs (envDirs env) ["mine"])
    result `shouldBe` Right [Local "mine"]

  it "reports Updated with Nothing for a catalog never fetched" $ withEnv $ \env -> do
    (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    writeSubs env (subsHeader <> urlEntry "tools" repo Nothing)
    updateCatalogs (envDirs env) [] `shouldReturn` Right [Updated "tools" Nothing commit]
    readState (envDirs env) `shouldReturn` Map.fromList [("tools", commit)]
    doesFileExist (cachedFile env "tools" "catalog.yaml") `shouldReturn` True

  it "clones again when the cache is gone but a commit is recorded" $ withEnv $ \env -> do
    -- SPEC GAP: the docs say Pantry clones again; the result is assumed to
    -- be Unchanged, since the recorded commit is still the latest.
    writeSubs env subsHeader'
    (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    removePathForcibly (dirsCache (envDirs env))
    updateCatalogs (envDirs env) ["tools"] `shouldReturn` Right [Unchanged "tools" commit]
    doesFileExist (cachedFile env "tools" "catalog.yaml") `shouldReturn` True

  it "follows the ref, ignoring commits on other branches" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "main-v")
    void (git repo ["checkout", "-q", "-b", "dev"])
    devCommit <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "dev-v1")]
    void (git repo ["checkout", "-q", "main"])
    _ <- addCatalog (envDirs env) (AddRequest (urlOf repo) Nothing (Just "dev"))
    _ <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "main-v2")]
    updateCatalogs (envDirs env) [] `shouldReturn` Right [Unchanged "tools" devCommit]
    void (git repo ["checkout", "-q", "dev"])
    newDev <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "dev-v2")]
    updateCatalogs (envDirs env) [] `shouldReturn` Right [Updated "tools" (Just devCommit) newDev]

  it "rejects an unknown name before fetching anything" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, old) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    _ <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "v2")]
    result <- unchanged env (updateCatalogs (envDirs env) ["tools", "nope"])
    result `shouldBe` Left (UnknownCatalog "nope")
    readState (envDirs env) `shouldReturn` Map.fromList [("tools", old)]

  it "rejects an unknown name even for a never-fetched subscriptions file entry" $ withEnv $ \env -> do
    (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    writeSubs env (subsHeader <> urlEntry "tools" repo Nothing)
    result <- unchanged env (updateCatalogs (envDirs env) ["missing-one"])
    result `shouldBe` Left (UnknownCatalog "missing-one")

  it "updates only the named catalogs" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (a, oldA) <- mkRepo env "aaa" (catalogYaml Nothing "a1")
    (b, oldB) <- mkRepo env "bbb" (catalogYaml Nothing "b1")
    _ <- addUrl env a
    _ <- addUrl env b
    _ <- commitFiles a [("catalog.yaml", catalogYaml Nothing "a2")]
    newB <- commitFiles b [("catalog.yaml", catalogYaml Nothing "b2")]
    updateCatalogs (envDirs env) ["bbb"] `shouldReturn` Right [Updated "bbb" (Just oldB) newB]
    readState (envDirs env) `shouldReturn` Map.fromList [("aaa", oldA), ("bbb", newB)]

  it "updates every catalog in name order when the list is empty" $ withEnv $ \env -> do
    repos <- mapM (\n -> (,) n <$> mkRepo env n (catalogYaml Nothing "v1")) ["zeta", "alpha", "mid"]
    writeSubs env (subsHeader <> concat [urlEntry (Text.pack n) r Nothing | (n, (r, _)) <- repos])
    result <- updateCatalogs (envDirs env) []
    fmap (map resultName) result `shouldBe` Right ["alpha", "mid", "zeta"]
    Map.keys <$> readState (envDirs env) `shouldReturn` ["alpha", "mid", "zeta"]

  it "reports a failed fetch as UpdateFailed and still updates the others" $ withEnv $ \env -> do
    (a, _) <- mkRepo env "aaa" (catalogYaml Nothing "a")
    (b, commitB) <- mkRepo env "bbb" (catalogYaml Nothing "b")
    writeSubs env (subsHeader <> urlEntry "aaa" a Nothing <> urlEntry "bbb" b Nothing)
    removePathForcibly a
    result <- updateCatalogs (envDirs env) []
    case result of
      Right [UpdateFailed "aaa" err, Updated "bbb" Nothing commit] -> do
        err `shouldSatisfy` isGitFailed
        commit `shouldBe` commitB
      other -> expectationFailure ("unexpected result " <> show other)
    readState (envDirs env) `shouldReturn` Map.fromList [("bbb", commitB)]

  it "keeps the recorded commit when a later fetch fails" $ withEnv $ \env -> do
    writeSubs env subsHeader'
    (repo, old) <- mkRepo env "tools" (catalogYaml Nothing "v1")
    _ <- addUrl env repo
    removePathForcibly repo
    result <- updateCatalogs (envDirs env) []
    fmap (map resultName) result `shouldBe` Right ["tools"]
    fmap (map isFailure) result `shouldBe` Right [True]
    readState (envDirs env) `shouldReturn` Map.fromList [("tools", old)]

  it "reports SubscriptionsProblems when the file is broken, before fetching" $ withEnv $ \env -> do
    writeSubs env ["format: 3", "catalogs: {}"]
    result <- unchanged env (updateCatalogs (envDirs env) [])
    result `shouldSatisfy` leftWith isSubsProblems

  it "returns no results when no catalog has a url and the list is empty" $ withEnv $ \env -> do
    -- SPEC GAP: "updates every catalog that has a url" suggests path
    -- catalogs are skipped when no names are given. The result type has
    -- Local, so reporting Local for them would also be defensible.
    dir <- mkPlainCatalog env "mine" (catalogYaml Nothing "v1")
    writeSubs env (subsHeader <> pathEntry "mine" dir)
    result <- updateCatalogs (envDirs env) []
    result `shouldSatisfy` (`elem` [Right [], Right [Local "mine"]])
  where
    isFailure = \case UpdateFailed _ _ -> True; _ -> False

stateSpec :: Spec
stateSpec = do
  describe "readState" $ do
    it "is empty when there is no state file" $ withEnv $ \env ->
      readState (envDirs env) `shouldReturn` Map.empty

    it "reads the documented state file format" $ withEnv $ \env -> do
      let path = dirsState (envDirs env)
          commit = "3f9c2a7d0b1e4f5a6c8d9e0f1a2b3c4d5e6f7a8b"
      createDirectoryIfMissing True (envRoot env </> "state" </> "pantry")
      writeUtf8
        path
        ( Text.unlines
            [ "format: 1"
            , "catalogs:"
            , "  official:"
            , "    commit: " <> commit
            , "  other:"
            , "    commit: 0000000000000000000000000000000000000001"
            ]
        )
      state <- readState (envDirs env)
      state
        `shouldBe` Map.fromList
          [ ("official", commit)
          , ("other", "0000000000000000000000000000000000000001")
          ]

    it "writes the state file in the documented shape" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      text <- readUtf8 (dirsState (envDirs env))
      text `shouldSatisfy` Text.isInfixOf "format: 1"
      text `shouldSatisfy` Text.isInfixOf "tools:"
      text `shouldSatisfy` Text.isInfixOf ("commit: " <> commit)

    it "records only url catalogs" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      dir <- mkPlainCatalog env "mine" (catalogYaml Nothing "v1")
      (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addCatalog (envDirs env) (AddRequest (Text.pack dir) Nothing Nothing)
      _ <- addUrl env repo
      state <- readState (envDirs env) :: IO (Map Text Text)
      state `shouldBe` Map.fromList [("tools", commit)]

  describe "defaultDirs" $
    it "uses the XDG locations" $ do
      withXdg $ \config state cache -> do
        dirs <- defaultDirs
        dirs
          `shouldBe` Dirs
            { dirsSubscriptions = config </> "pantry" </> "catalogs.yaml"
            , dirsState = state </> "pantry" </> "catalogs.yaml"
            , dirsCache = cache </> "pantry" </> "catalogs"
            }

-- | A subscriptions file with no catalogs, used by most tests.
subsHeader' :: [Text]
subsHeader' = ["format: 1", "catalogs: {}"]

-- | Point the three XDG variables at scratch paths for the action, and put
-- them back afterwards.
withXdg :: (FilePath -> FilePath -> FilePath -> IO a) -> IO a
withXdg action = withEnv $ \env -> do
  let root = envRoot env
      names = ["XDG_CONFIG_HOME", "XDG_STATE_HOME", "XDG_CACHE_HOME"]
  saved <- mapM lookupEnv names
  let restore = forM_ (zip names saved) $ \(n, v) -> maybe (unsetEnv n) (setEnv n) v
  bracket
    ( do
        setEnv "XDG_CONFIG_HOME" (root </> "xc")
        setEnv "XDG_STATE_HOME" (root </> "xs")
        setEnv "XDG_CACHE_HOME" (root </> "xk")
    )
    (const restore)
    (\_ -> action (root </> "xc") (root </> "xs") (root </> "xk"))

-- ---------------------------------------------------------------------
-- The url and ref a commit was fetched from

fetchedSpec :: Spec
fetchedSpec = describe "the url and ref recorded with each commit" $ do
  describe "readFetched" $ do
    it "records the url for a catalog without a ref" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      readFetched (envDirs env)
        `shouldReturn` Map.fromList [("tools", Fetched commit (Just (urlOf repo)) Nothing)]

    it "records the url and the ref" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      void (git repo ["checkout", "-q", "-b", "dev"])
      devCommit <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "dev")]
      _ <- addCatalog (envDirs env) (AddRequest (urlOf repo) Nothing (Just "dev"))
      readFetched (envDirs env)
        `shouldReturn` Map.fromList [("tools", Fetched devCommit (Just (urlOf repo)) (Just "dev"))]

    it "writes url and, only when there is one, ref in the file" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      text <- readUtf8 (dirsState (envDirs env))
      text `shouldSatisfy` Text.isInfixOf "url:"
      text `shouldSatisfy` Text.isInfixOf (urlOf repo)
      text `shouldSatisfy` (not . Text.isInfixOf "ref:")

    it "reads a state file written with only a commit, leaving url and ref out" $ withEnv $ \env -> do
      createDirectoryIfMissing True (envRoot env </> "state" </> "pantry")
      writeUtf8
        (dirsState (envDirs env))
        "format: 1\ncatalogs:\n  official:\n    commit: 3f9c2a7d0b1e4f5a6c8d9e0f1a2b3c4d5e6f7a8b\n"
      readFetched (envDirs env)
        `shouldReturn` Map.fromList
          [("official", Fetched "3f9c2a7d0b1e4f5a6c8d9e0f1a2b3c4d5e6f7a8b" Nothing Nothing)]

    it "keeps the url and ref after an update that moves the commit" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      new <- commitFiles repo [("catalog.yaml", catalogYaml Nothing "v2")]
      _ <- updateCatalogs (envDirs env) []
      readFetched (envDirs env)
        `shouldReturn` Map.fromList [("tools", Fetched new (Just (urlOf repo)) Nothing)]

  describe "fetchedFor" $ do
    let sub url ref = Subscription "tools" (GitUrl url ref)
        state url ref = Map.fromList [("tools", Fetched "abc123" url ref)]
    it "returns the commit when url and ref both match" $ do
      fetchedFor (state (Just "https://h/r") (Just "main")) (sub "https://h/r" (Just "main"))
        `shouldBe` Just "abc123"
      fetchedFor (state (Just "https://h/r") Nothing) (sub "https://h/r" Nothing)
        `shouldBe` Just "abc123"

    it "returns Nothing when the url differs" $
      fetchedFor (state (Just "https://h/r") Nothing) (sub "https://h/other" Nothing)
        `shouldBe` Nothing

    it "returns Nothing when the ref differs" $ do
      fetchedFor (state (Just "https://h/r") (Just "main")) (sub "https://h/r" (Just "dev"))
        `shouldBe` Nothing
      fetchedFor (state (Just "https://h/r") (Just "main")) (sub "https://h/r" Nothing)
        `shouldBe` Nothing
      fetchedFor (state (Just "https://h/r") Nothing) (sub "https://h/r" (Just "main"))
        `shouldBe` Nothing

    it "returns Nothing when the state entry has no url" $ do
      fetchedFor (state Nothing Nothing) (sub "https://h/r" Nothing) `shouldBe` Nothing
      fetchedFor (state Nothing (Just "main")) (sub "https://h/r" (Just "main")) `shouldBe` Nothing

    it "returns Nothing for a catalog that isn't in the state" $
      fetchedFor Map.empty (sub "https://h/r" Nothing) `shouldBe` Nothing

    it "returns Nothing for a path catalog" $
      fetchedFor (state (Just "/some/dir") Nothing) (Subscription "tools" (LocalPath "/some/dir"))
        `shouldBe` Nothing

  describe "editing a catalog's url" $ do
    it "makes loadEntries report NotFetched, then update fetches from the new url" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo1, _) <- mkRepo env "one" (catalogYaml (Just "tools") "from-one")
      _ <- addCatalog (envDirs env) (AddRequest (urlOf repo1) (Just "tools") Nothing)
      (repo2, commit2) <- mkRepo env "two" (catalogYaml (Just "tools") "from-two")
      writeSubs env (subsHeader <> urlEntry "tools" repo2 Nothing)
      loadEntries (envDirs env) >>= \case
        Right (_, skipped) -> skipped `shouldBe` [NotFetched "tools"]
        Left err -> expectationFailure ("unexpected " <> show err)
      updateCatalogs (envDirs env) ["tools"] >>= \case
        Right [Updated "tools" _ new] -> new `shouldBe` commit2
        other -> expectationFailure ("unexpected " <> show other)
      readFetched (envDirs env)
        `shouldReturn` Map.fromList [("tools", Fetched commit2 (Just (urlOf repo2)) Nothing)]
      readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` Text.isInfixOf "from-two")
      loadEntries (envDirs env) >>= \case
        Right (_, skipped) -> skipped `shouldBe` []
        Left err -> expectationFailure ("unexpected " <> show err)

    it "makes loadEntries report NotFetched when only the ref changed" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      void (git repo ["branch", "dev"])
      _ <- addUrl env repo
      writeSubs env (subsHeader <> urlEntry "tools" repo (Just "dev"))
      loadEntries (envDirs env) >>= \case
        Right (_, skipped) -> skipped `shouldBe` [NotFetched "tools"]
        Left err -> expectationFailure ("unexpected " <> show err)
      _ <- updateCatalogs (envDirs env) []
      fmap (fmap fetchedRef) (readFetched (envDirs env))
        `shouldReturn` Map.fromList [("tools", Just "dev")]

  describe "an old state file with only a commit" $
    it "gets its url written on the next update, even when the commit didn't change" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, commit) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      writeUtf8
        (dirsState (envDirs env))
        ("format: 1\ncatalogs:\n  tools:\n    commit: " <> commit <> "\n")
      -- Without a url, the catalog counts as not fetched.
      loadEntries (envDirs env) >>= \case
        Right (_, skipped) -> skipped `shouldBe` [NotFetched "tools"]
        Left err -> expectationFailure ("unexpected " <> show err)
      updateCatalogs (envDirs env) [] `shouldReturn` Right [Unchanged "tools" commit]
      readFetched (envDirs env)
        `shouldReturn` Map.fromList [("tools", Fetched commit (Just (urlOf repo)) Nothing)]
      loadEntries (envDirs env) >>= \case
        Right (_, skipped) -> skipped `shouldBe` []
        Left err -> expectationFailure ("unexpected " <> show err)

  describe "a bad latest commit" $ do
    it "with the cache folder deleted, fetches the recorded commit again and keeps it" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (repo, old) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env repo
      _ <- commitFiles repo [("catalog.yaml", invalidYaml)]
      removePathForcibly (dirsCache (envDirs env))
      stateBefore <- ByteString.readFile (dirsState (envDirs env))
      updateCatalogs (envDirs env) [] >>= \case
        Right [Kept "tools" (Just recorded) problems] -> do
          recorded `shouldBe` old
          problems `shouldSatisfy` (not . null)
        other -> expectationFailure ("unexpected " <> show other)
      ByteString.readFile (dirsState (envDirs env)) `shouldReturn` stateBefore
      readUtf8 (cachedFile env "tools" "catalog.yaml") >>= (`shouldSatisfy` Text.isInfixOf "v1")
      -- list and show read the old commit again.
      loadEntries (envDirs env) >>= \case
        Right (_, skipped) -> skipped `shouldBe` []
        Left err -> expectationFailure ("unexpected " <> show err)

    it "with no recorded commit, deletes the cache folder and records nothing" $ withEnv $ \env -> do
      (repo, _) <- mkRepo env "tools" invalidYaml
      writeSubs env (subsHeader <> urlEntry "tools" repo Nothing)
      updateCatalogs (envDirs env) [] >>= \case
        Right [Kept "tools" Nothing problems] -> problems `shouldSatisfy` (not . null)
        other -> expectationFailure ("unexpected " <> show other)
      doesDirectoryExist (cachedFile env "tools" "") `shouldReturn` False
      readFetched (envDirs env) `shouldReturn` Map.empty

    it "when the recorded commit can't be fetched back, deletes the cache folder and the record" $ withEnv $ \env -> do
      writeSubs env subsHeader'
      (other, otherCommit) <- mkRepo env "other" (catalogYaml Nothing "other")
      (repo, _) <- mkRepo env "tools" (catalogYaml Nothing "v1")
      _ <- addUrl env other
      _ <- addUrl env repo
      -- Replace the history, so the recorded commit is gone from the repo.
      void (git repo ["checkout", "-q", "--orphan", "fresh"])
      _ <- commitFiles repo [("catalog.yaml", invalidYaml)]
      void (git repo ["branch", "-q", "-D", "main"])
      void (git repo ["branch", "-q", "-m", "main"])
      void (git repo ["reflog", "expire", "--expire=now", "--all"])
      void (git repo ["gc", "-q", "--prune=now"])
      removePathForcibly (cachedFile env "tools" "")
      updateCatalogs (envDirs env) ["tools"] >>= \case
        Right [Kept "tools" Nothing problems] -> problems `shouldSatisfy` (not . null)
        other' -> expectationFailure ("unexpected " <> show other')
      doesDirectoryExist (cachedFile env "tools" "") `shouldReturn` False
      -- Nothing is recorded for that catalog; the others are untouched.
      readFetched (envDirs env)
        `shouldReturn` Map.fromList [("other", Fetched otherCommit (Just (urlOf other)) Nothing)]
