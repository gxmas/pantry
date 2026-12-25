-- | Adding, removing, and updating the catalogs a user follows. See
-- docs/subscriptions.md.
module Pantry.Catalogs
  ( -- * Where things live
    Dirs (..)
  , defaultDirs

    -- * Operations
  , AddRequest (..)
  , addCatalog
  , removeCatalog
  , UpdateResult (..)
  , updateCatalogs
  , readState

    -- * Errors
  , CatalogError (..)
  ) where

import Control.Exception (SomeException, throwIO, try)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (nub, sort, stripPrefix)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.YAML qualified as Y
import Pantry.Catalog (Catalog (..), parseCatalog)
import Pantry.Diagnostic (Diagnostic (..))
import Pantry.Git qualified as Git
import Pantry.Subscriptions
import Pantry.Validate (validateDir)
import Pantry.Yaml (Located (..), decodeDocument, isGitUrl, isSafeName, nodePos, optional, problem, quoted, required, runDecode, text, withFields, withFormat)
import System.Directory
import System.FilePath (addTrailingPathSeparator, dropTrailingPathSeparator, takeDirectory, takeFileName, (</>))

-- | The three places Pantry keeps catalog data. Tests point these at a
-- scratch directory.
data Dirs = Dirs
  { dirsSubscriptions :: FilePath
  -- ^ The subscriptions file.
  , dirsState :: FilePath
  -- ^ The state file, recording the commit fetched per catalog.
  , dirsCache :: FilePath
  -- ^ The directory holding one fetched copy per catalog, at
  -- @dirsCache </> name@.
  }
  deriving stock (Eq, Show)

-- | The XDG locations: @$XDG_CONFIG_HOME/pantry/catalogs.yaml@,
-- @$XDG_STATE_HOME/pantry/catalogs.yaml@, and
-- @$XDG_CACHE_HOME/pantry/catalogs@.
defaultDirs :: IO Dirs
defaultDirs = defaultDirsImpl

-- | What @pantry catalog add@ was given.
data AddRequest = AddRequest
  { addLocation :: Text
  -- ^ A URL (anything containing @://@) or a directory.
  , addName :: Maybe Text
  -- ^ @--name@.
  , addRef :: Maybe Text
  -- ^ @--ref@. Not allowed with a directory.
  }
  deriving stock (Eq, Show)

data CatalogError
  = -- | The subscriptions file has problems, so nothing was changed.
    SubscriptionsProblems [Diagnostic]
  | -- | The catalog being added fails 'Pantry.Validate.validateDir'.
    CatalogProblems [Diagnostic]
  | -- | Another catalog already has this name.
    NameTaken Text
  | -- | The name, from @--name@, the catalog, or the location, isn't
    -- lowercase letters, digits, and hyphens, starting with a letter or
    -- digit.
    InvalidName Text
  | -- | No catalog has this name.
    UnknownCatalog Text
  | -- | The location isn't a valid git URL, or @--ref@ came with a
    -- directory. Holds a message.
    InvalidLocation Text
  | -- | The @git@ program isn't installed.
    GitMissing
  | -- | A git command failed. Holds what git printed.
    GitFailed Text
  deriving stock (Eq, Show)

-- | Check and add a catalog. On success, the subscriptions file has the
-- new catalog, and for a URL the state file has the fetched commit and
-- the cache has the copy. On failure, nothing changed.
addCatalog :: Dirs -> AddRequest -> IO (Either CatalogError Subscription)
addCatalog = addCatalogImpl

-- | Remove a catalog from the subscriptions file, the state file, and the
-- cache.
removeCatalog :: Dirs -> Text -> IO (Either CatalogError ())
removeCatalog = removeCatalogImpl

-- | What happened to one catalog during an update.
data UpdateResult
  = -- | Moved from the first commit to the second. The first is
    -- 'Nothing' when nothing had been fetched before.
    Updated Text (Maybe Text) Text
  | -- | Already at the latest commit.
    Unchanged Text Text
  | -- | The latest commit has problems. Kept the recorded commit, if any.
    Kept Text (Maybe Text) [Diagnostic]
  | -- | A catalog with a @path@, which has nothing to fetch.
    Local Text
  | -- | Fetching failed.
    UpdateFailed Text CatalogError
  deriving stock (Eq, Show)

-- | Update the named catalogs, or every catalog when the list is empty,
-- in name order. 'Left' when the subscriptions file has problems or a
-- name is unknown, before anything is fetched.
updateCatalogs :: Dirs -> [Text] -> IO (Either CatalogError [UpdateResult])
updateCatalogs = updateCatalogsImpl

-- | The commit recorded for each fetched catalog. Empty when the state
-- file doesn't exist.
readState :: Dirs -> IO (Map Text Text)
readState = readStateImpl

-- Implementation ----------------------------------------------------------

defaultDirsImpl :: IO Dirs
defaultDirsImpl =
  Dirs
    <$> subscriptionsFile
    <*> ((</> "catalogs.yaml") <$> getXdgDirectory XdgState "pantry")
    <*> ((</> "catalogs") <$> getXdgDirectory XdgCache "pantry")

addCatalogImpl :: Dirs -> AddRequest -> IO (Either CatalogError Subscription)
addCatalogImpl dirs req = runE $ do
  loc <- resolveLocation req
  subs <- E (loadSubscriptions dirs)
  let names = map subscriptionName subs
  -- A bad or taken --name fails before anything is fetched.
  mapM_ (checkName names) (addName req)
  case loc of
    LocalPath dir -> do
      checkCatalog dir
      name <- pickName names dir (Text.pack (takeFileName dir))
      let sub = Subscription name loc
      E (Right <$> saveSubscriptions dirs subs (Just sub) Nothing)
      pure sub
    GitUrl url ref -> do
      liftIO_ (createDirectoryIfMissing True (dirsCache dirs))
      tmp <- liftIO_ (freshDir (dirsCache dirs) ".add")
      let cleanup = removePathForcibly tmp
      flip onLeft cleanup $ do
        E (gitResult <$> Git.clone url ref tmp)
        commit <- E (gitResult <$> Git.revParse tmp "HEAD")
        checkCatalogAs url tmp
        name <- pickName names tmp (lastPart url)
        let sub = Subscription name loc
            dest = dirsCache dirs </> Text.unpack name
        liftIO_ $ do
          removePathForcibly dest
          renameDirectory tmp dest
          modifyState dirs (Map.insert name commit)
        E (Right <$> saveSubscriptions dirs subs (Just sub) Nothing)
        pure sub
  where
    pickName names dir fallback = do
      own <- liftIO_ (catalogOwnName dir)
      let name = fromMaybe fallback (addName req <|> own)
      checkName names name
      pure name

removeCatalogImpl :: Dirs -> Text -> IO (Either CatalogError ())
removeCatalogImpl dirs name = runE $ do
  subs <- E (loadSubscriptions dirs)
  unless (name `elem` map subscriptionName subs) (E (pure (Left (UnknownCatalog name))))
  liftIO_ $ do
    saveSubscriptions dirs subs Nothing (Just name)
    modifyState dirs (Map.delete name)
    removePathForcibly (dirsCache dirs </> Text.unpack name)

updateCatalogsImpl :: Dirs -> [Text] -> IO (Either CatalogError [UpdateResult])
updateCatalogsImpl dirs requested = runE $ do
  subs <- E (loadSubscriptions dirs)
  let known = Map.fromList [(subscriptionName s, s) | s <- subs]
  targets <- case requested of
    [] -> pure subs
    _ -> case filter (`Map.notMember` known) requested of
      unknown : _ -> E (pure (Left (UnknownCatalog unknown)))
      [] -> pure [known Map.! n | n <- sort (nub requested)]
  liftIO_ (mapM (updateOne dirs) targets)

updateOne :: Dirs -> Subscription -> IO UpdateResult
updateOne dirs (Subscription name loc) = case loc of
  LocalPath _ -> pure (Local name)
  GitUrl url ref -> do
    old <- Map.lookup name <$> readStateImpl dirs
    let dest = dirsCache dirs </> Text.unpack name
    isRepo <- doesPathExist (dest </> ".git")
    result <- runE $
      if isRepo
        then do
          new <- E (gitResult <$> Git.fetch dest url ref)
          current <- liftIO_ (either (const Nothing) Just <$> Git.revParse dest "HEAD")
          if Just new == old && current == old
            then pure (Unchanged name new)
            else do
              E (gitResult <$> Git.checkout dest new)
              problems <- liftIO_ (validateAs url dest)
              if null problems
                then accept old new
                else do
                  -- Go back to the commit that passed, when there is one.
                  liftIO_ $ case old of
                    Just c -> Git.checkout dest c >>= either (const (removePathForcibly dest)) pure
                    Nothing -> removePathForcibly dest
                  pure (Kept name old problems)
        else do
          liftIO_ (createDirectoryIfMissing True (dirsCache dirs))
          tmp <- liftIO_ (freshDir (dirsCache dirs) ".update")
          flip onLeft (removePathForcibly tmp) $ do
            E (gitResult <$> Git.clone url ref tmp)
            new <- E (gitResult <$> Git.revParse tmp "HEAD")
            problems <- liftIO_ (validateAs url tmp)
            if null problems
              then do
                liftIO_ (removePathForcibly dest >> renameDirectory tmp dest)
                if Just new == old then pure (Unchanged name new) else accept old new
              else do
                liftIO_ (removePathForcibly tmp)
                pure (Kept name old problems)
    pure (either (UpdateFailed name) id result)
  where
    accept old new = do
      liftIO_ (modifyState dirs (Map.insert name new))
      pure (Updated name old new)

readStateImpl :: Dirs -> IO (Map Text Text)
readStateImpl dirs = do
  exists <- doesFileExist (dirsState dirs)
  if not exists
    then pure Map.empty
    else do
      bytes <- readStrict (dirsState dirs)
      -- Pantry writes this file. When it can't be read, treat it as
      -- nothing fetched, and the next update writes it again.
      pure . either (const Map.empty) id $
        either (Left . map snd) Right (decodeDocument "state file" bytes) >>= either (Left . map snd) Right . runDecode . stateDoc
  where
    stateDoc root =
      withFields "state file" ["format", "catalogs"] root $ \fs ->
        withFormat fs (fromMaybe Map.empty <$> optional "catalogs" entries fs)
    entries key = \case
      Y.Mapping _ _ m ->
        Map.fromList <$> traverse entry (Map.toList m)
      node -> problem (nodePos node) (quoted key <> " must be a mapping")
    entry (k, v) =
      (,) <$> text "catalog name" k
        <*> withFields "catalog" ["commit"] v (required "commit" text)

-- Helpers ------------------------------------------------------------------

-- | Either over IO, written out to avoid a dependency on transformers.
newtype E a = E {runE :: IO (Either CatalogError a)}

instance Functor E where
  fmap f (E m) = E (fmap (fmap f) m)

instance Applicative E where
  pure = E . pure . Right
  E f <*> E x = E (f >>= either (pure . Left) (\g -> fmap g <$> x))

instance Monad E where
  E m >>= k = E (m >>= either (pure . Left) (runE . k))

liftIO_ :: IO a -> E a
liftIO_ = E . fmap Right

-- | Run the cleanup when the action fails.
onLeft :: E a -> IO () -> E a
onLeft (E m) cleanup = E $ do
  r <- try m
  case r of
    Left (e :: SomeException) -> cleanup >> throwIO e
    Right (Left err) -> cleanup >> pure (Left err)
    Right ok -> pure ok

(<|>) :: Maybe a -> Maybe a -> Maybe a
Just a <|> _ = Just a
Nothing <|> b = b

gitResult :: Either Git.GitError a -> Either CatalogError a
gitResult = \case
  Left Git.GitNotFound -> Left GitMissing
  Left (Git.GitError msg) -> Left (GitFailed msg)
  Right a -> Right a

resolveLocation :: AddRequest -> E Location
resolveLocation req
  | "://" `Text.isInfixOf` loc =
      if isGitUrl loc
        then pure (GitUrl loc (addRef req))
        else failWith ("not a full URL: " <> quoted loc <> "; write https://host/owner/repo, or file:///absolute/path")
  | Just _ <- addRef req = failWith "--ref isn't allowed with a directory"
  | otherwise = liftIO_ $ do
      home <- getHomeDirectory
      let raw = Text.unpack loc
          expanded = maybe raw (home </>) (Text.unpack <$> Text.stripPrefix "~/" loc)
      LocalPath . dropTrailingPathSeparator <$> makeAbsolute expanded
  where
    loc = addLocation req
    failWith = E . pure . Left . InvalidLocation

checkName :: [Text] -> Text -> E ()
checkName taken name
  | not (isSafeName name) = E (pure (Left (InvalidName name)))
  | name `elem` taken = E (pure (Left (NameTaken name)))
  | otherwise = pure ()

checkCatalog :: FilePath -> E ()
checkCatalog dir = do
  problems <- liftIO_ (validateDir dir)
  unless (null problems) (E (pure (Left (CatalogProblems problems))))

-- | Check a clone, reporting problems against the URL it came from, since
-- the clone's folder doesn't last.
checkCatalogAs :: Text -> FilePath -> E ()
checkCatalogAs url dir = do
  problems <- liftIO_ (validateAs url dir)
  unless (null problems) (E (pure (Left (CatalogProblems problems))))

validateAs :: Text -> FilePath -> IO [Diagnostic]
validateAs url dir = map relabel <$> validateDir dir
  where
    relabel d = case stripPrefix (addTrailingPathSeparator dir) (diagnosticFile d) of
      Just rest -> d {diagnosticFile = Text.unpack (Text.dropWhileEnd (== '/') url) </> rest}
      Nothing -> d

-- | The catalog's own @name@, if it sets one.
catalogOwnName :: FilePath -> IO (Maybe Text)
catalogOwnName dir = do
  bytes <- readStrict (dir </> "catalog.yaml")
  pure $ case parseCatalog bytes of
    Right c -> locValue <$> catalogName c
    Left _ -> Nothing

-- | The last part of a URL or directory, without a trailing @.git@.
lastPart :: Text -> Text
lastPart loc =
  let trimmed = Text.dropWhileEnd (== '/') loc
      base = Text.takeWhileEnd (/= '/') trimmed
   in fromMaybe base (Text.stripSuffix ".git" base)

loadSubscriptions :: Dirs -> IO (Either CatalogError [Subscription])
loadSubscriptions dirs = either (Left . SubscriptionsProblems) Right <$> readSubscriptions (dirsSubscriptions dirs)

-- | Write the subscriptions file with one catalog added or removed. Edits
-- only the lines that change when the result reads back as expected, and
-- rewrites the whole file otherwise.
saveSubscriptions :: Dirs -> [Subscription] -> Maybe Subscription -> Maybe Text -> IO ()
saveSubscriptions dirs subs added removed = do
  let path = dirsSubscriptions dirs
  home <- getHomeDirectory
  old <- Text.decodeUtf8Lenient <$> BS.readFile path
  let expected = filter ((/= removed) . Just . subscriptionName) subs <> maybe [] pure added
      sorted = sortSubs expected
      edited = case (added, removed) of
        (Just s, _) -> appendSubscription s old
        (_, Just n) | not (null expected) -> deleteSubscription n old
        _ -> Nothing
      readsBack t = parseSubscriptions path home (BL.fromStrict (Text.encodeUtf8 t)) == Right sorted
      new = case edited of
        Just t | readsBack t -> t
        _ -> renderSubscriptionsFile sorted
  writeAtomically path new
  where
    sortSubs = map snd . Map.toList . Map.fromList . map (\s -> (subscriptionName s, s))


modifyState :: Dirs -> (Map Text Text -> Map Text Text) -> IO ()
modifyState dirs f = do
  state <- f <$> readStateImpl dirs
  createDirectoryIfMissing True (takeDirectory (dirsState dirs))
  writeAtomically (dirsState dirs) (renderState state)

renderState :: Map Text Text -> Text
renderState m
  | Map.null m = "format: 1\ncatalogs: {}\n"
  | otherwise =
      Text.unlines ("format: 1" : "catalogs:" : concat [["  " <> n <> ":", "    commit: " <> c] | (n, c) <- Map.toList m])

-- | Write a file through a temporary file beside it, so a crash never
-- leaves half a file.
writeAtomically :: FilePath -> Text -> IO ()
writeAtomically path content = do
  let tmp = path <> ".tmp"
  Text.writeFile tmp content
  renameFile tmp path

-- | A new, empty directory inside the given one.
freshDir :: FilePath -> String -> IO FilePath
freshDir parent prefix = go (0 :: Int)
  where
    go n = do
      let dir = parent </> (prefix <> "-" <> show n)
      exists <- doesPathExist dir
      if exists then go (n + 1) else createDirectory dir >> pure dir

-- | Read a whole file and close it, so a later write to it never finds
-- it still open.
readStrict :: FilePath -> IO BL.ByteString
readStrict path = BL.fromStrict <$> BS.readFile path
