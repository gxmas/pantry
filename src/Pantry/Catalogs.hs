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
  , Fetched (..)
  , readFetched
  , fetchedFor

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
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.YAML qualified as Y
import Pantry.Catalog (Catalog (..), parseCatalog)
import Pantry.Diagnostic (Diagnostic (..), errorsOnly)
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
  | -- | 'Pantry.Validate.validateDir' finds errors in the catalog being
    -- added. Holds the errors only; warnings don't stop it.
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
readState dirs = Map.map fetchedCommit <$> readFetched dirs

-- | One catalog in the state file.
data Fetched = Fetched
  { fetchedCommit :: Text
  , fetchedUrl :: Maybe Text
  -- ^ The @url@ the commit came from. 'Nothing' in a state file written
  -- before Pantry recorded it, which counts as not matching any @url@.
  , fetchedRef :: Maybe Text
  -- ^ The @ref@, when the catalog has one.
  }
  deriving stock (Eq, Show)

-- | Everything recorded for each fetched catalog. Empty when the state
-- file doesn't exist.
readFetched :: Dirs -> IO (Map Text Fetched)
readFetched = readStateImpl

-- | The commit recorded for a catalog with a @url@, when it was fetched
-- from the @url@ and @ref@ the subscription has now. 'Nothing' for a
-- catalog with a @path@.
fetchedFor :: Map Text Fetched -> Subscription -> Maybe Text
fetchedFor state (Subscription name loc) = case loc of
  GitUrl url ref
    | Just f <- Map.lookup name state
    , fetchedUrl f == Just url
    , fetchedRef f == ref ->
        Just (fetchedCommit f)
  _ -> Nothing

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
      E (saveSubscriptions dirs (Just sub) Nothing)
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
        -- The file may have changed during the clone. Check the name
        -- against it again before replacing anything in the cache.
        current <- E (loadSubscriptions dirs)
        checkName (map subscriptionName current) name
        liftIO_ $ do
          removePathForcibly dest
          renameDirectory tmp dest
          modifyState dirs (Map.insert name (Fetched commit (Just url) ref))
        E (saveSubscriptions dirs (Just sub) Nothing)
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
  E (saveSubscriptions dirs Nothing (Just name))
  liftIO_ $ do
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
    recorded <- Map.lookup name <$> readStateImpl dirs
    let old = fetchedCommit <$> recorded
        this c = Fetched c (Just url) ref
        dest = dirsCache dirs </> Text.unpack name
        -- Nothing good is left: drop the copy and the recorded commit.
        forget = do
          removePathForcibly dest
          unless (isNothing recorded) (modifyState dirs (Map.delete name))
        -- A commit that didn't move is up to date, even when Pantry
        -- records its url or ref for the first time.
        accept new = do
          unless (recorded == Just (this new)) $
            liftIO_ (modifyState dirs (Map.insert name (this new)))
          pure (if old == Just new then Unchanged name new else Updated name old new)
    isRepo <- doesPathExist (dest </> ".git")
    result <- runE $
      if isRepo
        then do
          new <- E (gitResult <$> Git.fetch dest url ref)
          current <- liftIO_ (either (const Nothing) Just <$> Git.revParse dest "HEAD")
          if recorded == Just (this new) && current == Just new
            then pure (Unchanged name new)
            else do
              E (gitResult <$> Git.checkout dest new)
              problems <- liftIO_ (validateAs url dest)
              if null problems
                then accept new
                else do
                  -- Go back to the commit that passed, when there is one.
                  back <- liftIO_ $ case old of
                    Just c -> either (const False) (const True) <$> Git.checkout dest c
                    Nothing -> pure False
                  if back
                    then pure (Kept name old problems)
                    else liftIO_ forget >> pure (Kept name Nothing problems)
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
                accept new
              else do
                -- The copy was missing: fetch the recorded commit again,
                -- from where it came from.
                back <- liftIO_ $ case recorded of
                  Just f -> do
                    r <- Git.fetch tmp (fromMaybe url (fetchedUrl f)) (Just (fetchedCommit f))
                    case r of
                      Right c | c == fetchedCommit f -> either (const False) (const True) <$> Git.checkout tmp c
                      _ -> pure False
                  Nothing -> pure False
                if back
                  then do
                    liftIO_ (removePathForcibly dest >> renameDirectory tmp dest)
                    pure (Kept name old problems)
                  else do
                    liftIO_ (removePathForcibly tmp >> forget)
                    pure (Kept name Nothing problems)
    pure (either (UpdateFailed name) id result)

readStateImpl :: Dirs -> IO (Map Text Fetched)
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
        <*> withFields "catalog" ["commit", "url", "ref"] v (\fs ->
              Fetched <$> required "commit" text fs <*> optional "url" text fs <*> optional "ref" text fs)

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
  problems <- liftIO_ (errorsOnly <$> validateDir dir)
  unless (null problems) (E (pure (Left (CatalogProblems problems))))

-- | Check a clone, reporting problems against the URL it came from, since
-- the clone's folder doesn't last.
checkCatalogAs :: Text -> FilePath -> E ()
checkCatalogAs url dir = do
  problems <- liftIO_ (validateAs url dir)
  unless (null problems) (E (pure (Left (CatalogProblems problems))))

-- | The errors of a clone, against the URL it came from. Warnings are
-- dropped, since they don't stop a catalog being added or updated.
validateAs :: Text -> FilePath -> IO [Diagnostic]
validateAs url dir = map relabel . errorsOnly <$> validateDir dir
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

-- | Writes the subscriptions file with one catalog added or removed. Reads
-- the file again first, so edits made since an earlier read stay. Edits
-- only the lines that change when the result reads back as expected, and
-- rewrites the whole file otherwise.
--
-- Writes nothing and returns 'SubscriptionsProblems' when the file now has
-- problems, or 'NameTaken' when it now has a catalog with the added name.
-- Writes nothing when the removed catalog is no longer in the file.
saveSubscriptions :: Dirs -> Maybe Subscription -> Maybe Text -> IO (Either CatalogError ())
saveSubscriptions dirs added removed = do
  let path = dirsSubscriptions dirs
  loaded <- loadSubscriptions dirs
  case loaded of
    Left err -> pure (Left err)
    Right subs
      | Just s <- added, subscriptionName s `elem` map subscriptionName subs -> pure (Left (NameTaken (subscriptionName s)))
      | Just n <- removed, n `notElem` map subscriptionName subs -> pure (Right ())
      | otherwise -> do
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
          pure (Right ())
  where
    sortSubs = map snd . Map.toList . Map.fromList . map (\s -> (subscriptionName s, s))


modifyState :: Dirs -> (Map Text Fetched -> Map Text Fetched) -> IO ()
modifyState dirs f = do
  state <- f <$> readStateImpl dirs
  createDirectoryIfMissing True (takeDirectory (dirsState dirs))
  writeAtomically (dirsState dirs) (renderState state)

renderState :: Map Text Fetched -> Text
renderState m
  | Map.null m = "format: 1\ncatalogs: {}\n"
  | otherwise =
      Text.unlines ("format: 1" : "catalogs:" : concat [one n f | (n, f) <- Map.toList m])
  where
    one n (Fetched c u r) =
      ["  " <> n <> ":", "    commit: " <> c]
        <> ["    url: " <> yamlString x | Just x <- [u]]
        <> ["    ref: " <> yamlString x | Just x <- [r]]
    -- Double-quoted, so any URL or ref reads back unchanged.
    yamlString t = "\"" <> Text.concatMap (\case '"' -> "\\\""; '\\' -> "\\\\"; ch -> Text.singleton ch) t <> "\""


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
