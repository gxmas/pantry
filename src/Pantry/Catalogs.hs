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

import Data.Map.Strict (Map)
import Data.Text (Text)
import Pantry.Diagnostic (Diagnostic)
import Pantry.Subscriptions (Subscription)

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
defaultDirs = error "Pantry.Catalogs.defaultDirs: not implemented yet"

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
    -- lowercase letters, digits, and hyphens.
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
addCatalog = error "Pantry.Catalogs.addCatalog: not implemented yet"

-- | Remove a catalog from the subscriptions file, the state file, and the
-- cache.
removeCatalog :: Dirs -> Text -> IO (Either CatalogError ())
removeCatalog = error "Pantry.Catalogs.removeCatalog: not implemented yet"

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
updateCatalogs = error "Pantry.Catalogs.updateCatalogs: not implemented yet"

-- | The commit recorded for each fetched catalog. Empty when the state
-- file doesn't exist.
readState :: Dirs -> IO (Map Text Text)
readState = error "Pantry.Catalogs.readState: not implemented yet"
