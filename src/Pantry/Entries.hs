-- | Reading the entries of every catalog you follow, for @pantry list@ and
-- @pantry show@. Never uses the network. See docs/cli.md.
module Pantry.Entries
  ( -- * Loading
    Entry (..)
  , CatalogRef (..)
  , Skipped (..)
  , loadEntries

    -- * Listing
  , Filter (..)
  , noFilter
  , matches

    -- * Finding one entry
  , Lookup (..)
  , findEntry

    -- * Output
  , renderEntries
  , renderEntry
  ) where

import Data.Text (Text)
import Pantry.Catalog (Component, ComponentType, Tool)
import Pantry.Catalogs (CatalogError, Dirs)
import Pantry.Diagnostic (Diagnostic)

-- | Which catalog an entry came from, and where its files are.
data CatalogRef = CatalogRef
  { refName :: Text
  -- ^ The catalog's name in the subscriptions file.
  , refCommit :: Maybe Text
  -- ^ The full recorded commit, for a catalog with a @url@. 'Nothing' for
  -- a catalog with a @path@.
  , refDir :: FilePath
  -- ^ The directory holding @catalog.yaml@: the cache folder, or the
  -- @path@.
  }
  deriving stock (Eq, Show)

-- | One entry of one catalog.
data Entry = Entry
  { entryCatalog :: CatalogRef
  , entryComponent :: Component
  }
  deriving stock (Eq, Show)

-- | A catalog Pantry couldn't read, and why.
data Skipped
  = -- | No commit is recorded for this catalog.
    NotFetched Text
  | -- | A commit is recorded, but the cache folder is missing or isn't at
    -- that commit.
    CacheMissing Text
  | -- | A @path@ catalog fails the checks of @pantry validate@.
    HasProblems Text [Diagnostic]
  deriving stock (Eq, Show)

-- | Read every catalog in the subscriptions file. Entries are sorted by
-- catalog name, then entry name. Skipped catalogs are sorted by name.
-- 'Left' only when the subscriptions file has problems.
loadEntries :: Dirs -> IO (Either CatalogError ([Entry], [Skipped]))
loadEntries = error "Pantry.Entries.loadEntries: not implemented yet"

-- | The options of @pantry list@. An entry must match every field that is
-- set.
data Filter = Filter
  { filterCatalog :: Maybe Text
  , filterType :: Maybe ComponentType
  , filterTool :: Maybe Tool
  , filterCategory :: Maybe Text
  , filterReady :: Bool
  -- ^ Keep only entries with status @ready@.
  }
  deriving stock (Eq, Show)

-- | Keeps every entry.
noFilter :: Filter
noFilter = Filter Nothing Nothing Nothing Nothing False

matches :: Filter -> Entry -> Bool
matches = error "Pantry.Entries.matches: not implemented yet"

-- | The result of looking up the argument of @pantry show@.
data Lookup
  = Found Entry
  | -- | A bare name that more than one catalog has, sorted by catalog.
    Ambiguous [Entry]
  | -- | No entry has this name.
    NoEntry
  | -- | The name is @CATALOG/ENTRY@ and no catalog has this name. Holds
    -- the catalog name.
    NoCatalog Text
  deriving stock (Eq, Show)

-- | Look up @CATALOG/ENTRY@ or a bare @ENTRY@. The list of catalog names
-- is every catalog in the subscriptions file, including skipped ones, so
-- that a skipped catalog gives 'NoEntry' rather than 'NoCatalog'.
findEntry :: [Text] -> Text -> [Entry] -> Lookup
findEntry = error "Pantry.Entries.findEntry: not implemented yet"

-- | What @pantry list@ prints on standard output for these entries: the
-- header and one line per entry, or nothing when the list is empty.
renderEntries :: [Entry] -> Text
renderEntries = error "Pantry.Entries.renderEntries: not implemented yet"

-- | What @pantry show@ prints on standard output for this entry.
renderEntry :: Entry -> Text
renderEntry = error "Pantry.Entries.renderEntry: not implemented yet"
