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
  , isListed

    -- * Finding one entry
  , Lookup (..)
  , findEntry

    -- * Output
  , ListFormat (..)
  , Screen (..)
  , renderListSpans
  , renderEntries
  , renderEntriesSpans
  , renderEntry
  , typeText
  , toolText
  ) where

import Data.ByteString qualified as BS
import Pantry.Color (Span, Style (..), plainSpan, spansText, styledSpan, tableSpans)
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog
import Pantry.Catalogs (CatalogError (..), Dirs (..), fetchedFor, readFetched)
import Pantry.Diagnostic (Diagnostic, errorsOnly)
import Pantry.Git qualified as Git
import Pantry.Subscriptions (Location (..), Subscription (..), readSubscriptions)
import Pantry.Validate (validateDir)
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))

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
loadEntries dirs =
  readSubscriptions (dirsSubscriptions dirs) >>= \case
    Left ds -> pure (Left (SubscriptionsProblems ds))
    Right subs -> do
      state <- readFetched dirs
      results <- mapM (loadOne state) (sortOn subscriptionName subs)
      let entries = concat [es | Right es <- results]
          skipped = [sk | Left sk <- results]
      pure (Right (sortOn key entries, skipped))
  where
    key e = (refName (entryCatalog e), locValue (componentName (entryComponent e)))
    loadOne state sub@(Subscription name loc) = case loc of
      LocalPath dir -> do
        problems <- errorsOnly <$> validateDir dir
        if null problems
          then readEntries (CatalogRef name Nothing dir)
          else pure (Left (HasProblems name problems))
      GitUrl _ _ -> case fetchedFor state sub of
        Nothing -> pure (Left (NotFetched name))
        Just commit -> do
          let dir = dirsCache dirs </> Text.unpack name
          exists <- doesDirectoryExist (dir </> ".git")
          head' <- if exists then Git.revParse dir "HEAD" else pure (Left (Git.GitError "missing"))
          if head' == Right commit
            then readEntries (CatalogRef name (Just commit) dir)
            else pure (Left (CacheMissing name))
      where
        readEntries ref = do
          bytes <- readStrict (refDir ref </> "catalog.yaml")
          pure $ case parseCatalog bytes of
            Right c -> Right (map (Entry ref) (catalogComponents c))
            -- Checked when its commit was recorded, so this is unexpected.
            Left _ -> Left (CacheMissing name)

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
matches f (Entry ref c) =
  all
    id
    [ maybe True (== refName ref) (filterCatalog f)
    , maybe True (== componentType c) (filterType f)
    , maybe True (`elem` componentWorksWith c) (filterTool f)
    , maybe True (== locValue (componentCategory c)) (filterCategory f)
    , not (filterReady f) || status c == Just Ready
    ]

-- | Whether listings show the entry without being asked to: 'False' for
-- a hidden or retired entry.
isListed :: Component -> Bool
isListed c = not (componentHidden c) && status c /= Just Retired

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
findEntry catalogs arg entries = case Text.breakOn "/" arg of
  (cat, rest)
    | Just entry <- Text.stripPrefix "/" rest ->
        if cat `notElem` catalogs
          then NoCatalog cat
          else pick [e | e <- entries, refName (entryCatalog e) == cat, nameOf e == entry]
    | otherwise -> pick [e | e <- entries, nameOf e == arg]
  where
    nameOf = locValue . componentName . entryComponent
    pick = \case
      [] -> NoEntry
      [e] -> Found e
      es -> Ambiguous (sortOn (refName . entryCatalog) es)

-- | How @pantry list@ shows the entries: grouped by catalog, the default,
-- or @--long@, @--names@, or @--plain@.
data ListFormat = Grouped | Long | Names | Plain
  deriving stock (Eq, Show, Enum, Bounded)

-- | Where @pantry list@ prints: whether standard output is a terminal, and
-- how many columns wide it is.
data Screen = Screen
  { screenIsTerminal :: Bool
  , screenWidth :: Int
  }
  deriving stock (Eq, Show)

-- | What @pantry list@ prints on standard output for these entries in the
-- format. 'Plain' is the table of 'renderEntriesSpans'. The other formats
-- print the same table for now.
renderListSpans :: ListFormat -> Screen -> [Entry] -> [Span]
renderListSpans format _ entries = case format of
  Grouped -> renderEntriesSpans entries
  Long -> renderEntriesSpans entries
  Names -> renderEntriesSpans entries
  Plain -> renderEntriesSpans entries

-- | What @pantry list --plain@ prints on standard output for these
-- entries: the header and one line per entry, or nothing when the list
-- is empty.
renderEntries :: [Entry] -> Text
renderEntries = spansText . renderEntriesSpans

-- | Returns the table of 'renderEntries' as spans: the header bold, and
-- @STATUS@ in the style 'statusStyle' gives it. 'spansText' of the result
-- is 'renderEntries'.
renderEntriesSpans :: [Entry] -> [Span]
renderEntriesSpans [] = []
renderEntriesSpans entries = tableSpans (map (map pure) (header : map columns entries))
  where
    header = map (styledSpan Bold) ["NAME", "TYPE", "STATUS", "TOOLS", "DESCRIPTION"]
    columns (Entry ref c) =
      [ plainSpan (refName ref <> "/" <> locValue (componentName c))
      , plainSpan (typeText (componentType c))
      , styledSpan (statusStyle (status c)) (statusText (status c))
      , plainSpan $ case componentWorksWith c of
          [] -> "-"
          tools -> Text.intercalate "," (map toolText tools)
      , plainSpan (componentDescription c)
      ]

-- | What @pantry show@ prints on standard output for this entry.
renderEntry :: Entry -> Text
renderEntry (Entry ref c) =
  Text.unlines (refName ref <> "/" <> locValue (componentName c) : concatMap field fields)
  where
    -- Values start at the same column for every entry: one past the
    -- longest label, "upstream commit:".
    width = Text.length "upstream commit:"
    field (k, values) = case values of
      [] -> []
      v : vs ->
        ("  " <> Text.justifyLeft width ' ' (k <> ":") <> " " <> v)
          : map (\x -> "  " <> Text.replicate (width + 1) " " <> x) vs
    commas xs = [Text.intercalate ", " xs | not (null xs)]
    one = maybe [] pure
    src = componentSource c
    upstreamCommit = case componentAvailability c of
      Stored {storedBase = b} -> commitHashText <$> b
      Referenced {referencedCommit = h} -> Just (commitHashText h)
      Planned -> Nothing
    fields =
      filter
        (not . null . snd)
        [ ("description", [componentDescription c])
        , ("type", [typeText (componentType c)])
        , ("category", [locValue (componentCategory c)])
        , ("tags", commas (componentTags c))
        , ("status", [statusText (status c)])
        , ("replaced by", one (locValue <$> componentReplacedBy c))
        , ("hidden", ["yes" | componentHidden c])
        , ("works with", commas (map toolText (componentWorksWith c)))
        , ("invocation", [case componentInvocation c of Manual -> "manual"; Auto -> "auto"])
        , ("use when", componentUseWhen c)
        , ("requires", commas (map locValue (componentRequires c)))
        , ("includes", [includeText i <> " " <> locValue (includeName i) | i <- componentIncludes c])
        , ("caveats", one (componentCaveats c))
        , ("catalog", [refName ref <> maybe (" in " <> Text.pack (refDir ref)) ((" at " <>) . Text.take 7) (refCommit ref)])
        , ( "install from"
          , [ case componentAvailability c of
                Stored {storedPath = p} -> "the catalog, " <> Text.pack (locValue p)
                Referenced {referencedCommit = h} -> "upstream at " <> Text.take 7 (commitHashText h)
                Planned -> "not installable yet"
            ]
          )
        , ("upstream", one ((\s' -> sourceRepo s' <> " " <> sourcePath s') <$> src))
        , ("upstream commit", one upstreamCommit)
        , ("upstream name", one (src >>= sourceName))
        , ("license", one (sourceLicense <$> src))
        , ("note", one (src >>= sourceNote))
        ]
    includeText i = case includeType i of
      IncludeHook -> "hook"
      IncludeScript -> "script"

-- | 'Nothing' for a planned entry.
status :: Component -> Maybe Status
status c = case componentAvailability c of
  Stored {storedStatus = s} -> Just s
  Referenced {referencedStatus = s} -> Just s
  Planned -> Nothing

statusText :: Maybe Status -> Text
statusText = \case
  Just Experimental -> "experimental"
  Just Ready -> "ready"
  Just NeedsWork -> "needs-work"
  Just Broken -> "broken"
  Just Deprecated -> "deprecated"
  Just Retired -> "retired"
  Nothing -> "planned"

-- | The style of a status in @pantry list@.
statusStyle :: Maybe Status -> Style
statusStyle = \case
  Just Experimental -> Cyan
  Just Ready -> Green
  Just NeedsWork -> Yellow
  Just Broken -> Red
  Just Deprecated -> Yellow
  Just Retired -> Dim
  Nothing -> Dim

-- | A type as written in @catalog.yaml@.
typeText :: ComponentType -> Text
typeText = \case
  Skill -> "skill"
  Agent -> "agent"
  Hook -> "hook"
  Script -> "script"
  Library -> "library"
  Cli -> "cli"

-- | A tool as written in @catalog.yaml@.
toolText :: Tool -> Text
toolText = \case
  ClaudeCode -> "claude-code"
  Codex -> "codex"
  Cursor -> "cursor"

-- | Read a whole file and close it, so a later write to it never finds
-- it still open.
readStrict :: FilePath -> IO BL.ByteString
readStrict path = BL.fromStrict <$> BS.readFile path
