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
  , renderGroupedSpans
  , renderLongSpans
  , renderNamesSpans
  , renderEntries
  , renderEntriesSpans
  , renderEntry
  , typeText
  , toolText
  , statusText

    -- * Pieces of the list formats
  , Marker (..)
  , markers
  , statusMarker
  , markerSpan
  , legendSpans
  , summaryText
  , byCatalog
  , cutToWidth
  , wrapToWidth
  , componentStatus
  ) where

import Data.ByteString qualified as BS
import Pantry.Color (Span, Style (..), plainSpan, spansText, styledSpan, tableSpans)
import Data.ByteString.Lazy qualified as BL
import Data.List (groupBy, intercalate, nub, sortOn, transpose)
import Data.Function (on)
import Data.Maybe (fromMaybe, isNothing)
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
  , filterStatuses :: [Maybe Status]
  -- ^ Keep only entries with one of these statuses, 'Nothing' being
  -- planned. Any status when empty.
  , filterAll :: Bool
  -- ^ Also keep entries that 'isListed' leaves out: hidden and retired
  -- ones.
  }
  deriving stock (Eq, Show)

-- | Keeps every entry that 'isListed'.
noFilter :: Filter
noFilter = Filter Nothing Nothing Nothing Nothing False [] False

-- | Whether the entry passes the filter. An entry that 'isListed' leaves
-- out passes only with 'filterAll'.
matches :: Filter -> Entry -> Bool
matches f (Entry ref c) =
  all
    id
    [ maybe True (== refName ref) (filterCatalog f)
    , maybe True (== componentType c) (filterType f)
    , maybe True (`elem` componentWorksWith c) (filterTool f)
    , maybe True (== locValue (componentCategory c)) (filterCategory f)
    , not (filterReady f) || componentStatus c == Just Ready
    , null (filterStatuses f) || componentStatus c `elem` filterStatuses f
    , filterAll f || isListed c
    ]

-- | Whether listings show the entry without being asked to: 'False' for
-- a hidden or retired entry.
isListed :: Component -> Bool
isListed c = not (componentHidden c) && componentStatus c /= Just Retired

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
-- format. 'Grouped' is 'renderGroupedSpans', 'Long' is 'renderLongSpans',
-- 'Names' is 'renderNamesSpans', and 'Plain' is the table of
-- 'renderEntriesSpans'.
renderListSpans :: ListFormat -> Screen -> [Entry] -> [Span]
renderListSpans format screen entries = case format of
  Grouped -> renderGroupedSpans screen entries
  Long -> renderLongSpans screen entries
  Names -> renderNamesSpans screen entries
  Plain -> renderEntriesSpans entries

-- | What @pantry list@ prints by default: a summary line, then one block
-- per catalog, then a legend of the markers that appear. Nothing when the
-- list is empty.
--
-- A block is a bold heading with the catalog name, then one row per
-- entry: a marker (see 'markers'), the name without the catalog (dim for
-- a hidden entry, which only @--all@ lists), the type
-- when it differs from the most common type of the catalog, the tools
-- when the entries of the catalog don't all share them, and the
-- summary, or the description when the entry has no summary. Shared tools go on the heading, right-aligned to the
-- widest row or the screen width, whichever is less. Each block is
-- aligned on its own.
--
-- In a terminal, each description is cut with 'cutToWidth' so its row
-- fits the screen width. Otherwise nothing is cut.
renderGroupedSpans :: Screen -> [Entry] -> [Span]
renderGroupedSpans _ [] = []
renderGroupedSpans screen entries =
  [plainSpan (summaryText statuses <> "\n")]
    <> concat [plainSpan "\n" : heading name tools <> tableSpans rows | (name, tools, rows, _) <- blocks]
    <> legend
  where
    statuses = map (componentStatus . entryComponent) entries
    legend = case legendSpans statuses of
      [] -> []
      ls -> plainSpan "\n" : ls
    blocks = map block (byCatalog entries)
    -- The column the heading's tools end at.
    edge = minimum [screenWidth screen, maximum [w | (_, _, _, ws) <- blocks, w <- ws]]
    heading name tools =
      styledSpan Bold name
        : case tools of
          [] -> [plainSpan "\n"]
          _ ->
            let for = "for " <> Text.intercalate ", " (map toolText tools)
                gap = max 2 (edge - Text.length name - Text.length for)
             in [plainSpan (Text.replicate gap " " <> for <> "\n")]
    -- The catalog name, its shared tools, its rows as cells, and the width
    -- of each row.
    block (name, es) = (name, fromMaybe [] shared, map cells es, map rowWidth es)
      where
        components = map entryComponent es
        shared = case nub (map toolSet components) of
          [ts] -> Just ts
          _ -> Nothing
        common = mostCommon (map componentType components)
        typeOf c = if componentType c == common then "" else typeText (componentType c)
        toolsOf c = case componentWorksWith c of
          [] -> "-"
          ts -> Text.intercalate ", " (map toolText ts)
        showTypes = any (not . Text.null . typeOf) components
        middle c = [typeOf c | showTypes] <> [toolsOf c | isNothing shared]
        nameOf c = locValue (componentName c)
        -- Everything before the description: the marker, a space, the
        -- name, and the middle columns, each padded and followed by two
        -- spaces.
        prefix =
          sum
            [ w + 2
            | w <- foldr (zipWith max . map Text.length) (repeat 0) [nameOf c : middle c | c <- components]
            ]
            + 2
        describe c
          | screenIsTerminal screen = cutToWidth (screenWidth screen - prefix) (label c)
          | otherwise = label c
        -- The summary when the entry has one, otherwise the description.
        label c = maybe (componentDescription c) locValue (componentSummary c)
        cells (Entry _ c) =
          [markerSpan (componentStatus c), plainSpan " ", (if componentHidden c then styledSpan Dim else plainSpan) (nameOf c)]
            : map (pure . plainSpan) (middle c)
            <> [[plainSpan (describe c)]]
        rowWidth (Entry _ c) = prefix + Text.length (describe c)
    toolSet c = sortOn fromEnum (nub (componentWorksWith c))

-- | What @pantry list --long@ prints: one card per entry, with a blank
-- line between cards. Nothing when the list is empty.
--
-- A card's first line is the full name, then the type, the version when
-- the entry has one, the status, and the tools joined by @, @, separated
-- by @ · @ and right-aligned to the screen width, such as
-- @skill · 1.2.0 · needs work · claude-code@. The status is
-- in the style 'statusStyle' gives it, with spaces for hyphens. An entry
-- with no tools leaves them out. When the line doesn't fit, two spaces
-- separate the name from the rest.
--
-- The full description follows, indented 4 spaces and wrapped with
-- 'wrapToWidth' to the screen width, in a terminal or not.
renderLongSpans :: Screen -> [Entry] -> [Span]
renderLongSpans screen = intercalate [plainSpan "\n"] . map card
  where
    width = screenWidth screen
    card (Entry ref c) =
      [plainSpan name, plainSpan (Text.replicate gap " " <> Text.intercalate " · " before <> " · "), styledSpan (statusStyle status) statusWords]
        <> [plainSpan (" · " <> Text.intercalate ", " (map toolText tools)) | not (null tools)]
        <> [plainSpan "\n"]
        <> [plainSpan ("    " <> l <> "\n") | l <- wrapToWidth (width - 4) (componentDescription c)]
      where
        name = refName ref <> "/" <> locValue (componentName c)
        status = componentStatus c
        statusWords = Text.replace "-" " " (statusText status)
        tools = componentWorksWith c
        -- What comes before the status.
        before = typeText (componentType c) : maybe [] pure (componentVersion c)
        rest =
          Text.intercalate " · " (before <> [statusWords] <> [Text.intercalate ", " (map toolText tools) | not (null tools)])
        gap = max 2 (width - Text.length name - Text.length rest)

-- | Splits text into lines of at most this many columns, breaking only
-- between words. Any run of whitespace, newlines included, counts as one
-- space. A word longer than the width gets a line of its own and is not
-- cut. No lines for text with no words. Counts one column per character.
wrapToWidth :: Int -> Text -> [Text]
wrapToWidth n = go . Text.words
  where
    go [] = []
    go (w : ws) = line w ws
    line acc = \case
      w : ws | Text.length acc + 1 + Text.length w <= n -> line (acc <> " " <> w) ws
      ws -> acc : go ws

-- | The most common value, the first in 'Enum' order on a tie. The list
-- must not be empty.
mostCommon :: (Eq a, Enum a) => [a] -> a
mostCommon xs = toEnum (negate (snd (maximum [(length (filter (== x) xs), negate (fromEnum x)) | x <- nub xs])))

-- | The entries of each catalog, sorted by catalog name, keeping the order
-- of the entries within each catalog.
byCatalog :: [Entry] -> [(Text, [Entry])]
byCatalog entries =
  [ (refName (entryCatalog e), group')
  | group'@(e : _) <- groupBy ((==) `on` (refName . entryCatalog)) (sortOn (refName . entryCatalog) entries)
  ]

-- | How the list formats mark an entry that isn't ready.
data Marker = Marker
  { markerChar :: Char
  , markerStyle :: Style
  , markerLegend :: Text
  -- ^ What the legend says the marker means.
  , markerCount :: (Text, Text)
  -- ^ What the summary line says after a count of one, and after any
  -- other count, such as @needs work@ and @need work@.
  }
  deriving stock (Eq, Show)

-- | The marker of each status that has one, in the order the legend and
-- the summary line list them. 'Nothing' is planned. A ready entry has no
-- marker.
markers :: [(Maybe Status, Marker)]
markers =
  [ (Just Experimental, Marker '?' Cyan "experimental" ("experimental", "experimental"))
  , (Just NeedsWork, Marker '!' Yellow "needs work" ("needs work", "need work"))
  , (Just Broken, Marker 'x' Red "broken" ("broken", "broken"))
  , (Just Deprecated, Marker 'v' Yellow "deprecated" ("deprecated", "deprecated"))
  , (Just Retired, Marker '-' Dim "retired" ("retired", "retired"))
  , (Nothing, Marker '~' Dim "planned" ("planned", "planned"))
  ]

-- | The marker of a status, from 'markers'.
statusMarker :: Maybe Status -> Maybe Marker
statusMarker s = lookup s markers

-- | The marker column of a row: the marker in its style, or a space.
markerSpan :: Maybe Status -> Span
markerSpan s = case statusMarker s of
  Just m -> styledSpan (markerStyle m) (Text.singleton (markerChar m))
  Nothing -> plainSpan " "

-- | The legend line for the markers of these statuses, in the order of
-- 'markers', such as @! needs work   ~ planned@ and a newline. Empty when
-- no status has a marker.
legendSpans :: [Maybe Status] -> [Span]
legendSpans statuses = case [m | (s, m) <- markers, s `elem` statuses] of
  [] -> []
  ms -> intercalateSpans [plainSpan "   "] (map item ms) <> [plainSpan "\n"]
  where
    item m = [styledSpan (markerStyle m) (Text.singleton (markerChar m)), plainSpan (" " <> markerLegend m)]
    intercalateSpans sep = \case
      [] -> []
      x : xs -> x <> concatMap (sep <>) xs

-- | The summary line, without a newline: the number of entries, then the
-- count of each status in 'markers' that appears, such as
-- @18 entries, 2 need work, 1 planned@.
summaryText :: [Maybe Status] -> Text
summaryText statuses =
  Text.intercalate ", " (counted (length statuses) ("entry", "entries") : [counted n (markerCount m) | (s, m) <- markers, let n = length (filter (== s) statuses), n > 0])
  where
    counted n (one, many) = Text.pack (show n) <> " " <> if n == 1 then one else many

-- | Fits text into this many columns: unchanged when it fits, otherwise
-- cut, with trailing spaces dropped, and ended with @…@. Counts one column
-- per character. Gives @…@ alone when there's room for at most one
-- column.
cutToWidth :: Int -> Text -> Text
cutToWidth n t
  | Text.length t <= n = t
  | n <= 1 = "…"
  | otherwise = Text.stripEnd (Text.take (n - 1) t) <> "…"

-- | What @pantry list --names@ prints. Nothing when the list is empty.
--
-- Not in a terminal: one @CATALOG/ENTRY@ per line, sorted by catalog, all
-- plain, so it has no escape codes whatever @--color@ says.
--
-- In a terminal: one block per catalog, separated by blank lines. A block
-- is a bold heading with the catalog name, then the names without the
-- catalog, indented two spaces and laid out in columns down then across,
-- like @ls@, using as many columns as fit the screen width. A name whose
-- status has a marker (see 'markers') ends with it. Then a blank line,
-- the legend of the markers that appear, if any, and a hint to run
-- @pantry list -l@ for descriptions.
renderNamesSpans :: Screen -> [Entry] -> [Span]
renderNamesSpans _ [] = []
renderNamesSpans screen entries
  | not (screenIsTerminal screen) =
      [plainSpan (name <> "/" <> nameOf e <> "\n") | (name, es) <- byCatalog entries, e <- es]
  | otherwise =
      intercalate [plainSpan "\n"] (map block (byCatalog entries))
        <> [plainSpan "\n"]
        <> legendSpans (map (componentStatus . entryComponent) entries)
        <> [plainSpan "Run `pantry list -l` for descriptions.\n"]
  where
    nameOf = locValue . componentName . entryComponent
    block (name, es) = [styledSpan Bold name, plainSpan "\n"] <> tableSpans (map ([] :) (columnRows (screenWidth screen - 2) (map cell es)))
    cell e =
      plainSpan (nameOf e)
        : [styledSpan (markerStyle m) (Text.singleton (markerChar m)) | Just m <- [statusMarker (componentStatus (entryComponent e))]]

-- | Lays cells out in columns, filled down then across, like @ls@: the
-- most columns whose widest cells, with two spaces between columns, fit
-- in this many columns of text. One column when even that doesn't fit.
-- Returns the rows.
columnRows :: Int -> [[Span]] -> [[[Span]]]
columnRows _ [] = []
columnRows width cells = case [rs | n <- [count, count - 1 .. 1], let rs = rowsOf n, fits rs] of
  rs : _ -> rs
  [] -> rowsOf 1
  where
    count = length cells
    -- The rows of a layout with at most n columns. Short rows end with
    -- empty cells, so every row has a cell in every column.
    rowsOf n =
      let tall = (count + n - 1) `div` n
       in transpose [c <> replicate (tall - length c) [] | c <- chunksOf tall cells]
    fits rs =
      let widths = foldr (zipWith max . map (Text.length . spansText)) (repeat 0) rs
       in sum widths + 2 * (length widths - 1) <= width
    chunksOf k xs = case splitAt k xs of
      (a, []) -> [a]
      (a, rest) -> a : chunksOf k rest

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
      , styledSpan (statusStyle (componentStatus c)) (statusText (componentStatus c))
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
        , ("summary", one (locValue <$> componentSummary c))
        , ("type", [typeText (componentType c)])
        , ("version", one (componentVersion c))
        , ("category", [locValue (componentCategory c)])
        , ("tags", commas (componentTags c))
        , ("status", [statusText (componentStatus c)])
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
componentStatus :: Component -> Maybe Status
componentStatus c = case componentAvailability c of
  Stored {storedStatus = s} -> Just s
  Referenced {referencedStatus = s} -> Just s
  Planned -> Nothing

-- | A status as written in @catalog.yaml@, or @planned@ for 'Nothing'.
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
