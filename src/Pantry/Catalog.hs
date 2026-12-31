-- | Catalog types, and the parser from @catalog.yaml@.
--
-- The parser checks the shape of each value: required fields, known
-- fields, allowed values, and how an entry installs. Checks that span
-- entries or read the disk live in "Pantry.Validate".
module Pantry.Catalog
  ( -- * Catalog
    Catalog (..)
  , Category (..)
  , Component (..)
  , ComponentType (..)
  , Tool (..)
  , toolName
  , Invocation (..)
  , Availability (..)
  , Status (..)
  , CommitHash
  , commitHashText
  , Source (..)
  , Include (..)
  , IncludeType (..)
  , Located (..)

    -- * Parsing
  , parseCatalog

    -- * Outline
  , Outline (..)
  , EntryOutline (..)
  , outlineCatalog
  ) where

import Data.ByteString.Lazy qualified as BL
import Data.Char (isAsciiLower, isDigit, isHexDigit)
import Data.Foldable (sequenceA_)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isNothing, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.YAML qualified as Y
import Pantry.Diagnostic (Pos)
import Pantry.Spdx (checkLicenseExpression, spdxListVersion)
import Pantry.Yaml

data Catalog = Catalog
  { catalogName :: Maybe (Located Text)
  , catalogCategories :: [Category]
  , catalogComponents :: [Component]
  }
  deriving stock (Eq, Show)

-- | A category and its one-line meaning, in the order of @categories@.
data Category = Category
  { categoryName :: Located Text
  , categoryMeaning :: Text
  }
  deriving stock (Eq, Show)

data Component = Component
  { componentName :: Located Text
  , componentType :: ComponentType
  , componentVersion :: Maybe Text
  -- ^ The entry's own version, as the catalog writes it. Pantry shows it
  -- and never compares it.
  , componentCategory :: Located Text
  , componentTags :: [Text]
  , componentAvailability :: Availability
  , componentWorksWith :: [Tool]
  , componentInvocation :: Invocation
  , componentDescription :: Text
  , componentSummary :: Maybe (Located Text)
  -- ^ A short label for listings. Falls back to the description.
  , componentUseWhen :: [Text]
  , componentRequires :: [Located Text]
  , componentIncludes :: [Include]
  , componentCaveats :: Maybe Text
  , componentSource :: Maybe Source
  , componentReplacedBy :: Maybe (Located Text)
  -- ^ The entry to use instead. Only on deprecated and retired entries.
  , componentHidden :: Bool
  -- ^ Left out of listings unless asked for.
  }
  deriving stock (Eq, Show)

data ComponentType = Skill | Agent | Hook | Script | Library | Cli
  deriving stock (Eq, Show, Enum, Bounded)

data Tool = ClaudeCode | Codex | Cursor
  deriving stock (Eq, Show, Enum, Bounded)

data Invocation = Manual | Auto
  deriving stock (Eq, Show, Enum, Bounded)

data Status = Experimental | Ready | NeedsWork | Broken | Deprecated | Retired
  deriving stock (Eq, Show, Enum, Bounded)

-- | How an entry installs. Comes from @path@ and @source.commit@, so a
-- planned entry can't carry a status and a stored one can't lack a path.
data Availability
  = -- | Files live in the catalog, at this path.
    Stored
      { storedPath :: Located FilePath
      , storedStatus :: Status
      , storedBase :: Maybe CommitHash
      -- ^ The upstream commit the copy started from.
      }
  | -- | Install fetches upstream at this commit.
    Referenced
      { referencedCommit :: CommitHash
      , referencedStatus :: Status
      }
  | -- | Listed, not installable yet.
    Planned
  deriving stock (Eq, Show)

-- | A full 40-character lowercase git commit hash.
newtype CommitHash = CommitHash Text
  deriving stock (Eq, Show)

commitHashText :: CommitHash -> Text
commitHashText (CommitHash t) = t

-- | Where a component came from. Its commit lives in 'Availability'.
data Source = Source
  { sourceLicense :: Text
  , sourceRepo :: Text
  , sourcePath :: Text
  , sourceName :: Maybe Text
  , sourceNote :: Maybe Text
  }
  deriving stock (Eq, Show)

data Include = Include
  { includeType :: IncludeType
  , includeName :: Located Text
  }
  deriving stock (Eq, Show)

data IncludeType = IncludeHook | IncludeScript
  deriving stock (Eq, Show, Enum, Bounded)

-- | Parse @catalog.yaml@ contents. On failure, returns every problem
-- found, each with its position when it has one.
parseCatalog :: BL.ByteString -> Either [(Maybe Pos, Text)] Catalog
parseCatalog bytes = decodeDocument "catalog.yaml" bytes >>= runDecode . catalog

-- | The parts of a catalog that the checks across entries and on disk
-- need. 'outlineCatalog' reads them from each entry on its own, so
-- those checks still run when other fields are broken.
data Outline = Outline
  { outlineCategories :: Maybe [Text]
  -- ^ 'Nothing' when @categories@ itself is broken.
  , outlineEntries :: [EntryOutline]
  }
  deriving stock (Eq, Show)

-- | Fields of one entry, each 'Nothing' or empty when missing or broken.
data EntryOutline = EntryOutline
  { entryName :: Maybe (Located Text)
  , entryCategory :: Maybe (Located Text)
  , entryRequires :: [Located Text]
  , entryPath :: Maybe (Located FilePath)
  , entryType :: Maybe Text
  , entryWorksWith :: Maybe [Text]
  -- ^ 'Nothing' when @works_with@ is missing or isn't a list of text.
  , entryStatus :: Maybe (Located Status)
  , entryCaveats :: Maybe Text
  -- ^ 'Nothing' when @caveats@ is missing or empty.
  , entryReplacedBy :: Maybe (Located Text)
  , entrySummary :: Maybe (Located Text)
  , entryPlanned :: Bool
  -- ^ Has neither @path@ nor @source.commit@.
  }
  deriving stock (Eq, Show)

-- | Read the outline. 'Nothing' when the YAML doesn't parse or the
-- format isn't 1, since then nothing else can be read safely.
outlineCatalog :: BL.ByteString -> Maybe Outline
outlineCatalog bytes = case decodeDocument "catalog.yaml" bytes of
  Right root
    | (field "format" root >>= scalarText) == Just "1" ->
        Just
          Outline
            { outlineCategories = map locValue <$> (field "categories" root >>= succeeded . categories "categories")
            , outlineEntries = map entry (items (field "components" root))
            }
  _ -> Nothing
  where
    entry node =
      EntryOutline
        { entryName = get "name" (located text)
        , entryCategory = get "category" (located text)
        , entryRequires = mapMaybe (succeeded . located text "requires") (items (field "requires" node))
        , entryPath = get "path" (located (\k n -> Text.unpack <$> text k n))
        , entryType = get "type" text
        , entryWorksWith = get "works_with" (list (const (text "works_with")))
        , entryStatus = get "status" (located (oneOf statuses))
        , entryCaveats = get "caveats" text
        , entryReplacedBy = get "replaced_by" (located text)
        , entrySummary = get "summary" (located text)
        , entryPlanned = isNothing (field "path" node) && isNothing (field "source" node >>= field "commit")
        }
      where
        get key decode = field key node >>= succeeded . decode key
    succeeded = either (const Nothing) Just . runDecode
    items = \case
      Just (Y.Sequence _ _ xs) -> xs
      _ -> []

-- Catalog -------------------------------------------------------------

catalog :: Node -> Decode Catalog
catalog root =
  withFields "catalog" ["format", "name", "categories", "components"] root $ \fs ->
    withFormat fs $
      Catalog
        <$> optional "name" (located safeName) fs
        <*> required "categories" categoryList fs
        <*> required "components" (list (const component)) fs

categories :: Text -> Node -> Decode [Located Text]
categories key = \case
  Y.Mapping _ _ m ->
    let entries = sortOn (nodePos . fst) (Map.toList m)
     in traverse category entries
          <* sequenceA_ (repeatedKeys [(t, nodePos k) | (k, _) <- entries, Just t <- [scalarText k]])
  node -> problem (nodePos node) (quoted key <> " must be a mapping")
  where
    category (k, v) = located text "category" k <* text "category description" v

-- | The categories with their meanings.
categoryList :: Text -> Node -> Decode [Category]
categoryList key = \case
  Y.Mapping _ _ m ->
    let entries = sortOn (nodePos . fst) (Map.toList m)
     in traverse (\(k, v) -> Category <$> located text "category" k <*> text "category description" v) entries
          <* sequenceA_ (repeatedKeys [(t, nodePos k) | (k, _) <- entries, Just t <- [scalarText k]])
  node -> problem (nodePos node) (quoted key <> " must be a mapping")

-- Components ----------------------------------------------------------

component :: Node -> Decode Component
component node =
  withFields "entry" componentFields node $ \fs ->
    ( build
      <$> required "name" (located safeName) fs
      <*> required "type" (oneOf componentTypes) fs
      <*> optional "version" text fs
      <*> required "category" (located text) fs
      <*> optionalList "tags" text fs
      <*> (((,) <$> availability fs <*> required "works_with" (located (list (oneOf tools))) fs) `andThen` toolsFor)
      <*> required "invocation" (oneOf invocations) fs
      <*> required "description" text fs
      <*> optional "summary" (located text) fs
      <*> optionalList "use_when" text fs
      <*> optionalList "requires" (located text) fs
      <*> optionalList "includes" (const include) fs
      <*> optional "caveats" text fs
      <*> optional "replaced_by" (located text) fs
      <*> optional "hidden" (oneOf booleans) fs
    )
      `andThen` singleFileTools fs
  where
    build name ty version category tags ((avail, src), works) invocation description summary useWhen requires includes caveats replacedBy hidden =
      Component name ty version category tags avail works invocation description summary useWhen requires includes caveats src replacedBy (hidden == Just True)

-- | A referenced agent whose @source.path@ names one file installs into
-- the one tool that file is for, so @works_with@ must name exactly it.
singleFileTools :: Fields -> Component -> Decode Component
singleFileTools (Fields entryPos fieldList) c = case (componentType c, componentAvailability c, componentSource c) of
  (Agent, Referenced {}, Just src)
    | Just (ext, tool) <- fileTool (sourcePath src)
    , componentWorksWith c /= [tool] ->
        problem worksWithPos
          ( quoted "source.path" <> " names a " <> ext <> " file, so " <> quoted "works_with"
              <> " must be [" <> toolName tool <> "]"
          )
  _ -> pure c
  where
    fileTool path
      | ".md" `Text.isSuffixOf` path = Just (".md", ClaudeCode)
      | ".toml" `Text.isSuffixOf` path = Just (".toml", Codex)
      | otherwise = Nothing
    worksWithPos = case [n | (k, _, n) <- fieldList, k == "works_with"] of
      n : _ -> nodePos n
      [] -> entryPos

-- | Stored and referenced entries can be installed, so they must name a
-- tool to install them into. Planned entries may leave the list empty.
toolsFor :: ((Availability, Maybe Source), Located [Tool]) -> Decode ((Availability, Maybe Source), [Tool])
toolsFor (avail, Located pos works) = case (fst avail, works) of
  (Planned, _) -> pure (avail, works)
  (_, []) -> problem pos (quoted "works_with" <> " must name at least one tool for an entry that can be installed")
  _ -> pure (avail, works)

componentFields :: [Text]
componentFields =
  [ "name", "type", "version", "category", "tags", "path", "status", "works_with", "invocation"
  , "description", "summary", "use_when", "requires", "includes", "caveats", "source"
  , "replaced_by", "hidden"
  ]

-- | Work out how the entry installs from @path@ and @source.commit@, and
-- check @status@ against it.
availability :: Fields -> Decode (Availability, Maybe Source)
availability fs@(Fields entryPos _) =
  inputs `andThen` \(path, status, src) ->
    let withStatus k = case status of
          Just s -> pure (k (locValue s))
          Nothing -> problem entryPos (quoted "status" <> " is required when an entry has a path or a source.commit")
        commit = src >>= snd
     in fmap (\a -> (a, fst <$> src)) $ case (path, commit) of
          (Just p, base) -> withStatus (\s -> Stored p s base)
          (Nothing, Just c) -> withStatus (Referenced c)
          (Nothing, Nothing) -> case status of
            Just s -> problem (locPos s) (quoted "status" <> " must be omitted for planned entries, which have no path and no source.commit")
            Nothing -> pure Planned
  where
    inputs =
      (,,)
        <$> optional "path" (located (\k n -> Text.unpack <$> text k n)) fs
        <*> optional "status" (located (oneOf statuses)) fs
        <*> optional "source" (const source) fs

source :: Node -> Decode (Source, Maybe CommitHash)
source node =
  withFields "source" ["license", "repo", "path", "commit", "name", "note"] node $ \fs ->
    (\license repo path commit name note -> (Source license repo path name note, commit))
      <$> required "license" spdxLicense fs
      <*> required "repo" repoUrl fs
      <*> required "path" upstreamPath fs
      <*> optional "commit" (\k n -> CommitHash <$> satisfying isCommit "must be a full 40-character lowercase commit hash" k n) fs
      <*> optional "name" text fs
      <*> optional "note" text fs
  where
    isCommit t = Text.length t == 40 && Text.all (\c -> isDigit c || (isHexDigit c && isAsciiLower c)) t

-- | A full URL whose scheme git can fetch from and a browser can't run:
-- @https@, @http@, @ssh@, @git@, or @file@.
repoUrl :: Text -> Node -> Decode Text
repoUrl key node = url key node `andThen` \t ->
  if fst (Text.breakOn "://" t) `elem` ["https", "http", "ssh", "git", "file"]
    then pure t
    else problem (nodePos node) (quoted key <> " must use https, http, ssh, git, or file")

-- | A directory relative to the upstream repo's root: not absolute, and
-- no @..@.
upstreamPath :: Text -> Node -> Decode Text
upstreamPath key node = text key node `andThen` \t ->
  if "/" `Text.isPrefixOf` t || ".." `elem` Text.splitOn "/" t
    then problem (nodePos node) (quoted key <> " must be relative to the repo's root, without \"..\"")
    else pure t

-- | An SPDX license expression made of known identifiers.
spdxLicense :: Text -> Node -> Decode Text
spdxLicense key node = text key node `andThen` \t ->
  case checkLicenseExpression t of
    Right () -> pure t
    Left reason -> problem (nodePos node) (quoted key <> ": " <> reason <> " (SPDX license list " <> spdxListVersion <> ")")

include :: Node -> Decode Include
include node =
  withFields "includes item" ["type", "name"] node $ \fs ->
    Include
      <$> required "type" (oneOf [("hook", IncludeHook), ("script", IncludeScript)]) fs
      <*> required "name" (located text) fs

componentTypes :: [(Text, ComponentType)]
componentTypes =
  [("skill", Skill), ("agent", Agent), ("hook", Hook), ("script", Script), ("library", Library), ("cli", Cli)]

tools :: [(Text, Tool)]
tools = [(toolName t, t) | t <- [minBound .. maxBound]]

-- | Returns the tool's name in @works_with@, such as @claude-code@.
toolName :: Tool -> Text
toolName = \case
  ClaudeCode -> "claude-code"
  Codex -> "codex"
  Cursor -> "cursor"

invocations :: [(Text, Invocation)]
invocations = [("manual", Manual), ("auto", Auto)]

statuses :: [(Text, Status)]
statuses =
  [ ("experimental", Experimental)
  , ("ready", Ready)
  , ("needs-work", NeedsWork)
  , ("broken", Broken)
  , ("deprecated", Deprecated)
  , ("retired", Retired)
  ]

booleans :: [(Text, Bool)]
booleans = [("true", True), ("false", False)]
