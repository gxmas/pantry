-- | Catalog types, and the parser from @catalog.yaml@.
--
-- The parser checks the shape of each value: required fields, known
-- fields, allowed values, and how an entry installs. Checks that span
-- entries or read the disk live in "Pantry.Validate".
module Pantry.Catalog
  ( -- * Catalog
    Catalog (..)
  , Component (..)
  , ComponentType (..)
  , Tool (..)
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
import Data.List (find, isPrefixOf, sortOn)
import Data.Maybe (mapMaybe)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.YAML qualified as Y
import Pantry.Diagnostic (Pos (..))
import Pantry.Spdx (checkLicenseExpression, spdxListVersion)

-- | A value and where it appears in @catalog.yaml@.
data Located a = Located
  { locPos :: Pos
  , locValue :: a
  }
  deriving stock (Eq, Show, Functor)

data Catalog = Catalog
  { catalogName :: Maybe (Located Text)
  , catalogCategories :: [Located Text]
  , catalogComponents :: [Component]
  }
  deriving stock (Eq, Show)

data Component = Component
  { componentName :: Located Text
  , componentType :: ComponentType
  , componentCategory :: Located Text
  , componentTags :: [Text]
  , componentAvailability :: Availability
  , componentWorksWith :: [Tool]
  , componentInvocation :: Invocation
  , componentDescription :: Text
  , componentUseWhen :: [Text]
  , componentRequires :: [Located Text]
  , componentIncludes :: [Include]
  , componentCaveats :: Maybe Text
  , componentSource :: Maybe Source
  }
  deriving stock (Eq, Show)

data ComponentType = Skill | Agent | Hook | Script | Library | Cli
  deriving stock (Eq, Show, Enum, Bounded)

data Tool = ClaudeCode | Codex | Cursor
  deriving stock (Eq, Show, Enum, Bounded)

data Invocation = Manual | Auto
  deriving stock (Eq, Show, Enum, Bounded)

data Status = Ready | NeedsWork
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
parseCatalog bytes = case Y.decodeNode' Y.failsafeSchemaResolver False False bytes of
  Left (pos, message)
    | "Duplicate key" `isPrefixOf` message ->
        Left [(Just (toPos pos), "duplicate key " <> quoted (keyAt bytes pos))]
    | otherwise -> Left [(Just (toPos pos), Text.pack message)]
  Right [Y.Doc root] -> runDecode (catalog root)
  Right [] -> Left [(Nothing, "catalog.yaml is empty")]
  Right _ -> Left [(Nothing, "catalog.yaml must hold a single YAML document")]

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
  }
  deriving stock (Eq, Show)

-- | Read the outline. 'Nothing' when the YAML doesn't parse or the
-- format isn't 1, since then nothing else can be read safely.
outlineCatalog :: BL.ByteString -> Maybe Outline
outlineCatalog bytes = case Y.decodeNode' Y.failsafeSchemaResolver False False bytes of
  Right [Y.Doc root]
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
        }
      where
        get key decode = field key node >>= succeeded . decode key
    succeeded = either (const Nothing) Just . runDecode
    items = \case
      Just (Y.Sequence _ _ xs) -> xs
      _ -> []

-- | A field of a mapping node, if the node is a mapping and has it.
field :: Text -> Node -> Maybe Node
field key = \case
  Y.Mapping _ _ m -> lookup key [(t, v) | (k, v) <- sortOn (nodePos . fst) (Map.toList m), Just t <- [scalarText k]]
  Y.Anchor _ _ n -> field key n
  _ -> Nothing

-- | The mapping key that starts at this position.
keyAt :: BL.ByteString -> Y.Pos -> Text
keyAt bytes pos =
  Text.strip . Text.takeWhile (\c -> c /= ':' && c /= '\n') . decodeUtf8Lenient . BL.toStrict $
    BL.drop (fromIntegral (Y.posByteOffset pos)) bytes

-- Decoding ------------------------------------------------------------

type Node = Y.Node Y.Pos

-- | Like 'Either', but '<*>' keeps the problems from both sides, so one
-- pass reports every problem instead of the first.
newtype Decode a = Decode {runDecode :: Either [(Maybe Pos, Text)] a}
  deriving stock (Functor)

instance Applicative Decode where
  pure = Decode . Right
  Decode (Left a) <*> Decode (Left b) = Decode (Left (a <> b))
  Decode (Left a) <*> _ = Decode (Left a)
  Decode (Right f) <*> Decode r = Decode (fmap f r)

-- | Continue only when the first step succeeded.
andThen :: Decode a -> (a -> Decode b) -> Decode b
andThen (Decode r) k = either (Decode . Left) k r

problem :: Pos -> Text -> Decode a
problem pos message = Decode (Left [(Just pos, message)])

toPos :: Y.Pos -> Pos
toPos p = Pos {posLine = Y.posLine p, posColumn = Y.posColumn p + 1}

nodePos :: Node -> Pos
nodePos = toPos . \case
  Y.Scalar p _ -> p
  Y.Mapping p _ _ -> p
  Y.Sequence p _ _ -> p
  Y.Anchor p _ _ -> p

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

-- | A mapping's position and its fields in file order: key, key
-- position, value.
data Fields = Fields Pos [(Text, Pos, Node)]

-- | Decode a mapping whose keys must come from @allowed@. Unknown keys
-- are reported alongside any problems the decoder finds, not instead
-- of them.
withFields :: Text -> [Text] -> Node -> (Fields -> Decode a) -> Decode a
withFields what allowed node decode = case node of
  Y.Mapping p _ m ->
    let entries = sortOn (\(_, kp, _) -> kp) (Map.toList m >>= keyed)
        keyed (k, v) = [(t, nodePos k, v) | Just t <- [scalarText k]]
        badKeys = [problem (nodePos k) (what <> " keys must be strings") | (k, _) <- Map.toList m, scalarText k == Nothing]
        unknown = [problem kp ("unknown field " <> quoted k) | (k, kp, _) <- entries, k `notElem` allowed]
        repeated = repeatedKeys [(k, kp) | (k, kp, _) <- entries]
        -- A nested block mapping starts at its line's first column, so
        -- point at its first key instead.
        start = case entries of
          (_, kp, _) : _ -> kp
          [] -> toPos p
     in decode (Fields start entries) <* sequenceA_ (badKeys <> unknown <> repeated)
  _ -> problem (nodePos node) (what <> " must be a mapping")

-- | Problems for keys that repeat an earlier key, given keys in file
-- order. HsYAML catches most repeats, but not a plain key repeated as a
-- quoted one (@name@ and @"name"@), which the failsafe schema keeps apart.
repeatedKeys :: [(Text, Pos)] -> [Decode ()]
repeatedKeys = go []
  where
    go _ [] = []
    go seen ((k, kp) : rest)
      | k `elem` seen = problem kp ("duplicate key " <> quoted k) : go seen rest
      | otherwise = go (k : seen) rest

lookupField :: Text -> Fields -> Maybe Node
lookupField key (Fields _ fs) = (\(_, _, v) -> v) <$> find (\(k, _, _) -> k == key) fs

required :: Text -> (Text -> Node -> Decode a) -> Fields -> Decode a
required key decode fs@(Fields pos _) =
  maybe (problem pos ("missing required field " <> quoted key)) (decode key) (lookupField key fs)

optional :: Text -> (Text -> Node -> Decode a) -> Fields -> Decode (Maybe a)
optional key decode fs = traverse (decode key) (lookupField key fs)

optionalList :: Text -> (Text -> Node -> Decode a) -> Fields -> Decode [a]
optionalList key decode fs = maybe [] id <$> optional key (list decode) fs

scalarText :: Node -> Maybe Text
scalarText = \case
  Y.Scalar _ (Y.SStr t) -> Just t
  Y.Scalar _ (Y.SUnknown _ t) -> Just t
  Y.Anchor _ _ n -> scalarText n
  _ -> Nothing

text :: Text -> Node -> Decode Text
text key node = case scalarText node of
  Just t | not (Text.null (Text.strip t)) -> pure t
  Just _ -> problem (nodePos node) (quoted key <> " must not be empty")
  Nothing -> problem (nodePos node) (quoted key <> " must be a string")

located :: (Text -> Node -> Decode a) -> Text -> Node -> Decode (Located a)
located decode key node = Located (nodePos node) <$> decode key node

list :: (Text -> Node -> Decode a) -> Text -> Node -> Decode [a]
list decode key = \case
  Y.Sequence _ _ items -> traverse (decode key) items
  node -> problem (nodePos node) (quoted key <> " must be a list")

-- | One of a fixed set of values.
oneOf :: [(Text, a)] -> Text -> Node -> Decode a
oneOf choices key node = text key node `andThen` \t -> case lookup t choices of
  Just a -> pure a
  Nothing ->
    problem (nodePos node) $
      "unknown " <> quoted key <> " value " <> quoted t
        <> " (expected one of: " <> Text.intercalate ", " (map fst choices) <> ")"

-- | A value that must satisfy a rule, described for the error message.
satisfying :: (Text -> Bool) -> Text -> Text -> Node -> Decode Text
satisfying ok rule key node = text key node `andThen` \t ->
  if ok t then pure t else problem (nodePos node) (quoted key <> " " <> rule <> ", got " <> quoted t)

-- Catalog -------------------------------------------------------------

catalog :: Node -> Decode Catalog
catalog root =
  withFields "catalog" ["format", "name", "categories", "components"] root $ \fs ->
    required "format" format fs `andThen` \() ->
      Catalog
        <$> optional "name" (located safeName) fs
        <*> required "categories" categories fs
        <*> required "components" (list (const component)) fs

-- | A name safe to use as a folder name: lowercase letters, digits, and
-- hyphens. Used for the catalog's name and for entry names.
safeName :: Text -> Node -> Decode Text
safeName = satisfying (Text.all (\c -> isAsciiLower c || isDigit c || c == '-')) "must use only lowercase letters, digits, and hyphens"

format :: Text -> Node -> Decode ()
format key node = text key node `andThen` \t ->
  if t == "1"
    then pure ()
    else problem (nodePos node) ("unsupported " <> quoted key <> " " <> quoted t <> " (this version of pantry reads format 1)")

categories :: Text -> Node -> Decode [Located Text]
categories key = \case
  Y.Mapping _ _ m ->
    let entries = sortOn (nodePos . fst) (Map.toList m)
     in traverse category entries
          <* sequenceA_ (repeatedKeys [(t, nodePos k) | (k, _) <- entries, Just t <- [scalarText k]])
  node -> problem (nodePos node) (quoted key <> " must be a mapping")
  where
    category (k, v) = located text "category" k <* text "category description" v

-- Components ----------------------------------------------------------

component :: Node -> Decode Component
component node =
  withFields "entry" componentFields node $ \fs ->
    build
      <$> required "name" (located safeName) fs
      <*> required "type" (oneOf componentTypes) fs
      <*> required "category" (located text) fs
      <*> optionalList "tags" text fs
      <*> (((,) <$> availability fs <*> required "works_with" (located (list (oneOf tools))) fs) `andThen` toolsFor)
      <*> required "invocation" (oneOf invocations) fs
      <*> required "description" text fs
      <*> optionalList "use_when" text fs
      <*> optionalList "requires" (located text) fs
      <*> optionalList "includes" (const include) fs
      <*> optional "caveats" text fs
  where
    build name ty category tags ((avail, src), works) invocation description useWhen requires includes caveats =
      Component name ty category tags avail works invocation description useWhen requires includes caveats src

-- | Stored and referenced entries can be installed, so they must name a
-- tool to install them into. Planned entries may leave the list empty.
toolsFor :: ((Availability, Maybe Source), Located [Tool]) -> Decode ((Availability, Maybe Source), [Tool])
toolsFor (avail, Located pos works) = case (fst avail, works) of
  (Planned, _) -> pure (avail, works)
  (_, []) -> problem pos (quoted "works_with" <> " must name at least one tool for an entry that can be installed")
  _ -> pure (avail, works)

componentFields :: [Text]
componentFields =
  [ "name", "type", "category", "tags", "path", "status", "works_with", "invocation"
  , "description", "use_when", "requires", "includes", "caveats", "source"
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
      <*> required "repo" (satisfying isUrl "must be a full URL such as https://github.com/owner/repo") fs
      <*> required "path" text fs
      <*> optional "commit" (\k n -> CommitHash <$> satisfying isCommit "must be a full 40-character lowercase commit hash" k n) fs
      <*> optional "name" text fs
      <*> optional "note" text fs
  where
    isCommit t = Text.length t == 40 && Text.all (\c -> isDigit c || (isHexDigit c && isAsciiLower c)) t
    isUrl t = case Text.breakOn "://" t of
      (scheme, rest) ->
        not (Text.null scheme)
          && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("+.-" :: String)) scheme
          && not (Text.null (Text.takeWhile (/= '/') (Text.drop 3 rest)))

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
tools = [("claude-code", ClaudeCode), ("codex", Codex), ("cursor", Cursor)]

invocations :: [(Text, Invocation)]
invocations = [("manual", Manual), ("auto", Auto)]

statuses :: [(Text, Status)]
statuses = [("ready", Ready), ("needs-work", NeedsWork)]
