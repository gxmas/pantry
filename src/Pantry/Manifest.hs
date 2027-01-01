-- | The manifest file: the components a user wants, and the catalogs they
-- come from. See docs/design.md, "The manifest", and for the file's
-- fields docs/installs.md, "The manifest".
module Pantry.Manifest
  ( Manifest (..)
  , ManifestCatalog (..)
  , ManifestComponent (..)
  , manifestFile
  , readManifest
  , parseManifest

    -- * Editing the file
  , renderManifestFile
  , emptyManifestText
  , appendManifestCatalog
  , appendManifestComponent
  , replaceManifestComponent
  , deleteManifestComponent
  , editManifest
  ) where

import Control.Monad (guard)
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAlphaNum, isAscii, isPrint, isSpace, ord)
import Data.Foldable (sequenceA_, traverse_)
import Data.List (find, nubBy, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.YAML qualified as Y
import Numeric (showHex)
import Pantry.Catalog (Tool, toolName)
import Pantry.Diagnostic (Diagnostic (..), Pos (..))
import Pantry.Subscriptions (Location (..))
import Pantry.Yaml
import System.Directory
  ( XdgDirectory (XdgConfig)
  , canonicalizePath
  , doesFileExist
  , getHomeDirectory
  , getXdgDirectory
  , renameFile
  )
import System.FilePath (isAbsolute, (</>))

-- | What the user wants installed.
data Manifest = Manifest
  { manifestCatalogs :: [ManifestCatalog]
  -- ^ Sorted by short name.
  , manifestComponents :: [ManifestComponent]
  -- ^ In file order, each @CATALOG/ENTRY@ once.
  }
  deriving stock (Eq, Show)

-- | A catalog the manifest takes entries from.
data ManifestCatalog = ManifestCatalog
  { mcName :: Text
  -- ^ The short name, which means something only in this file.
  , mcLocation :: Location
  }
  deriving stock (Eq, Show)

-- | One entry the user wants.
data ManifestComponent = ManifestComponent
  { compCatalog :: Text
  -- ^ A short name from 'manifestCatalogs'.
  , compEntry :: Text
  , compTools :: Maybe [Tool]
  -- ^ 'Nothing' means every tool found.
  , compPos :: Pos
  -- ^ Where the item starts, for messages.
  }
  deriving stock (Eq, Show)

-- | @$XDG_CONFIG_HOME/pantry/manifest.yaml@, or the XDG default when the
-- variable isn't set.
manifestFile :: IO FilePath
manifestFile = (</> "manifest.yaml") <$> getXdgDirectory XdgConfig "pantry"

-- | Read the manifest at this path. 'Nothing' when the file doesn't
-- exist, and never creates it. Returns every problem found when the file
-- is invalid.
readManifest :: FilePath -> IO (Either [Diagnostic] (Maybe Manifest))
readManifest path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right Nothing)
    else do
      -- Strict, so a later write to the file never finds it still open.
      bytes <- BL.fromStrict <$> BS.readFile path
      home <- getHomeDirectory
      pure (Just <$> parseManifest path home bytes)

-- | Parse the contents of a manifest. The first argument is the file's
-- path, for diagnostics. The second is the home directory, for expanding
-- @~/@.
parseManifest :: FilePath -> FilePath -> BL.ByteString -> Either [Diagnostic] Manifest
parseManifest path home bytes =
  first toDiagnostics $
    decodeDocument "manifest.yaml" bytes >>= runDecode . manifest home
  where
    toDiagnostics = map (\(pos, message) -> Diagnostic path pos message) . sortOn fst

-- | An unknown @format@ is checked before anything else and is then the
-- only problem reported. 'withFormat' alone would still report unknown
-- top-level fields, which a newer format may define.
manifest :: FilePath -> Node -> Decode Manifest
manifest home root = traverse_ (format "format") (field "format" root) `andThen` \() ->
  withFields "manifest" ["format", "catalogs", "components"] root $ \fs ->
    withFormat fs $
      Manifest
        <$> required "catalogs" (catalogs home) fs
        <*> required "components" (components (declaredNames root)) fs

-- Catalogs ------------------------------------------------------------

catalogs :: FilePath -> Text -> Node -> Decode [ManifestCatalog]
catalogs home key = \case
  Y.Mapping _ _ m ->
    let entries = sortOn (nodePos . fst) (Map.toList m)
        names = [(t, nodePos k) | (k, _) <- entries, Just t <- [scalarText k]]
     in sortOn mcName <$> traverse catalog entries <* sequenceA_ (repeatedKeys names)
  node -> problem (nodePos node) (quoted key <> " must be a mapping")
  where
    catalog (k, v) = ManifestCatalog <$> safeName "catalog name" k <*> location home v

-- | The short names under @catalogs@, including ones with a problem of
-- their own, so one mistake there isn't reported again for every
-- component that uses the name. 'Nothing' when there is no mapping to
-- take names from.
declaredNames :: Node -> Maybe [Text]
declaredNames root = case field "catalogs" root of
  Just (Y.Mapping _ _ m) -> Just (mapMaybe scalarText (Map.keys m))
  _ -> Nothing

-- | A URL, or a block with exactly one of @url@ (with an optional @ref@)
-- and @path@. The block follows the rules of the subscriptions file.
location :: FilePath -> Node -> Decode Location
location home node = case node of
  Y.Mapping {} -> withFields "catalog" ["url", "ref", "path"] node block
  _ | Just _ <- scalarText node -> (`GitUrl` Nothing) <$> gitUrl "catalog location" node
  _ -> problem (nodePos node) "a catalog must be a URL or a mapping"
  where
    block fs@(Fields start entries) =
      -- Each case also checks the values it can't use, so one run reports
      -- every problem.
      case (find' "url", find' "ref", find' "path") of
        (Just _, _, Nothing) -> GitUrl <$> required "url" gitUrl fs <*> ref
        (Nothing, Nothing, Just _) -> LocalPath <$> path
        (Nothing, Just (refKey, _), Just _) ->
          problem refKey (quoted "ref" <> " isn't allowed with " <> quoted "path") <* ref <* path
        (Just _, _, Just (_, p)) ->
          problem (nodePos p) ("a catalog has either " <> quoted "url" <> " or " <> quoted "path" <> ", not both")
            <* optional "url" gitUrl fs
            <* ref
            <* path
        (Nothing, _, Nothing) ->
          problem start ("a catalog needs a " <> quoted "url" <> " or a " <> quoted "path") <* ref
      where
        find' key = lookup key [(k, (kp, v)) | (k, kp, v) <- entries]
        ref = optional "ref" text fs
        path = required "path" (absolutePath home) fs

-- | An absolute path, with a leading @~/@ expanded.
absolutePath :: FilePath -> Text -> Node -> Decode FilePath
absolutePath home key node = text key node `andThen` \p ->
  case Text.stripPrefix "~/" p of
    Just rest -> pure (home </> Text.unpack rest)
    Nothing
      | isAbsolute (Text.unpack p) -> pure (Text.unpack p)
      | otherwise -> problem (nodePos node) (quoted key <> " must be absolute or start with ~/, got " <> quoted p)

-- Components ----------------------------------------------------------

components :: Maybe [Text] -> Text -> Node -> Decode [ManifestComponent]
components declared key = \case
  Y.Sequence _ _ items ->
    nubBy sameEntry <$> traverse (component declared) items
      <* sequenceA_ (clashes (mapMaybe (itemName declared) items))
  node -> problem (nodePos node) (quoted key <> " must be a list")

sameEntry :: ManifestComponent -> ManifestComponent -> Bool
sameEntry a b = (compCatalog a, compEntry a) == (compCatalog b, compEntry b)

component :: Maybe [Text] -> Node -> Decode ManifestComponent
component declared node = case node of
  Y.Mapping {} ->
    withFields "component" ["name", "tools"] node $ \fs@(Fields start _) ->
      build start
        <$> required "name" (componentName declared) fs
        <*> optional "tools" (list (oneOf toolNames)) fs
  _ | Just _ <- scalarText node -> (\name -> build (nodePos node) name Nothing) <$> componentName declared "component" node
  _ -> problem (nodePos node) "a component must be CATALOG/ENTRY or a mapping"
  where
    build pos (catalog, entry) wanted = ManifestComponent catalog entry wanted pos
    toolNames = [(toolName t, t) | t <- [minBound .. maxBound]]

-- | @CATALOG/ENTRY@, where the manifest declares CATALOG. With no names
-- to check against, any CATALOG is accepted, because the problem with
-- @catalogs@ is already reported.
componentName :: Maybe [Text] -> Text -> Node -> Decode (Text, Text)
componentName declared key node = text key node `andThen` \t ->
  case Text.splitOn "/" t of
    [catalog, entry]
      | not (Text.null catalog) && isSafeName entry ->
          if maybe True (catalog `elem`) declared
            then pure (catalog, entry)
            else problem (nodePos node) ("catalog " <> quoted catalog <> " in " <> quoted t <> " isn't listed under " <> quoted "catalogs")
    _ ->
      problem (nodePos node) $
        quoted key <> " must be CATALOG/ENTRY, with ENTRY made of lowercase letters, digits, and hyphens, got " <> quoted t

-- | The name an item gives, when that name is valid, whatever else is
-- wrong with the item.
itemName :: Maybe [Text] -> Node -> Maybe (Located (Text, Text))
itemName declared node = do
  name <- case node of
    Y.Mapping {} -> field "name" node
    _ -> Just node
  either (const Nothing) Just (runDecode (located (componentName declared) "name" name))

-- | Problems for entries that share a name with an earlier entry from
-- another catalog, since both would install into the same folder.
clashes :: [Located (Text, Text)] -> [Decode ()]
clashes = go Map.empty
  where
    go _ [] = []
    go seen (Located pos (catalog, entry) : rest) = case Map.lookup entry seen of
      Nothing -> go (Map.insert entry (catalog, pos) seen) rest
      Just (other, otherPos)
        | other == catalog -> go seen rest
        | otherwise ->
            problem pos
              ( quoted (catalog <> "/" <> entry) <> " has the same entry name as "
                  <> quoted (other <> "/" <> entry) <> " on line " <> Text.pack (show (posLine otherPos))
                  <> ", and only one of them can be installed"
              )
              : go seen rest

-- Rendering -----------------------------------------------------------

-- | A whole manifest file. Reads back as the same manifest, apart from
-- each 'compPos'.
renderManifestFile :: Manifest -> Text
renderManifestFile m =
  Text.unlines $
    "format: 1"
      : section "catalogs:" "{}" (concatMap (renderCatalog 2 2) (manifestCatalogs m))
        <> section "components:" "[]" (concatMap (renderComponent 2) (manifestComponents m))
  where
    section key empty ls
      | null ls = [key <> " " <> empty]
      | otherwise = key : ls

-- | A manifest that lists nothing.
emptyManifestText :: Text
emptyManifestText = renderManifestFile (Manifest [] [])

-- | The lines for one catalog, with the name indented by the first number
-- and any fields by the first plus the second.
renderCatalog :: Int -> Int -> ManifestCatalog -> [Text]
renderCatalog indent step (ManifestCatalog name loc) = case loc of
  GitUrl u Nothing -> [key <> " " <> scalar u]
  GitUrl u (Just ref) -> [key, pair "url" u, pair "ref" ref]
  LocalPath p -> [key, pair "path" (Text.pack p)]
  where
    key = pad indent <> scalar name <> ":"
    pair k v = pad (indent + step) <> k <> ": " <> scalar v

-- | The lines for one component, with the dash indented by this much.
renderComponent :: Int -> ManifestComponent -> [Text]
renderComponent indent c = case compTools c of
  Nothing -> [pad indent <> "- " <> name]
  Just ts -> [pad indent <> "- name: " <> name, pad (indent + 2) <> "tools: " <> renderTools ts]
  where
    name = scalar (compCatalog c <> "/" <> compEntry c)

renderTools :: [Tool] -> Text
renderTools ts = "[" <> Text.intercalate ", " (map toolName ts) <> "]"

pad :: Int -> Text
pad n = Text.replicate n " "

-- | A YAML scalar for this text: plain when it's clearly safe,
-- double-quoted otherwise.
scalar :: Text -> Text
scalar t
  | plainSafe = t
  | otherwise = "\"" <> Text.concatMap escape t <> "\""
  where
    plainSafe =
      maybe False (\(c, _) -> word c || c == '/') (Text.uncons t)
        && Text.all (\c -> word c || c `elem` ("-._~/:+@=" :: String)) t
        && not (":" `Text.isSuffixOf` t)
    word c = isAscii c && isAlphaNum c
    escape c
      | c `elem` ("\"\\" :: String) = Text.pack ['\\', c]
      | isPrint c = Text.singleton c
      | otherwise = "\\U" <> Text.justifyRight 8 '0' (Text.pack (showHex (ord c) ""))

-- Editing -------------------------------------------------------------

-- | Change the manifest at this path. The first function gives the
-- manifest wanted, and the second makes the same change to the file's
-- text. When the edited text doesn't read back as the manifest wanted, or
-- the second function returns 'Nothing', the whole file is rewritten with
-- 'renderManifestFile', which drops comments.
--
-- Writes nothing when the file is missing or has problems, when the
-- manifest wanted isn't valid, or when it's the one the file already
-- holds. 'compPos' is ignored throughout.
--
-- The new text goes to a file beside the old one that is then renamed over
-- it, so a crash never leaves half a file. When the path is a symbolic
-- link, the file it points to is replaced and the link stays.
editManifest :: FilePath -> (Manifest -> Manifest) -> (Text -> Maybe Text) -> IO (Either [Diagnostic] ())
editManifest path change edit = do
  exists <- doesFileExist path
  if not exists
    then pure (Left [Diagnostic path Nothing "the manifest doesn't exist"])
    else do
      bytes <- BS.readFile path
      home <- getHomeDirectory
      let parse = parseManifest path home . BL.fromStrict
      case parse bytes of
        Left problems -> pure (Left problems)
        Right old
          | wanted `sameManifest` old -> pure (Right ())
          | Just new <- edit (Text.decodeUtf8Lenient bytes)
          , Right m <- parse (Text.encodeUtf8 new)
          , m `sameManifest` wanted ->
              Right <$> write new
          | otherwise -> case parse (Text.encodeUtf8 rendered) of
              -- The positions are in text that is never written.
              Left problems -> pure (Left [d {diagnosticPos = Nothing} | d <- problems])
              Right m
                | m `sameManifest` wanted -> Right <$> write rendered
                | otherwise -> pure (Left [Diagnostic path Nothing "the changed manifest doesn't read back the same, so it wasn't written"])
          where
            wanted = change old
            rendered = renderManifestFile wanted
  where
    write new = do
      target <- canonicalizePath path
      let tmp = target <> ".tmp"
      -- UTF-8 whatever the locale, since that is how it is read.
      BS.writeFile tmp (Text.encodeUtf8 new)
      renameFile tmp target

-- | Whether two manifests ask for the same things: equal apart from
-- positions, the order of the catalogs, and later copies of an entry.
sameManifest :: Manifest -> Manifest -> Bool
sameManifest a b = plain a == plain b
  where
    plain (Manifest cs ps) =
      (sortOn mcName cs, [(compCatalog p, compEntry p, compTools p) | p <- nubBy sameEntry ps])

-- | Add a catalog after the last one, leaving every other line as it was.
-- 'Nothing' when the file's layout doesn't allow it, such as catalogs
-- written in flow style. The caller checks the result by parsing it, as
-- for every edit here.
appendManifestCatalog :: ManifestCatalog -> Text -> Maybe Text
appendManifestCatalog c = overLines $ \ls -> do
  s <- findSection "catalogs" "{}" ls
  let entries = filter (not . ignorable) (sectionBody s)
      indent = maybe 2 indentOf (firstOf entries)
      step = maybe 2 (subtract indent) (find (> indent) (map indentOf entries))
  guard (not (any ("{" `Text.isPrefixOf`) (Text.stripStart <$> firstOf entries)))
  pure (joinSection s {sectionBody = sectionBody s <> renderCatalog indent step c})

-- | Add a component after the last one, leaving every other line as it
-- was. 'Nothing' when the file's layout doesn't allow it.
appendManifestComponent :: ManifestComponent -> Text -> Maybe Text
appendManifestComponent c = overLines $ \ls -> do
  s <- findSection "components" "[]" ls
  items <- splitItems (sectionBody s)
  let indent = maybe 2 (indentOf . itemFirst) (firstOf items)
  pure (joinSection s {sectionBody = sectionBody s <> renderComponent indent c})

-- | Give the component with this catalog and entry these tools, leaving
-- every other line as it was. Where the component's own layout allows, only
-- its tools change, and its comments stay. An entry listed twice has its
-- first copy changed, the one that counts. 'Nothing' when the component
-- isn't found or the file's layout doesn't allow it.
replaceManifestComponent :: ManifestComponent -> Text -> Maybe Text
replaceManifestComponent c = overLines $ \ls -> do
  (s, items) <- namedItems ls
  (before, (_, item) : after) <- Just (break ((== Just name) . fst) items)
  let with new =
        joinSection s {sectionBody = concatMap (itemLines . snd) before <> itemLeading item <> new <> concatMap (itemLines . snd) after}
      whole = case renderComponent (indentOf (itemFirst item)) c of
        l : rest -> (l <> snd (splitComment (itemFirst item))) : rest
        [] -> []
  case with <$> setTools (compTools c) item of
    Just new | toolsIn new == Just (compTools c) -> pure new
    _ -> pure (with whole)
  where
    name = (compCatalog c, compEntry c)
    toolsIn ls = do
      nodes <- componentNodes ls
      node <- find ((== Just name) . nodeName) nodes
      either (const Nothing) (Just . compTools) (runDecode (component Nothing node))

-- | Remove every copy of a component, given its catalog and entry, leaving
-- every other line as it was. Comments above it stay. 'Nothing' when the
-- component isn't found or the file's layout doesn't allow it.
deleteManifestComponent :: Text -> Text -> Text -> Maybe Text
deleteManifestComponent catalog entry = overLines $ \ls -> do
  (s, items) <- namedItems ls
  let isTarget (name, _) = name == Just (catalog, entry)
      keep i = if isTarget i then itemLeading (snd i) else itemLines (snd i)
      kept = s {sectionBody = concatMap keep items}
  guard (any isTarget items)
  pure (joinSection (if all isTarget items then kept {sectionValue = " []"} else kept))

-- Lines ---------------------------------------------------------------

-- | Edit a file as a list of lines. Lines that stay keep their exact
-- bytes, and so does the end of the file. With CRLF line ends throughout,
-- new lines get them too.
overLines :: ([Text] -> Maybe [Text]) -> Text -> Maybe Text
overLines f file
  | crlf lf == file = crlf <$> edit lf
  | otherwise = edit file
  where
    lf = Text.replace "\r\n" "\n" file
    crlf = Text.replace "\n" "\r\n"
    edit = fmap (Text.intercalate "\n") . f . Text.splitOn "\n"

-- | The file split around one top-level key.
data Section = Section
  { sectionBefore :: [Text]
  , sectionKey :: Text
  -- ^ The key's line, through the colon.
  , sectionValue :: Text
  -- ^ What to write after the colon: nothing, or an empty list.
  , sectionComment :: Text
  -- ^ The rest of the key's line, with the space before it.
  , sectionBody :: [Text]
  -- ^ The lines under the key, through the last that isn't blank or a
  -- comment.
  , sectionAfter :: [Text]
  }

joinSection :: Section -> [Text]
joinSection s =
  sectionBefore s <> [sectionKey s <> sectionValue s <> sectionComment s] <> sectionBody s <> sectionAfter s

-- | Find a top-level key whose value is on the lines below it, or is the
-- given empty value, which is dropped to make room for lines. 'Nothing'
-- when the key has another value on its own line, or isn't found.
findSection :: Text -> Text -> [Text] -> Maybe Section
findSection key empty ls = do
  (before, header : rest) <- Just (break (isKey key) ls)
  let (code, comment) = splitComment header
      (name, colonValue) = Text.breakOn ":" code
      value = Text.drop 1 colonValue
      (under, next) = break topLevel rest
      (body, trailing) = splitTrailing under
  guard (Text.filter (not . isSpace) value `elem` ["", empty])
  pure (Section before (name <> ":") "" comment body (trailing <> next))
  where
    -- A list may sit at the same indent as its key.
    topLevel l = not (ignorable l) && indentOf l == 0 && not (isItem l)

-- | One item of @components@.
data Item = Item
  { itemLeading :: [Text]
  -- ^ Blank lines and comments above it.
  , itemFirst :: Text
  -- ^ The line with the dash.
  , itemRest :: [Text]
  }

itemLines :: Item -> [Text]
itemLines i = itemLeading i <> (itemFirst i : itemRest i)

-- | Split the lines of a block list into its items. 'Nothing' when they
-- aren't one.
splitItems :: [Text] -> Maybe [Item]
splitItems body = go body
  where
    indent = maybe 0 indentOf (find (not . ignorable) body)
    go ls = case span ignorable ls of
      (_, []) -> Just []
      (leading, l : more)
        | isItem l && indentOf l == indent ->
            let (inside, next) = break (\x -> not (ignorable x) && indentOf x <= indent) more
                (own, trailing) = splitTrailing inside
             in (Item leading l own :) <$> go (trailing <> next)
        | otherwise -> Nothing

-- | The @components@ section, and its items with the name each one gives.
-- The names come from the YAML parser, so quotes and key order don't
-- matter.
namedItems :: [Text] -> Maybe (Section, [(Maybe (Text, Text), Item)])
namedItems ls = do
  s <- findSection "components" "[]" ls
  items <- splitItems (sectionBody s)
  nodes <- componentNodes ls
  guard (length nodes == length items)
  pure (s, zip (map nodeName nodes) items)

componentNodes :: [Text] -> Maybe [Node]
componentNodes ls =
  case field "components" <$> decodeDocument "manifest.yaml" (BL.fromStrict (Text.encodeUtf8 (Text.unlines ls))) of
    Right (Just (Y.Sequence _ _ nodes)) -> Just nodes
    _ -> Nothing

nodeName :: Node -> Maybe (Text, Text)
nodeName = fmap locValue . itemName Nothing

-- | An item's lines with its tools changed and the rest kept, when it's a
-- name on one line or a block. The caller checks the result by parsing it.
setTools :: Maybe [Tool] -> Item -> Maybe [Text]
setTools wanted item
  | Text.null content || "{" `Text.isPrefixOf` content = Nothing
  | any (`isKey` content) ["name", "tools"] = withDash =<< blockTools
  | Just ts <- wanted = Just (Text.take column l <> "name: " <> content : itemRest item <> [toolsLine ts])
  | otherwise = Just (l : itemRest item)
  where
    l = itemFirst item
    dash = indentOf l
    content = Text.stripStart (Text.drop (dash + 1) l)
    column = Text.length l - Text.length content
    toolsLine ts = pad column <> "tools: " <> renderTools ts

    -- The block's lines without the dash, so every key looks the same.
    block = (pad column <> content) : itemRest item
    (before, fromTools) = break (\x -> indentOf x == column && isKey "tools" (Text.stripStart x)) block
    blockTools = case (fromTools, wanted) of
      ([], Nothing) -> Just block
      ([], Just ts) -> Just (block <> [toolsLine ts])
      (key : more, _) ->
        let (value, next) = break (\x -> not (ignorable x) && not (inTools x)) more
            (_, trailing) = splitTrailing value
            (code, comment) = splitComment key
            new = [Text.takeWhile (/= ':') code <> ": " <> renderTools ts <> comment | Just ts <- [wanted]]
         in Just (before <> new <> trailing <> next)
    inTools x = indentOf x > column || (indentOf x == column && isItem x)

    -- The dash goes on the first key left, which may not be the same one.
    withDash ls = case break (not . ignorable) ls of
      (leading, x : rest) -> Just (leading <> (Text.take dash x <> "-" <> Text.drop (dash + 1) x : rest))
      (_, []) -> Nothing

-- | Split a line before its trailing comment and the space around it. Not
-- for lines with a URL or a path, whose quoted text may hold @ #@.
splitComment :: Text -> (Text, Text)
splitComment l = (Text.stripEnd code, Text.takeWhileEnd isSpace code <> comment)
  where
    (code, comment) = Text.breakOn " #" l

-- | Whether the line starts with this mapping key, plain or quoted.
isKey :: Text -> Text -> Bool
isKey key l = Text.isPrefixOf ":" afterKey && Text.stripEnd name `elem` [key, "\"" <> key <> "\"", "'" <> key <> "'"]
  where
    (name, afterKey) = Text.breakOn ":" l

-- | Whether the line starts an item of a block list.
isItem :: Text -> Bool
isItem l = let s = Text.strip l in s == "-" || "- " `Text.isPrefixOf` s

-- | Split off the blank lines and comments at the end.
splitTrailing :: [Text] -> ([Text], [Text])
splitTrailing ls = (reverse rest, reverse trailing)
  where
    (trailing, rest) = span ignorable (reverse ls)

-- | A blank line or a comment.
ignorable :: Text -> Bool
ignorable l = let s = Text.strip l in Text.null s || "#" `Text.isPrefixOf` s

indentOf :: Text -> Int
indentOf = Text.length . Text.takeWhile (== ' ')

firstOf :: [a] -> Maybe a
firstOf = find (const True)
