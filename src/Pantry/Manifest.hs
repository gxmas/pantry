-- | The manifest file: the components a user wants, and the catalogs they
-- come from. See docs/manifest-proposal.md.
module Pantry.Manifest
  ( Manifest (..)
  , ManifestCatalog (..)
  , ManifestComponent (..)
  , manifestFile
  , readManifest
  , parseManifest
  ) where

import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Foldable (sequenceA_, traverse_)
import Data.List (nubBy, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.YAML qualified as Y
import Pantry.Catalog (Tool, toolName)
import Pantry.Diagnostic (Diagnostic (..), Pos (..))
import Pantry.Subscriptions (Location (..))
import Pantry.Yaml
import System.Directory
  ( XdgDirectory (XdgConfig)
  , doesFileExist
  , getHomeDirectory
  , getXdgDirectory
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
  where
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
