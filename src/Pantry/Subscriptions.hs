-- | The subscriptions file: which catalogs the user follows, and where
-- each one lives. See docs/subscriptions.md.
module Pantry.Subscriptions
  ( Subscription (..)
  , Location (..)
  , defaultSubscriptions
  , readSubscriptions
  , subscriptionsFile
  ) where

import Data.Bifunctor (first)
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.YAML qualified as Y
import Pantry.Diagnostic (Diagnostic (..))
import Pantry.Yaml
import System.Directory
  ( XdgDirectory (XdgConfig)
  , createDirectoryIfMissing
  , doesFileExist
  , getHomeDirectory
  , getXdgDirectory
  )
import System.FilePath (isAbsolute, takeDirectory, (</>))

-- | One catalog the user follows.
data Subscription = Subscription
  { subscriptionName :: Text
  , subscriptionLocation :: Location
  }
  deriving stock (Eq, Show)

-- | Where a catalog lives.
data Location
  = -- | A git repository, and the branch or tag to follow. 'Nothing'
    -- follows the repository's default branch.
    GitUrl Text (Maybe Text)
  | -- | A catalog directory on this machine, read in place. Always an
    -- absolute path: a leading @~/@ in the file is expanded.
    LocalPath FilePath
  deriving stock (Eq, Show)

-- | What the file holds on first run: the official catalog, following
-- @main@.
defaultSubscriptions :: [Subscription]
defaultSubscriptions =
  [Subscription "official" (GitUrl "https://github.com/gxmas/pantry-catalog" (Just "main"))]

-- | Read the subscriptions file at this path, sorted by name. When the
-- file doesn't exist, writes the default file there, creating missing
-- directories, and returns 'defaultSubscriptions'. Returns every problem
-- found when the file is invalid.
readSubscriptions :: FilePath -> IO (Either [Diagnostic] [Subscription])
readSubscriptions path = do
  exists <- doesFileExist path
  if not exists
    then do
      createDirectoryIfMissing True (takeDirectory path)
      Text.writeFile path defaultFile
      pure (Right defaultSubscriptions)
    else do
      bytes <- BL.readFile path
      home <- getHomeDirectory
      let toDiagnostics = map (\(pos, message) -> Diagnostic path pos message) . sortOn fst
      pure . first toDiagnostics . fmap (sortOn subscriptionName) $
        decodeDocument "catalogs.yaml" bytes >>= runDecode . subscriptions home

-- | The text written on first run. Reads back as 'defaultSubscriptions'.
defaultFile :: Text
defaultFile =
  Text.unlines
    [ "format: 1"
    , "catalogs:"
    , "  official:"
    , "    url: https://github.com/gxmas/pantry-catalog"
    , "    ref: main"
    ]

subscriptions :: FilePath -> Node -> Decode [Subscription]
subscriptions home root =
  withFields "subscriptions file" ["format", "catalogs"] root $ \fs ->
    withFormat fs (required "catalogs" (catalogs home) fs)

catalogs :: FilePath -> Text -> Node -> Decode [Subscription]
catalogs home key = \case
  Y.Mapping _ _ m ->
    let entries = sortOn (nodePos . fst) (Map.toList m)
        names = [(t, nodePos k) | (k, _) <- entries, Just t <- [scalarText k]]
     in traverse catalog entries <* sequenceA (repeatedKeys names)
  node -> problem (nodePos node) (quoted key <> " must be a mapping")
  where
    catalog (k, v) = Subscription <$> safeName "catalog name" k <*> location home v

-- | Exactly one of @url@ (with an optional @ref@) or @path@.
location :: FilePath -> Node -> Decode Location
location home node =
  withFields "catalog" ["url", "ref", "path"] node $ \fs@(Fields start entries) ->
    inputs fs `andThen` \case
      (Just u, ref, Nothing) -> pure (GitUrl u (locValue <$> ref))
      (Nothing, Nothing, Just p) -> LocalPath <$> expand p
      (Nothing, Just ref, Just p) ->
        -- Point at the key, as for an unknown field.
        let refKey = case [kp | ("ref", kp, _) <- entries] of
              kp : _ -> kp
              [] -> locPos ref
         in problem refKey (quoted "ref" <> " isn't allowed with " <> quoted "path") <* expand p
      (Just _, _, Just p) -> problem (locPos p) ("a catalog has either " <> quoted "url" <> " or " <> quoted "path" <> ", not both")
      (Nothing, _, Nothing) -> problem start ("a catalog needs a " <> quoted "url" <> " or a " <> quoted "path")
  where
    inputs fs =
      (,,)
        <$> optional "url" gitUrl fs
        <*> optional "ref" (located text) fs
        <*> optional "path" (located text) fs
    expand (Located pos p)
      | Just rest <- Text.stripPrefix "~/" p = pure (home </> Text.unpack rest)
      | isAbsolute (Text.unpack p) = pure (Text.unpack p)
      | otherwise = problem pos (quoted "path" <> " must be absolute or start with ~/, got " <> quoted p)

-- | @$XDG_CONFIG_HOME/pantry/catalogs.yaml@, or the XDG default when the
-- variable isn't set.
subscriptionsFile :: IO FilePath
subscriptionsFile = (</> "catalogs.yaml") <$> getXdgDirectory XdgConfig "pantry"
