-- | Matches the catalogs in a manifest to the catalogs the user follows,
-- by location rather than by name. See docs/design.md, "The manifest".
module Pantry.ManifestResolve
  ( CatalogMatch (..)
  , ResolvedComponent (..)
  , resolveManifest
  , sameLocation
  , freeName
  ) where

import Data.List (find, mapAccumL, partition)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Manifest (Manifest (..), ManifestCatalog (..), ManifestComponent (..))
import Pantry.Subscriptions (Location (..), Subscription (..))
import System.FilePath (dropTrailingPathSeparator, normalise)

-- | How a catalog in the manifest relates to the ones the user follows.
data CatalogMatch
  = -- | The user follows it, under this local name.
    Followed Text
  | -- | The user doesn't follow it: a free local name to add it under, and
    -- its location.
    ToFollow Text Location
  | -- | The manifest names a ref, and the user follows another: the local
    -- name, the manifest's ref, and the subscription's ref.
    RefConflict Text (Maybe Text) (Maybe Text)
  deriving stock (Eq, Show)

-- | A component, and the local name of the catalog it comes from.
data ResolvedComponent = ResolvedComponent
  { rcComponent :: ManifestComponent
  , rcLocalName :: Text
  -- ^ The local catalog name, once the catalog is followed.
  }
  deriving stock (Eq, Show)

-- | The match for each catalog, by the manifest's short name. Then the
-- components whose catalog is followed or can be, and the components whose
-- catalog has a 'RefConflict', both in manifest order.
--
-- Every component's catalog must be in 'manifestCatalogs', as
-- 'Pantry.Manifest.parseManifest' makes sure. A component that breaks this
-- is in neither list.
resolveManifest
  :: [Subscription]
  -> Manifest
  -> (Map Text CatalogMatch, [ResolvedComponent], [ResolvedComponent])
resolveManifest subs m = (matches, map snd usable, map snd conflicted)
  where
    matches = matchCatalogs subs (manifestCatalogs m)
    (conflicted, usable) =
      partition
        (isConflict . fst)
        [ (match, ResolvedComponent c (localName match))
        | c <- manifestComponents m
        , Just match <- [Map.lookup (compCatalog c) matches]
        ]
    isConflict = \case
      RefConflict {} -> True
      _ -> False

localName :: CatalogMatch -> Text
localName = \case
  Followed name -> name
  ToFollow name _ -> name
  RefConflict name _ _ -> name

matchCatalogs :: [Subscription] -> [ManifestCatalog] -> Map Text CatalogMatch
matchCatalogs subs cats =
  Map.fromList ([(mcName c, match) | (c, Just match) <- looked] <> concat follows)
  where
    looked = [(c, followedMatch subs (mcLocation c)) | c <- cats]
    groups = groupSame [c | (c, Nothing) <- looked]
    subNames = map subscriptionName subs
    -- A new catalog keeps its short name when that's free, so a renamed one
    -- avoids every short name still to be added as well.
    reserved = subNames <> [mcName c | (c, _) <- groups]
    (_, follows) = mapAccumL follow reserved groups
    follow taken (c, same) = (name : taken, [(mcName x, ToFollow name (mcLocation c)) | x <- c : same])
      where
        name
          | mcName c `elem` subNames = freeName taken (mcName c)
          | otherwise = mcName c

-- | The subscription for a location, if there is one. When several have the
-- location, one with the same ref wins. A manifest that names no ref accepts
-- the ref the user follows.
followedMatch :: [Subscription] -> Location -> Maybe CatalogMatch
followedMatch subs loc = case find ((== ref) . locationRef . subscriptionLocation) candidates of
  Just s -> Just (Followed (subscriptionName s))
  Nothing -> other <$> listToMaybe candidates
  where
    ref = locationRef loc
    candidates = filter (sameLocation loc . subscriptionLocation) subs
    other s = case ref of
      Nothing -> Followed (subscriptionName s)
      Just _ -> RefConflict (subscriptionName s) ref (locationRef (subscriptionLocation s))

-- | Groups catalogs with the same location and ref, so each is followed
-- once: the first of each group, and the others.
groupSame :: [ManifestCatalog] -> [(ManifestCatalog, [ManifestCatalog])]
groupSame [] = []
groupSame (c : rest) = (c, same) : groupSame others
  where
    (same, others) = partition (sameCatalog (mcLocation c) . mcLocation) rest
    sameCatalog a b = sameLocation a b && locationRef a == locationRef b

locationRef :: Location -> Maybe Text
locationRef = \case
  GitUrl _ ref -> ref
  LocalPath _ -> Nothing

-- | Whether two locations are the same place. Git URLs are compared without
-- a trailing @/@ or @.git@, and paths once normalised. Refs aren't compared.
sameLocation :: Location -> Location -> Bool
sameLocation (GitUrl a _) (GitUrl b _) = trimUrl a == trimUrl b
  where
    trimUrl u =
      let trimmed = Text.dropWhileEnd (== '/') u
       in fromMaybe trimmed (Text.stripSuffix ".git" trimmed)
sameLocation (LocalPath a) (LocalPath b) = tidy a == tidy b
  where
    tidy = dropTrailingPathSeparator . normalise
sameLocation _ _ = False

-- | The preferred name when it isn't taken, or else the first free one of
-- @name-2@, @name-3@, and so on.
freeName :: [Text] -> Text -> Text
freeName taken name = go (2 :: Int) name
  where
    go n candidate
      | candidate `elem` taken = go (n + 1) (name <> "-" <> Text.pack (show n))
      | otherwise = candidate
