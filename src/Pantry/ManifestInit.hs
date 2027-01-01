-- | Writing a user's first manifest from what is installed, for
-- @pantry manifest init@. See docs/design.md, "The manifest".
module Pantry.ManifestInit
  ( InitResult (..)
  , InitProblem (..)
  , LeftOut (..)
  , initManifest
  ) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text.Encoding qualified as Text
import Pantry.Catalog (Component (..), ComponentType (..), Tool)
import Pantry.Catalogs (CatalogError (..), Dirs (..))
import Pantry.Diagnostic (Diagnostic, Pos (..))
import Pantry.Entries (Entry (..), loadEntries)
import Pantry.Install (Env, Installed (..), ToolFolder (..), qualified, readInstalls, toolFolders)
import Pantry.Manifest
import Pantry.ManifestResolve (CatalogMatch (..), resolveManifest)
import Pantry.ManifestState (Managed (..), addManaged)
import Pantry.Subscriptions (Subscription (..), readSubscriptions)
import System.Directory (createDirectoryIfMissing, doesPathExist, getHomeDirectory, pathIsSymbolicLink, renameFile)
import System.FilePath (takeDirectory)

-- | What 'initManifest' wrote, and the installs it couldn't list.
data InitResult = InitResult
  { initManifestWritten :: Manifest
  , initLeftOut :: [LeftOut]
  -- ^ Sorted by catalog, then entry. These installs stay as they are, and
  -- aren't recorded as coming from the manifest.
  }
  deriving stock (Eq, Show)

-- | An installed entry the manifest can't list. The first name is its
-- @CATALOG/ENTRY@.
data LeftOut
  = -- | The user no longer follows this catalog.
    CatalogNotFollowed Text Text
  | -- | The manifest lists this other @CATALOG/ENTRY@ with the same entry
    -- name, and a manifest can hold only one of them.
    SameEntryName Text Text
  | -- | Its catalog, and another followed catalog at the same place, which
    -- is the one a manifest with that location means.
    SamePlace Text Text Text
  deriving stock (Eq, Show)

-- | Why nothing was written.
data InitProblem
  = -- | Something is already at the manifest's path.
    ManifestExists
  | -- | The subscriptions file can't be read.
    InitLoadFailed CatalogError
  | -- | The manifest wouldn't read back, such as when the install record
    -- holds a name that isn't valid.
    InitInvalid [Diagnostic]
  deriving stock (Eq, Show)

-- | Writes a manifest at this path that lists every install, and records
-- those installs as coming from the manifest. Never replaces a file, or a
-- link even when what it points to is missing. Creates missing folders.
initManifest :: Dirs -> Env -> FilePath -> IO (Either InitProblem InitResult)
initManifest dirs env path = do
  exists <- doesPathExist path
  link <- either noLink id <$> try (pathIsSymbolicLink path)
  if exists || link
    then pure (Left ManifestExists)
    else do
      subscriptions <- readSubscriptions (dirsSubscriptions dirs)
      loaded <- loadEntries dirs
      case (subscriptions, loaded) of
        (Left ds, _) -> pure (Left (InitLoadFailed (SubscriptionsProblems ds)))
        (_, Left err) -> pure (Left (InitLoadFailed err))
        (Right subs, Right (entries, _)) -> do
          found <- map folderTool . fst <$> toolFolders env
          installs <- readInstalls dirs
          home <- getHomeDirectory
          let (wanted, managed, leftOut) = fromInstalls subs entries found installs
              bytes = Text.encodeUtf8 (header <> renderManifestFile wanted)
          case parseManifest path home (BL.fromStrict bytes) of
            Left ds -> pure (Left (InitInvalid ds))
            Right _ -> do
              createDirectoryIfMissing True (takeDirectory path)
              let tmp = path <> ".tmp"
              BS.writeFile tmp bytes
              renameFile tmp path
              -- After the manifest: records without one would let a later
              -- manifest uninstall things the user never listed.
              addManaged dirs managed
              pure (Right (InitResult wanted leftOut))
  where
    noLink :: IOException -> Bool
    noLink _ = False
    header = "# The components you want, written by pantry manifest init.\n"

-- | The manifest for these installs, the record of each install it lists,
-- and the entries left out. Takes the catalogs followed, the entries in
-- them, and the tools found.
fromInstalls :: [Subscription] -> [Entry] -> [Tool] -> [Installed] -> (Manifest, [Managed], [LeftOut])
fromInstalls subs entries found installs =
  ( Manifest
      [c | c <- followed, mcName c `elem` map (fst . fst) listed]
      [ManifestComponent c e (toolsFor c e is) (Pos 0 0) | ((c, e), is) <- listed]
  , [Managed (installedFolder i) (installedCatalog i) (installedEntry i) | (_, is) <- listed, i <- is]
  , leftOut
  )
  where
    grouped :: Map (Text, Text) [Installed]
    grouped = Map.fromListWith (flip (<>)) [((installedCatalog i, installedEntry i), [i]) | i <- installs]
    followed = [ManifestCatalog (subscriptionName s) (subscriptionLocation s) | s <- subs]
    (matches, _, _) = resolveManifest subs (Manifest followed [])

    (listed, leftOut) = go Map.empty (Map.toList grouped)
    -- The catalog of each entry name listed so far comes first.
    go _ [] = ([], [])
    go seen (item@((c, e), _) : rest) = case (Map.lookup c matches, Map.lookup e seen) of
      (Just (Followed name), _) | name /= c -> leave (SamePlace q c name)
      (Just _, Just other) -> leave (SameEntryName q (other <> "/" <> e))
      (Just _, Nothing) -> let (ls, os) = go (Map.insert e c seen) rest in (item : ls, os)
      (Nothing, _) -> leave (CatalogNotFollowed q c)
      where
        q = c <> "/" <> e
        leave o = let (ls, os) = go seen rest in (ls, o : os)

    -- The tools an entry is in, when it would go into another one today.
    -- When its catalog can't be read or no longer has it, any tool found
    -- counts, so a later sync doesn't put it where it never was.
    toolsFor c e is
      | null tools || all (`elem` tools) today = Nothing
      | otherwise = Just tools
      where
        tools = [t | t <- [minBound .. maxBound], Just t `elem` map installedTool is]
        today = case [entryComponent x | x <- entries, qualified x == c <> "/" <> e] of
          x : _
            | componentType x == Cli -> []
            | otherwise -> filter (`elem` componentWorksWith x) found
          [] -> found
