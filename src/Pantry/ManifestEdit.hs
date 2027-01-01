-- | Keeping the manifest in step with @pantry install@ and
-- @pantry uninstall@. See docs/design.md, "The manifest".
--
-- Both functions run after the install or uninstall succeeded, so a
-- problem with the manifest is a warning and never an error. Without a
-- manifest file they do nothing, and they never create one.
module Pantry.ManifestEdit
  ( ManifestResult (..)
  , manifestAfterInstall
  , manifestAfterUninstall
  ) where

import Control.Exception (IOException, try)
import Control.Monad (foldM)
import Data.List (find, nub, sortOn, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog (Tool)
import Pantry.Catalogs (Dirs (..))
import Pantry.Diagnostic (Diagnostic, Pos (..), renderDiagnostic)
import Pantry.Install (Installed (..), readInstalls)
import Pantry.Manifest
import Pantry.ManifestResolve (CatalogMatch (..), freeName, resolveManifest, sameLocation)
import Pantry.ManifestState (Managed (..), addManaged, readManaged, removeManagedFolders)
import Pantry.Subscriptions (Location (..), Subscription (..), readSubscriptions)
import System.Directory (doesFileExist)

-- | What happened to the manifest.
data ManifestResult = ManifestResult
  { manifestChanged :: Bool
  , manifestMessages :: [Text]
  -- ^ Lines for standard error, each with its @note:@ or @warning:@.
  }
  deriving stock (Eq, Show)

-- | One change to the manifest, made both to its value and to its text.
data Edit
  = AddCatalog ManifestCatalog
  | AddComponent ManifestComponent
  | SetTools ManifestComponent
  | DeleteComponent Text Text

-- | The manifest as changed so far.
data Draft = Draft
  { draftManifest :: Manifest
  , draftEdits :: [Edit]
  , draftMessages :: [Text]
  , draftLeftOut :: [(Text, Text)]
  -- ^ Installed entries the manifest can't list, by local catalog name.
  }

-- | Adds each installed entry to the manifest at this path, with its
-- catalog when the manifest lacks it, and records the installs as coming
-- from the manifest. Takes @--tool@, and what was installed.
manifestAfterInstall :: Dirs -> FilePath -> Maybe Tool -> [Installed] -> IO ManifestResult
manifestAfterInstall dirs path tool installed =
  withManifest dirs path (pure ()) $ \() subs manifest -> do
    records <- readInstalls dirs
    let draft = foldl' (addEntry subs records tool) (Draft manifest [] [] []) (entriesOf installed)
        listed i = (installedCatalog i, installedEntry i) `notElem` draftLeftOut draft
    saveDraft path draft >>= \case
      Left ds -> pure (notChanged ds)
      Right () -> do
        addManaged dirs [Managed (installedFolder i) (installedCatalog i) (installedEntry i) | i <- installed, listed i]
        pure (draftResult draft)

-- | Removes each entry that is no longer installed from the manifest at
-- this path, and gives one still installed in some tools a list of those.
-- Forgets that the removed installs came from the manifest. Takes what was
-- removed.
manifestAfterUninstall :: Dirs -> FilePath -> [Installed] -> IO ManifestResult
manifestAfterUninstall dirs path removed =
  withManifest dirs path forget $ \managed subs manifest -> do
    records <- readInstalls dirs
    let draft = foldl' (removeEntry subs records fromManifest) (Draft manifest [] [] []) (entriesOf removed)
        fromManifest =
          [ (managedCatalog m, managedEntry m)
          | m <- managed
          , managedFolder m `elem` map installedFolder removed
          ]
    either notChanged (const (draftResult draft)) <$> saveDraft path draft
  where
    -- The installs are gone, whatever happens to the manifest.
    forget = do
      managed <- readManaged dirs
      removeManagedFolders dirs (map installedFolder removed)
      pure managed

-- | Runs the first action when the manifest exists, and then the second,
-- with its result, when the manifest and the subscriptions can be read.
-- Turns problems into warnings.
withManifest :: Dirs -> FilePath -> IO a -> (a -> [Subscription] -> Manifest -> IO ManifestResult) -> IO ManifestResult
withManifest dirs path prepare action = do
  exists <- doesFileExist path
  if not exists
    then pure (ManifestResult False [])
    else either failed id <$> try (prepare >>= go)
  where
    go prepared =
      readManifest path >>= \case
        Left ds -> pure (notChanged ds)
        Right Nothing -> pure (ManifestResult False [])
        Right (Just manifest) ->
          readSubscriptions (dirsSubscriptions dirs) >>= \case
            Left ds -> pure (notChanged ds)
            Right subs -> action prepared subs manifest
    -- Such as a manifest in a read-only folder.
    failed :: IOException -> ManifestResult
    failed e = ManifestResult False ["warning: couldn't update the manifest: " <> Text.pack (show e)]

notChanged :: [Diagnostic] -> ManifestResult
notChanged ds = ManifestResult False ("warning: the manifest wasn't changed, because of these problems:" : map renderDiagnostic ds)

draftResult :: Draft -> ManifestResult
draftResult d = ManifestResult (not (null (draftEdits d))) (draftMessages d)

saveDraft :: FilePath -> Draft -> IO (Either [Diagnostic] ())
saveDraft path draft = case draftEdits draft of
  [] -> pure (Right ())
  edits -> editManifest path (\m -> foldl' (flip editValue) m edits) (\t -> foldM (flip editText) t edits)

editValue :: Edit -> Manifest -> Manifest
editValue edit m = case edit of
  AddCatalog c -> m {manifestCatalogs = sortOn mcName (c : manifestCatalogs m)}
  AddComponent c -> m {manifestComponents = manifestComponents m <> [c]}
  SetTools c ->
    m {manifestComponents = [if isEntry (compCatalog c) (compEntry c) x then x {compTools = compTools c} else x | x <- manifestComponents m]}
  DeleteComponent catalog entry -> m {manifestComponents = filter (not . isEntry catalog entry) (manifestComponents m)}
  where
    isEntry catalog entry x = compCatalog x == catalog && compEntry x == entry

editText :: Edit -> Text -> Maybe Text
editText = \case
  AddCatalog c -> appendManifestCatalog c
  AddComponent c -> appendManifestComponent c
  SetTools c -> replaceManifestComponent c
  DeleteComponent catalog entry -> deleteManifestComponent catalog entry

apply :: Edit -> Draft -> Draft
apply edit d = d {draftManifest = editValue edit (draftManifest d), draftEdits = draftEdits d <> [edit]}

say :: Text -> Draft -> Draft
say message d = d {draftMessages = draftMessages d <> [message]}

-- | The entries of these installs, by local catalog name, each once.
entriesOf :: [Installed] -> [(Text, Text)]
entriesOf is = nub [(installedCatalog i, installedEntry i) | i <- is]

-- | List an installed entry. Takes every install there is now.
addEntry :: [Subscription] -> [Installed] -> Maybe Tool -> Draft -> (Text, Text) -> Draft
addEntry subs records tool draft (local, entry) =
  case find ((== local) . subscriptionName) subs of
    Nothing -> leaveOut ("you don't follow " <> local)
    Just sub
      -- The line would mean the other catalog's entry.
      | Just other <- standIn subs sub -> leaveOut ("the catalogs " <> local <> " and " <> other <> " are in the same place")
      | c : _ <- [c | c <- sameEntry, compCatalog c `elem` names sub] -> setTools (widened (compTools c)) c draft
      -- A manifest can't list one entry name from two catalogs.
      | c : _ <- sameEntry, stillElsewhere -> leaveOut ("it lists " <> shown c <> ", which is still installed")
      | otherwise ->
          let cleared = foldl' (\d c -> apply (DeleteComponent (compCatalog c) (compEntry c)) d) draft sameEntry
              (name, declared) = declare sub (listToMaybe (names sub)) cleared
           in apply (AddComponent (ManifestComponent name entry (pure <$> tool) (Pos 0 0))) declared
  where
    manifest = draftManifest draft
    sameEntry = filter ((== entry) . compEntry) (manifestComponents manifest)
    names sub = shortNames subs manifest sub
    shown c = compCatalog c <> "/" <> compEntry c
    stillElsewhere = any (\i -> installedEntry i == entry && installedCatalog i /= local) records
    leaveOut why =
      say
        ("warning: " <> local <> "/" <> entry <> " wasn't added to the manifest, because " <> why)
        draft {draftLeftOut = (local, entry) : draftLeftOut draft}
    -- Without --tool the entry went into every tool, which is what no list
    -- means. A line without a list already covers the tool.
    widened old = case (tool, old) of
      (Just t, Just ts) -> Just (nub (ts <> [t]))
      _ -> Nothing

-- | The short name to use for a subscription, adding its catalog when the
-- manifest has no name for it.
declare :: Subscription -> Maybe Text -> Draft -> (Text, Draft)
declare _ (Just name) draft = (name, draft)
declare sub Nothing draft = (name, note (apply (AddCatalog (ManifestCatalog name location)) draft))
  where
    location = subscriptionLocation sub
    name = freeName (map mcName (manifestCatalogs (draftManifest draft))) (subscriptionName sub)
    note = case location of
      LocalPath dir -> say ("note: catalog " <> name <> " is the folder " <> Text.pack dir <> ", so this manifest won't work on another machine")
      GitUrl {} -> id

-- | Unlist an entry, or list the tools it's still in. Takes every install
-- there is now, and which of the removed entries came from the manifest.
removeEntry :: [Subscription] -> [Installed] -> [(Text, Text)] -> Draft -> (Text, Text) -> Draft
removeEntry subs records fromManifest draft (local, entry) =
  case [c | c <- manifestComponents manifest, compEntry c == entry, compCatalog c `elem` names] of
    [] -> draft
    c : _
      | null left -> apply (DeleteComponent (compCatalog c) entry) draft
      | null tools -> draft
      | otherwise ->
          let old = maybe [] nub (compTools c)
           in setTools (Just (filter (`elem` tools) old <> (tools \\ old))) c draft
  where
    manifest = draftManifest draft
    left = [i | i <- records, installedCatalog i == local, installedEntry i == entry]
    tools = sortOn fromEnum (nub (mapMaybe installedTool left))
    names = case find ((== local) . subscriptionName) subs of
      Just sub -> shortNames subs manifest sub
      -- Uninstall works after the user stops following the catalog, when
      -- its location isn't known anymore. An install that came from the
      -- manifest is then the one listed from a catalog they don't follow.
      Nothing ->
        [ name
        | (name, ToFollow _ _) <- Map.toList (matchesOf subs manifest)
        , name == local || (local, entry) `elem` fromManifest
        ]

setTools :: Maybe [Tool] -> ManifestComponent -> Draft -> Draft
setTools tools c
  | tools == compTools c = id
  | otherwise = apply (SetTools c {compTools = tools})

-- | The manifest's short names for a catalog the user follows.
--
-- These are the ones with its location, whatever their ref. When the user
-- follows the same repository at several refs, only those that stand for
-- this one. There are none when its location stands for another catalog.
shortNames :: [Subscription] -> Manifest -> Subscription -> [Text]
shortNames subs manifest sub
  | isJust (standIn subs sub) = []
  | not (null exact) = exact
  | any (\s -> sameLocation location (subscriptionLocation s) && ref location /= ref (subscriptionLocation s)) subs = []
  | otherwise = same
  where
    location = subscriptionLocation sub
    same = [mcName c | c <- manifestCatalogs manifest, sameLocation location (mcLocation c)]
    exact = [name | name <- same, Map.lookup name matches == Just (Followed (subscriptionName sub))]
    matches = matchesOf subs manifest
    ref = \case
      GitUrl _ r -> r
      LocalPath _ -> Nothing

-- | The other catalog that a manifest means by this one's location, when
-- the user follows the same place under two names. A manifest identifies a
-- catalog by where it is, so it can't list entries of this one.
standIn :: [Subscription] -> Subscription -> Maybe Text
standIn subs sub =
  case Map.lookup name (matchesOf subs (Manifest [ManifestCatalog name (subscriptionLocation sub)] [])) of
    Just (Followed other) | other /= name -> Just other
    _ -> Nothing
  where
    name = subscriptionName sub

matchesOf :: [Subscription] -> Manifest -> Map.Map Text CatalogMatch
matchesOf subs manifest = let (matches, _, _) = resolveManifest subs manifest in matches
