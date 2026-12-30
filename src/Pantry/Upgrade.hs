-- | Checking installs against their catalogs, and installing newer
-- versions. See docs/installs.md, "Checking for updates" and "Upgrading".
module Pantry.Upgrade
  ( -- * Status
    Unavailable (..)
  , Update (..)
  , Notice (..)
  , InstallStatus (..)
  , installStatus
  , renderStatus
  , renderStatusSpans
  , unavailableText
  , noticeText

    -- * Upgrading
  , UpgradeRequest (..)
  , UpgradeItem (..)
  , UpgradeNote (..)
  , UpgradeProblem (..)
  , planUpgrade
  , runUpgrade
  , renderUpgradePlan
  ) where

import Data.List (intercalate, nub, sort, sortOn)
import Data.Maybe (fromMaybe)
import Pantry.Color (Span, Style (..), plainSpan, spansText, styledSpan, tableSpans)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog
import Pantry.Catalogs (CatalogError (..), Dirs (..))
import Pantry.Entries
import Pantry.Hook (codexHooksFile)
import Pantry.Install
import Pantry.Subscriptions (Subscription (..), readSubscriptions)
import System.Directory (doesDirectoryExist)
import System.FilePath (takeDirectory)

-- | Why an install's entry can't be installed from its catalog now.
data Unavailable
  = -- | You no longer follow the catalog.
    CatalogRemoved
  | -- | The catalog isn't fetched, or its fetched copy is missing.
    CatalogNotFetched
  | -- | The catalog fails the checks of @pantry validate@.
    CatalogHasProblems
  | -- | The catalog has no entry with this name.
    EntryRemoved
  | NowPlanned
  | -- | The entry's @type@ is no longer the install's, which this holds.
    NoLongerA ComponentType
  | -- | The entry's @works_with@ no longer lists the install's tool.
    NoLongerWorksWith Tool
  deriving stock (Eq, Show)

-- | Whether the catalog has a newer version than the install.
data Update
  = UpToDate
  | UpdateAvailable
  | -- | The install predates @source_commit@, and the upstream copy is gone
    -- from the cache.
    UpdateUnknown
  | Unavailable Unavailable
  deriving stock (Eq, Show)

-- | What the catalog's current entry says about an install's entry, from
-- its @status@. The 'Maybe' 'Text' is @replaced_by@.
data Notice
  = NowBroken
  | NowDeprecated (Maybe Text)
  | NowRetired (Maybe Text)
  deriving stock (Eq, Show)

-- | One install and its state.
data InstallStatus = InstallStatus
  { statusInstall :: Installed
  , statusUpdate :: Update
  , statusChanges :: [FileChange]
  -- ^ Differences between the folder and the record, sorted by path.
  -- Empty when the files are as Pantry installed them.
  , statusNotice :: Maybe Notice
  -- ^ From the catalog's entry of that name, when the catalog has one.
  -- 'Nothing' for any other status.
  , statusNewVersion :: Maybe Text
  -- ^ The @version@ of the catalog's entry of that name, when the catalog
  -- has one and it sets one. Shown only with an update.
  }
  deriving stock (Eq, Show)

-- | Returns every install in the record with its state, sorted by catalog,
-- entry, then tool. Reads only the disk. 'Left' when the subscriptions
-- file has problems or the catalogs can't be loaded.
installStatus :: Dirs -> IO (Either CatalogError [InstallStatus])
installStatus dirs = fmap (map fst . fst) <$> statusesWithEntries dirs

-- | Renders the table @pantry status@ prints, or @nothing installed@.
renderStatus :: [InstallStatus] -> Text
renderStatus = spansText . renderStatusSpans

-- | Returns the table of 'renderStatus' as spans: the header bold, and
-- each part of @STATE@ in its color. @VERSION@ is the installed version,
-- or @-@ when the install has none. @up to date@ is green.
-- @update available@, @unknown@, @changed@, and @deprecated@ are yellow.
-- Every other part is red. The @, @ between two parts stays plain.
-- 'spansText' of the result is 'renderStatus'.
renderStatusSpans :: [InstallStatus] -> [Span]
renderStatusSpans [] = [plainSpan "nothing installed\n"]
renderStatusSpans statuses = tableSpans (header : map columns statuses)
  where
    header = map (pure . styledSpan Bold) ["ENTRY", "TOOL", "VERSION", "STATE"]
    columns st =
      let i = statusInstall st
       in [ [plainSpan (installedCatalog i <> "/" <> installedEntry i)]
          , [plainSpan (maybe "-" toolText (installedTool i))]
          , [plainSpan (fromMaybe "-" (installedVersion i))]
          , stateSpans st
          ]

-- | Returns the STATE column as spans, each part in its color and the
-- parts joined by a plain @, @: the parts of 'updateParts', then the
-- notice, if any.
stateSpans :: InstallStatus -> [Span]
stateSpans st = intercalate [plainSpan ", "] (map pure (updateParts st <> noticeParts st))

-- | The update state, then @changed@ when files changed. An install that
-- is up to date and changed is just @changed@. An update names the new
-- version when the catalog's entry has one, such as
-- @update available (0.2.0)@.
updateParts :: InstallStatus -> [Span]
updateParts st = case (statusUpdate st, null (statusChanges st)) of
  (UpToDate, False) -> [changed]
  (u, True) -> [updateSpan u]
  (u, False) -> [updateSpan u, changed]
  where
    changed = styledSpan Yellow "changed"
    updateSpan = \case
      UpToDate -> styledSpan Green "up to date"
      UpdateAvailable -> styledSpan Yellow ("update available" <> maybe "" (\v -> " (" <> v <> ")") (statusNewVersion st))
      UpdateUnknown -> styledSpan Yellow "unknown"
      Unavailable why -> styledSpan Red (unavailableText why)

-- | The notice as one span: @deprecated@ yellow, @broken@ and @retired@
-- red. Empty without a notice.
noticeParts :: InstallStatus -> [Span]
noticeParts st = case statusNotice st of
  Nothing -> []
  Just n -> [styledSpan (style n) (noticeText n)]
  where
    style = \case
      NowDeprecated _ -> Yellow
      _ -> Red

-- | Renders a notice, such as @broken@, @deprecated, use plain@, or
-- @retired@ when the entry has no @replaced_by@.
noticeText :: Notice -> Text
noticeText = \case
  NowBroken -> "broken"
  NowDeprecated r -> "deprecated" <> use r
  NowRetired r -> "retired" <> use r
  where
    use = maybe "" (", use " <>)

-- | Renders the state text, such as @entry removed@ or
-- @no longer works with codex@.
unavailableText :: Unavailable -> Text
unavailableText = \case
  CatalogRemoved -> "catalog removed"
  CatalogNotFetched -> "catalog not fetched"
  CatalogHasProblems -> "catalog has problems"
  EntryRemoved -> "entry removed"
  NowPlanned -> "now planned"
  NoLongerA t -> "no longer " <> article t <> " " <> typeText t
  NoLongerWorksWith t -> "no longer works with " <> toolText t

-- | What @pantry upgrade@ was given.
data UpgradeRequest = UpgradeRequest
  { upgradeNames :: [Text]
  -- ^ Each @CATALOG/ENTRY@ or bare @ENTRY@. Empty means every install
  -- with an update.
  , upgradeForce :: Bool
  -- ^ @--force@.
  }
  deriving stock (Eq, Show)

-- | One entry to upgrade.
data UpgradeItem = UpgradeItem
  { upgradePlan :: PlanItem
  -- ^ The new version, and the folders and tools to replace.
  , upgradeWas :: Maybe Text
  -- ^ The full old commit: the catalog commit for a stored entry, the
  -- upstream commit for a referenced one. 'Nothing' when unknown.
  }
  deriving stock (Eq, Show)

-- | Something @pantry upgrade@ reports without stopping. Names are
-- @CATALOG/ENTRY@.
data UpgradeNote
  = -- | A named entry with nothing to upgrade.
    AlreadyUpToDate Text
  | -- | The entry, the tool it no longer lists, and the folder left as it
    -- is.
    ToolDropped Text Tool FilePath
  | -- | Without names: the entry, the tool, and the folder whose files
    -- changed. No tool for a CLI.
    SkippedChanged Text (Maybe Tool) FilePath
  | -- | Without names: the entry, and why it can't be installed.
    SkippedUnavailable Text Unavailable
  | -- | Without names: a broken entry with an update, without @--force@.
    SkippedBroken Text
  | -- | Without names: a retired entry, and its @replaced_by@. Never
    -- upgraded, so noted whether or not it has an update.
    SkippedRetired Text (Maybe Text)
  | -- | A deprecated entry that is upgraded, its @replaced_by@, and its
    -- @caveats@.
    UpgradingDeprecated Text (Maybe Text) (Maybe Text)
  deriving stock (Eq, Show)

-- | Why Pantry upgrades nothing.
data UpgradeProblem
  = -- | The name as given.
    UpgradeNotInstalled Text
  | -- | The bare name, and each @CATALOG/ENTRY@ installed, sorted.
    UpgradeAmbiguous Text [Text]
  | -- | A named entry, as @CATALOG/ENTRY@, and why it can't be installed.
    CantUpgrade Text Unavailable
  | -- | A named entry's folder changed, without @--force@.
    UpgradeFolderChanged FilePath
  | -- | A named broken entry with an update, as @CATALOG/ENTRY@, without
    -- @--force@.
    UpgradeBroken Text
  | -- | A named retired entry, as @CATALOG/ENTRY@, and its @replaced_by@.
    -- Even with @--force@.
    UpgradeRetired Text (Maybe Text)
  | -- | A check of @pantry install@ failed on the new version.
    UpgradeCheckFailed InstallProblem
  | -- | The subscriptions file or a catalog couldn't be read.
    UpgradeLoadFailed CatalogError
  deriving stock (Eq, Show)

-- | Decides what to upgrade, runs every check, and fetches upstream
-- folders as needed. Changes no skills folder. On success, returns the
-- notes and the items, which are empty when nothing needs upgrading.
-- 'Left' with every problem found.
planUpgrade :: Dirs -> UpgradeRequest -> IO (Either [UpgradeProblem] ([UpgradeNote], [UpgradeItem]))
planUpgrade dirs req =
  statusesWithEntries dirs >>= \case
    Left err -> pure (Left [UpgradeLoadFailed err])
    Right (statuses, entries) -> do
      records <- readInstalls dirs
      let (problems, notes, picked) = case upgradeNames req of
            [] -> pickAll req statuses
            names -> pickNamed req statuses names
          -- The installs to replace, grouped by entry, sorted by catalog and entry.
          groups =
            [ (e, [i | (e', i) <- picked, entryKey e' == entryKey e])
            | e <- nubOn entryKey (map fst picked)
            ]
          requested = map fst groups
      planned <- mapM (planGroup records entries requested) groups
      let checkProblems = [UpgradeCheckFailed p | Left ps <- planned, p <- ps]
          allProblems = problems <> checkProblems
      pure $
        if null allProblems
          then Right (nub notes, [item | Right item <- planned])
          else Left allProblems
  where
    planGroup records entries requested (entry, installs) = do
      let folders =
            [ ToolFolder tool dir dir dir hooksFile
            | i <- installs
            , Just tool <- [installedTool i]
            , let dir = takeDirectory (installedFolder i)
                  hooksFile = if tool == Codex then Just (codexHooksFile (installedFolder i)) else Nothing
            ]
          -- A CLI goes back where it is.
          place = case [(installedFolder i, cmd) | i <- installs, Just (cmd, _) <- [installedCommand i]] of
            (folder, cmd) : _ -> CliPlace (takeDirectory folder) (takeDirectory cmd)
            [] -> CliPlace "" ""
          -- Folders were checked against the record before this, so the
          -- install check that refuses changed folders is skipped.
          request = InstallRequest [] Nothing True
          was = case componentAvailability (entryComponent entry) of
            Referenced {} -> installedSourceCommit =<< firstInstall installs
            _ -> installedCatalogCommit =<< firstInstall installs
      fmap (`UpgradeItem` was) <$> planOne dirs request folders place records entries requested entry
    firstInstall = \case
      i : _ -> Just i
      [] -> Nothing

-- | Without names: every install with an update, skipping changed folders,
-- entries that can't be installed, retired entries, and broken entries
-- without @--force@.
pickAll :: UpgradeRequest -> [(InstallStatus, Maybe Entry)] -> ([UpgradeProblem], [UpgradeNote], [(Entry, Installed)])
pickAll req statuses = (mempty, notes, picked)
  where
    results = map one statuses
    notes = concat [ns | (ns, _) <- results]
    picked = concat [ps | (_, ps) <- results]
    one (st, entry) =
      let i = statusInstall st
          entryName = installedCatalog i <> "/" <> installedEntry i
       in case (statusUpdate st, entry) of
            (Unavailable (NoLongerWorksWith t), _) -> ([ToolDropped entryName t (installedFolder i)], [])
            (Unavailable why, _) -> ([SkippedUnavailable entryName why], [])
            _ | Just (NowRetired r) <- statusNotice st -> ([SkippedRetired entryName (inCatalog st <$> r)], [])
            (UpToDate, _) -> ([], [])
            (_, Just e)
              | statusNotice st == Just NowBroken && not (upgradeForce req) -> ([SkippedBroken entryName], [])
              | not (null (statusChanges st)) && not (upgradeForce req) ->
                  ([SkippedChanged entryName (installedTool i) (installedFolder i)], [])
              | otherwise -> (deprecatedNote entryName st e, [(e, i)])
            (_, Nothing) -> ([], [])

-- | Picks each named install to upgrade. Any problem is an error, except a
-- tool the entry no longer lists, which gets a 'ToolDropped' note while
-- the entry's other tools upgrade. When the entry lists none of its
-- installed tools, each one is a 'CantUpgrade' error. A retired entry is
-- always an error, and a broken one with an update is without @--force@.
pickNamed :: UpgradeRequest -> [(InstallStatus, Maybe Entry)] -> [Text] -> ([UpgradeProblem], [UpgradeNote], [(Entry, Installed)])
pickNamed req statuses names = (concat problems, concat notes, concat picked)
  where
    (problems, notes, picked) = unzip3 (map one (nub names))
    one arg
      | null matching = ([UpgradeNotInstalled arg], [], [])
      | length catalogs > 1 = ([UpgradeAmbiguous arg [c <> "/" <> arg | c <- catalogs]], [], [])
      -- Nothing can be upgraded, so a note would hide that the request failed.
      | length droppedTools == length matching = ([CantUpgrade entryName (NoLongerWorksWith t) | t <- droppedTools], [], [])
      | (st, r) : _ <- [(st, r) | (st, _) <- matching, Just (NowRetired r) <- [statusNotice st]] =
          ([UpgradeRetired entryName (inCatalog st <$> r)], [], [])
      | not (upgradeForce req)
      , any (\(st, _) -> statusNotice st == Just NowBroken && statusUpdate st `elem` [UpdateAvailable, UpdateUnknown]) matching =
          ([UpgradeBroken entryName], [], [])
      | otherwise =
          ( concat [ps | (ps, _, _) <- results]
          , concat [ns | (_, ns, _) <- results] <> [AlreadyUpToDate entryName | upToDate]
          , concat [ps | (_, _, ps) <- results]
          )
      where
        matching = case Text.breakOn "/" arg of
          (cat, rest)
            | Just e <- Text.stripPrefix "/" rest -> [x | x@(st, _) <- statuses, installedCatalog (statusInstall st) == cat, installedEntry (statusInstall st) == e]
            | otherwise -> [x | x@(st, _) <- statuses, installedEntry (statusInstall st) == arg]
        catalogs = sort (nub [installedCatalog (statusInstall st) | (st, _) <- matching])
        entryName = case matching of
          (st, _) : _ -> installedCatalog (statusInstall st) <> "/" <> installedEntry (statusInstall st)
          [] -> arg
        droppedTools = [t | (st, _) <- matching, Unavailable (NoLongerWorksWith t) <- [statusUpdate st]]
        results = map install matching
        upToDate = all (\(st, _) -> statusUpdate st == UpToDate) matching
    install (st, entry) =
      let i = statusInstall st
          entryName = installedCatalog i <> "/" <> installedEntry i
       in case (statusUpdate st, entry) of
            (Unavailable (NoLongerWorksWith t), _) -> ([], [ToolDropped entryName t (installedFolder i)], [])
            (Unavailable why, _) -> ([CantUpgrade entryName why], [], [])
            (UpToDate, _) -> ([], [], [])
            (_, Just e)
              | not (null (statusChanges st)) && not (upgradeForce req) -> ([UpgradeFolderChanged (installedFolder i)], [], [])
              | otherwise -> ([], deprecatedNote entryName st e, [(e, i)])
            (_, Nothing) -> ([], [], [])

-- | Installs the new versions, all or nothing, and updates the record.
runUpgrade :: Dirs -> [UpgradeItem] -> IO (Either [InstallProblem] ([Installed], [HooksMoved]))
runUpgrade dirs = runInstall dirs . map upgradePlan

-- | Renders the plan as @pantry upgrade@ prints it before asking.
renderUpgradePlan :: [UpgradeItem] -> Text
renderUpgradePlan = Text.concat . map (\item -> Text.unlines (planBlock "upgrade" (upgradeWas item) (upgradePlan item)))

-- Helpers -------------------------------------------------------------------

-- | The 'UpgradingDeprecated' note for an install that is upgraded, when
-- its entry is deprecated.
deprecatedNote :: Text -> InstallStatus -> Entry -> [UpgradeNote]
deprecatedNote entryName st e = case statusNotice st of
  Just (NowDeprecated r) -> [UpgradingDeprecated entryName (inCatalog st <$> r) (componentCaveats (entryComponent e))]
  _ -> []

-- | Names a @replaced_by@ entry as @CATALOG/ENTRY@, in the catalog of the
-- given install, as @pantry install@ names it.
inCatalog :: InstallStatus -> Text -> Text
inCatalog st replacedBy = installedCatalog (statusInstall st) <> "/" <> replacedBy

-- | The notice for an entry's @status@, if it has one.
entryNotice :: Entry -> Maybe Notice
entryNotice e = case componentAvailability c of
  Stored {storedStatus = s} -> fromStatus s
  Referenced {referencedStatus = s} -> fromStatus s
  Planned -> Nothing
  where
    c = entryComponent e
    replacement = locValue <$> componentReplacedBy c
    fromStatus = \case
      Broken -> Just NowBroken
      Deprecated -> Just (NowDeprecated replacement)
      Retired -> Just (NowRetired replacement)
      _ -> Nothing

-- | Returns @an@ before a type that starts with a vowel, such as
-- @agent@, and @a@ otherwise.
article :: ComponentType -> Text
article t = if Text.take 1 (typeText t) `elem` ["a", "e", "i", "o", "u"] then "an" else "a"

-- | Returns every install with its state and its entry, when the catalog
-- has one, and every entry of every catalog.
statusesWithEntries :: Dirs -> IO (Either CatalogError ([(InstallStatus, Maybe Entry)], [Entry]))
statusesWithEntries dirs =
  readSubscriptions (dirsSubscriptions dirs) >>= \case
    Left ds -> pure (Left (SubscriptionsProblems ds))
    Right subs ->
      loadEntries dirs >>= \case
        Left err -> pure (Left err)
        Right (entries, skipped) -> do
          records <- readInstalls dirs
          let names = map subscriptionName subs
          statuses <- mapM (statusOne dirs names entries skipped) (sortOn installKey records)
          pure (Right (statuses, entries))
  where
    installKey i = (installedCatalog i, installedEntry i, maybe (-1) fromEnum (installedTool i))

statusOne :: Dirs -> [Text] -> [Entry] -> [Skipped] -> Installed -> IO (InstallStatus, Maybe Entry)
statusOne dirs names entries skipped i = do
  exists <- doesDirectoryExist (installedFolder i)
  changes <-
    if exists
      then folderChanges i
      else pure [FileDeleted f | f <- Map.keys (installedFiles i)]
  case catalogEntry >>= available of
    Left why -> pure (InstallStatus i (Unavailable why) changes notice newVersion, Nothing)
    Right entry -> do
      update <- newer entry
      pure (InstallStatus i update changes notice newVersion, Just entry)
  where
    cat = installedCatalog i
    -- The catalog's entry of that name, whether or not it can be installed.
    catalogEntry
      | cat `notElem` names = Left CatalogRemoved
      | any (\case NotFetched n -> n == cat; CacheMissing n -> n == cat; _ -> False) skipped = Left CatalogNotFetched
      | any (\case HasProblems n _ -> n == cat; _ -> False) skipped = Left CatalogHasProblems
      | otherwise = case [e | e <- entries, refName (entryCatalog e) == cat, locValue (componentName (entryComponent e)) == installedEntry i] of
          [] -> Left EntryRemoved
          e : _ -> Right e
    notice = either (const Nothing) entryNotice catalogEntry
    newVersion = either (const Nothing) (componentVersion . entryComponent) catalogEntry
    available e
      | Planned <- componentAvailability c = Left NowPlanned
      | componentType c /= installedType i = Left (NoLongerA (installedType i))
      | Just t <- installedTool i, t `notElem` componentWorksWith c = Left (NoLongerWorksWith t)
      | otherwise = Right e
      where
        c = entryComponent e
    newer entry = case componentAvailability (entryComponent entry) of
      Referenced {referencedCommit = h}
        | Just recorded <- installedSourceCommit i ->
            pure (if recorded == commitHashText h then UpToDate else UpdateAvailable)
      _ ->
        cachedSource dirs entry >>= \case
          Nothing -> pure UpdateUnknown
          Just origin -> do
            files <- expectedFiles origin (installedType i) (installedTool i) (installedEntry i)
            pure (if files == installedFiles i then UpToDate else UpdateAvailable)

entryKey :: Entry -> (Text, Text)
entryKey e = (refName (entryCatalog e), locValue (componentName (entryComponent e)))

nubOn :: Eq b => (a -> b) -> [a] -> [a]
nubOn f = foldr (\x acc -> x : filter ((/= f x) . f) acc) []
