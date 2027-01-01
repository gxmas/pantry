-- | Comparing a manifest with the machine, to decide what @pantry sync@
-- does. Changes no install and no record. See docs/manifest-proposal.md.
module Pantry.Sync
  ( SyncRequest (..)
  , SyncPlan (..)
  , SyncSkip (..)
  , syncPlanIsEmpty
  , planSync
  ) where

import Control.Monad (filterM, forM)
import Data.List (elemIndex, nub, sortOn, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog
import Pantry.Catalogs (CatalogError (..), Dirs (..))
import Pantry.Entries
import Pantry.Hook (codexHooksFile)
import Pantry.Install
import Pantry.Manifest (Manifest (..), ManifestCatalog (..), ManifestComponent (..))
import Pantry.ManifestResolve (CatalogMatch (..), ResolvedComponent (..), resolveManifest)
import Pantry.ManifestState (Managed (..), readManaged)
import Pantry.Subscriptions (Location (..), readSubscriptions)
import Pantry.Upgrade
import System.Directory (doesDirectoryExist)
import System.FilePath (takeDirectory)

-- | What @pantry sync@ was given.
newtype SyncRequest = SyncRequest
  { syncForce :: Bool
  -- ^ @--force@.
  }
  deriving stock (Eq, Show)

-- | What @pantry sync@ would do. Lists of entries are in manifest order.
--
-- An entry in 'syncSkipped' is never in 'syncInstall' or 'syncUpgrade'. It
-- can be in 'syncAdopt', because adopting only records the install.
data SyncPlan = SyncPlan
  { syncFollow :: [(Text, Location)]
  -- ^ Catalogs to follow: the local name, and the location. Only those an
  -- entry in the manifest uses.
  , syncInstall :: [PlanItem]
  -- ^ One item per entry, for the tools that don't have it yet.
  , syncUpgrade :: [UpgradeItem]
  -- ^ One item per entry, for the tools that have an older version.
  , syncAdopt :: [Managed]
  -- ^ Installs of listed entries that the manifest didn't make.
  , syncUninstall :: [Installed]
  -- ^ Always empty for now.
  , syncSkipped :: [(Text, SyncSkip)]
  -- ^ Entries left as they are, as @CATALOG/ENTRY@ with the local catalog
  -- name, and why. An entry with unrelated problems appears once for each
  -- kind.
  , syncNotes :: [Text]
  -- ^ Messages that stop nothing, without a @note:@ prefix.
  }
  deriving stock (Eq, Show)

-- | Why @pantry sync@ leaves an entry as it is.
data SyncSkip
  = -- | It can't be installed.
    SkipInstall [InstallProblem]
  | -- | It is installed, and can't be upgraded or is no longer offered.
    SkipUpgrade [UpgradeProblem]
  | -- | The manifest's ref for the catalog, and the one the user follows.
    SkipRefConflict (Maybe Text) (Maybe Text)
  | -- | Its catalog is in 'syncFollow'. Plan again once it's followed.
    SkipNotFollowedYet
  | -- | It has an update, and the user edited its files.
    SkipEdited [FileChange]
  | -- | The same entry name is installed from this other catalog.
    SkipForeignInstall Text
  deriving stock (Eq, Show)

-- | Whether there is nothing to do. Ignores 'syncSkipped' and 'syncNotes',
-- so the machine matches the manifest only when 'syncSkipped' is empty too.
syncPlanIsEmpty :: SyncPlan -> Bool
syncPlanIsEmpty p =
  null (syncFollow p)
    && null (syncInstall p)
    && null (syncUpgrade p)
    && null (syncAdopt p)
    && null (syncUninstall p)

-- | Where an entry installs: a tool, or 'Nothing' for a CLI.
type Target = Maybe Tool

-- | An entry with something to install or upgrade.
data Work = Work
  { workEntry :: Entry
  , workInstall :: [Target]
  , workUpgrade :: [Installed]
  }

-- | What one listed entry needs, before any check of its files.
data Decision = Decision
  { decidedSkips :: [SyncSkip]
  , decidedAdopt :: [Managed]
  , decidedNotes :: [Text]
  , decidedWork :: Maybe Work
  }

-- | The machine and the catalogs, as read once at the start.
data World = World
  { worldEntries :: [Entry]
  , worldSkipped :: [Skipped]
  , worldTools :: [ToolFolder]
  , worldRecords :: [Installed]
  , worldStatuses :: [InstallStatus]
  -- ^ Only installs whose folder still exists.
  , worldManaged :: [Managed]
  }

-- | Compares the manifest with the machine. Fetches upstream folders into
-- 'sourcesCache' as needed, and never fetches a catalog.
--
-- Entries fail on their own: one with a problem is dropped from every
-- tool, and the rest are checked again without it, so an entry that
-- requires a dropped one is dropped as well.
--
-- The manifest must have passed 'Pantry.Manifest.parseManifest', which
-- refuses two entries with one name and merges repeated ones.
planSync :: Dirs -> Env -> SyncRequest -> Manifest -> IO SyncPlan
planSync dirs env req manifest =
  readSubscriptions (dirsSubscriptions dirs) >>= \case
    Left ds -> pure (loadFailed (SubscriptionsProblems ds))
    Right subs -> do
      loaded <- loadEntries dirs
      statuses <- installStatus dirs
      case (,) <$> loaded <*> statuses of
        Left err -> pure (loadFailed err)
        Right ((entries, skipped), sts) -> do
          (tools, warnings) <- toolFolders env
          records <- readInstalls dirs
          live <- filterM (doesDirectoryExist . installedFolder . statusInstall) sts
          managed <- readManaged dirs
          let world = World entries skipped tools records live managed
              (catalogMatches, usable, conflicted) = resolveManifest subs manifest
              matchOf rc = Map.lookup (compCatalog (rcComponent rc)) catalogMatches
              toFollow = [(name, loc) | rc <- usable, Just (ToFollow name loc) <- [matchOf rc]]
              followed = [rc | rc <- usable, Just (Followed _) <- [matchOf rc]]
              decisions = [(resolvedName rc, decide req world rc) | rc <- followed]
          (failed, items) <- planWork dirs env req world (mapMaybe (decidedWork . snd) decisions)
          let skips =
                [(resolvedName rc, SkipRefConflict wanted have) | rc <- conflicted, Just (RefConflict _ wanted have) <- [matchOf rc]]
                  <> [(resolvedName rc, SkipNotFollowedYet) | rc <- usable, Just (ToFollow _ _) <- [matchOf rc]]
                  <> [(q, s) | (q, d) <- decisions, s <- decidedSkips d]
                  <> failed
              order = [(compCatalog (rcComponent rc), compEntry (rcComponent rc), resolvedName rc) | rc <- usable <> conflicted]
              names = [q | c <- manifestComponents manifest, (cat, e, q) <- order, cat == compCatalog c, e == compEntry c]
          pure
            SyncPlan
              { syncFollow = nub toFollow
              , syncInstall = [i | (Just i, _) <- items]
              , syncUpgrade = [u | (_, Just u) <- items]
              , syncAdopt = concatMap (decidedAdopt . snd) decisions
              , syncUninstall = []
              , syncSkipped = sortOn ((`elemIndex` names) . fst) skips
              , syncNotes =
                  pathNotes
                    <> [claudeXdgNote | ClaudeXdgOnly `elem` warnings]
                    <> concatMap (decidedNotes . snd) decisions
                    <> [ qualified e <> " is experimental and may change without notice"
                       | (Just i, _) <- items
                       , let e = planEntry i
                       , componentStatus (entryComponent e) == Just Experimental
                       ]
              }
  where
    loadFailed err =
      SyncPlan
        { syncFollow = []
        , syncInstall = []
        , syncUpgrade = []
        , syncAdopt = []
        , syncUninstall = []
        , syncSkipped = [(compCatalog c <> "/" <> compEntry c, SkipInstall [LoadFailed err]) | c <- manifestComponents manifest]
        , syncNotes = pathNotes
        }
    pathNotes =
      [ "catalog " <> mcName c <> " is the folder " <> Text.pack dir <> ", so this manifest won't work on another machine"
      | c <- manifestCatalogs manifest
      , LocalPath dir <- [mcLocation c]
      ]
    claudeXdgNote = "claude-code: ~/.claude doesn't exist but $XDG_CONFIG_HOME/claude does; set CLAUDE_CONFIG_DIR to use it"

-- | @CATALOG/ENTRY@, with the local catalog name.
resolvedName :: ResolvedComponent -> Text
resolvedName rc = rcLocalName rc <> "/" <> compEntry (rcComponent rc)

-- | Decides what an entry of a followed catalog needs, from its status
-- and its installs. Doesn't look at the entry's files.
decide :: SyncRequest -> World -> ResolvedComponent -> Decision
decide req world rc =
  case [e | e <- worldEntries world, qualified e == q] of
    entry : _ -> decideEntry entry
    []
      | not (null unread) -> skip (SkipInstall [LookupSkipped q unread])
      | null mine -> skip (SkipInstall [LookupFailed q NoEntry])
      | otherwise -> skip (SkipUpgrade [CantUpgrade q EntryRemoved])
  where
    q = resolvedName rc
    listedTools = compTools (rcComponent rc)
    skip s = Decision [s] [] [] Nothing
    unread = [s | s <- worldSkipped world, skippedName s == rcLocalName rc]
    mine =
      [ st
      | st <- worldStatuses world
      , let i = statusInstall st
      , installedCatalog i == rcLocalName rc
      , installedEntry i == compEntry (rcComponent rc)
      ]
    found = map folderTool (worldTools world)

    decideEntry entry
      | Planned <- componentAvailability c =
          skip (ifInstalled (CantUpgrade q NowPlanned) (IsPlanned q))
      | status == Just Retired =
          skip (ifInstalled (UpgradeRetired q replacement) (IsRetired q replacement))
      | ty : _ <- [ty | st <- mine, inTheWay st, Unavailable (NoLongerA ty) <- [statusUpdate st]] =
          skip (SkipUpgrade [CantUpgrade q (NoLongerA ty)])
      | componentType c `elem` [Script, Library] =
          skip (SkipInstall [NotInstallable q (componentType c)])
      | otherwise = Decision skips adopt notes work
      where
        c = entryComponent entry
        status = componentStatus c
        isCli = componentType c == Cli
        replacement = (\r -> rcLocalName rc <> "/" <> locValue r) <$> componentReplacedBy c
        ifInstalled upgrade install
          | null mine = SkipInstall [install]
          | otherwise = SkipUpgrade [upgrade]

        targets :: [Target]
        targets
          | isCli = [Nothing]
          | otherwise = [Just t | t <- found, t `elem` fromMaybe (componentWorksWith c) listedTools]
        -- An install of the entry's old type, unless it's in a tool the
        -- manifest leaves out.
        inTheWay st = isCli || isNothing (tool st) || tool st `elem` targets
        tool = installedTool . statusInstall
        here = [st | st <- mine, tool st `elem` targets]
        missing = targets \\ map tool here
        -- The catalog dropped the tool, and the manifest still lists it.
        (dropped, current) = (filter isDropped here, filter (not . isDropped) here)
        isDropped st = case statusUpdate st of
          Unavailable (NoLongerWorksWith _) -> True
          _ -> False
        -- As planUpgrade does, upgrade when Pantry can't tell.
        outdated = [st | st <- current, statusUpdate st `elem` [UpdateAvailable, UpdateUnknown]]
        edits = nub (concatMap statusChanges outdated)

        adopt =
          [ m
          | st <- current
          , let i = statusInstall st
                m = Managed (installedFolder i) (installedCatalog i) (installedEntry i)
          , m `notElem` worldManaged world
          ]
        blocked
          | null missing && null outdated = Nothing
          | status == Just Broken && not (syncForce req) =
              Just $
                if null outdated
                  then SkipInstall [IsBroken q (fromMaybe "" (componentCaveats c))]
                  else SkipUpgrade [UpgradeBroken q]
          | not (null edits) && not (syncForce req) = Just (SkipEdited edits)
          | otherwise = Nothing
        skips = maybeToList blocked
        work
          | null blocked && not (null missing && null outdated) = Just (Work entry missing (map statusInstall outdated))
          | otherwise = Nothing

        notes =
          [ q <> " is deprecated" <> case (replacement, componentCaveats c) of
              (Just r, _) -> "; use " <> r <> " instead"
              (Nothing, Just why) -> ": " <> why
              (Nothing, Nothing) -> ""
          | status == Just Deprecated
          ]
            <> toolNotes
            <> [ q <> " no longer works with " <> toolText t <> "; left " <> Text.pack (installedFolder (statusInstall st)) <> " as it is"
               | st <- dropped
               , Just t <- [tool st]
               ]
        toolNotes = case listedTools of
          Just _ | isCli -> [q <> " is a CLI, which installs into no tool, so its tools list has no effect"]
          Just ts ->
            [ if t == Cursor
                then q <> ": Pantry can't install into " <> toolText t <> " yet"
                else q <> ": " <> toolText t <> " isn't on this machine"
            | t <- nub ts
            , t `notElem` found
            ]
          Nothing -> [q <> ": Pantry found none of the tools it works with" | null targets]

-- | Runs install's checks for every entry, dropping the ones that fail
-- until the rest pass together. Returns the dropped entries and why, and
-- what to install and upgrade for each of the others.
--
-- This calls 'planOne' rather than 'planInstall', whose request is either
-- for one tool or for CLIs. Split that way, a skill that requires a CLI
-- listed beside it would be refused.
planWork :: Dirs -> Env -> SyncRequest -> World -> [Work] -> IO ([(Text, SyncSkip)], [(Maybe PlanItem, Maybe UpgradeItem)])
planWork dirs env req world = go []
  where
    go dropped works = do
      results <- forM works $ \w -> do
        installs <- mapM (checkInstall works w) (workInstall w)
        upgrades <- mapM (checkUpgrade works w) (workUpgrade w)
        pure (w, sequenceProblems installs, sequenceProblems upgrades)
      let failures = [(w, either id (const []) is, either id (const []) us) | (w, is, us) <- results, failed is || failed us]
          passed = [w | (w, is, us) <- results, not (failed is || failed us)]
          skips = [(qualified (workEntry w), s) | (w, ips, ups) <- failures, s <- skipsFor ips ups]
      if null failures
        then pure (dropped, [(mergeItems is, upgradeItem w =<< mergeItems us) | (w, Right is, Right us) <- results])
        else go (dropped <> skips) passed
    failed = either (const True) (const False)
    sequenceProblems rs = case concat [ps | Left ps <- rs] of
      [] -> Right [item | Right item <- rs]
      ps -> Left (nub ps)

    checkInstall works w target =
      planOne
        dirs
        (InstallRequest [qualified (workEntry w)] target (syncForce req))
        (worldTools world)
        (cliPlace env)
        (worldRecords world)
        (worldEntries world)
        (alongside works target)
        (workEntry w)
    -- An install is replaced where it is, which may not be where a new one
    -- would go. 'decide' already refused edited files, so this skips the
    -- check of the folder.
    checkUpgrade works w i =
      planOne
        dirs
        (InstallRequest [] Nothing True)
        [ ToolFolder t parent parent parent (if t == Codex then Just (codexHooksFile (installedFolder i)) else Nothing)
        | Just t <- [installedTool i]
        ]
        (maybe (CliPlace "" "") (CliPlace parent . takeDirectory . fst) (installedCommand i))
        (worldRecords world)
        (worldEntries world)
        (alongside works (installedTool i))
        (workEntry w)
      where
        parent = takeDirectory (installedFolder i)

    -- The entries that will be in a tool after this sync and may not be
    -- now, so they count for @requires@. A CLI counts for every tool, and
    -- any entry counts for a CLI, as in @pantry install@.
    alongside works = \case
      Nothing -> map workEntry works
      Just t ->
        [ workEntry w
        | w <- works
        , let targets = workInstall w <> map installedTool (workUpgrade w)
        , Just t `elem` targets || Nothing `elem` targets
        ]

    skipsFor installProblems upgradeProblems =
      map SkipForeignInstall (nub [Text.takeWhile (/= '/') other | OtherCatalogFolder _ other <- installProblems])
        <> [SkipInstall rest | not (null rest)]
        <> [SkipUpgrade (map UpgradeCheckFailed upgradeProblems) | not (null upgradeProblems)]
      where
        rest = filter (not . isForeign) installProblems
    isForeign = \case
      OtherCatalogFolder {} -> True
      _ -> False

    upgradeItem w item = Just (UpgradeItem item was)
      where
        commitOf = case componentAvailability (entryComponent (workEntry w)) of
          Referenced {} -> installedSourceCommit
          _ -> installedCatalogCommit
        was = commitOf =<< listToMaybe (workUpgrade w)

-- | One item for all the tools of an entry. 'Nothing' without items.
mergeItems :: [PlanItem] -> Maybe PlanItem
mergeItems = \case
  [] -> Nothing
  items@(first : _) -> Just first {planFolders = concatMap planFolders items, planTools = concatMap planTools items}

-- | The name of a catalog Pantry couldn't read.
skippedName :: Skipped -> Text
skippedName = \case
  NotFetched n -> n
  CacheMissing n -> n
  HasProblems n _ -> n
