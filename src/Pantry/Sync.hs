-- | Comparing a manifest with the machine, to decide what @pantry sync@
-- does, and doing it. See docs/design.md, "The manifest".
module Pantry.Sync
  ( SyncRequest (..)
  , SyncPlan (..)
  , SyncSkip (..)
  , syncPlanIsEmpty
  , planSync
  , renderSyncPlan

    -- * Syncing
  , SyncResult (..)
  , runSync
  , syncExitCode
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM, forM)
import Data.List (elemIndex, nub, nubBy, partition, sortOn, (\\))
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing, listToMaybe, mapMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog
import Pantry.Catalogs (CatalogError (..), Dirs (..))
import Pantry.Entries
import Pantry.Hook (codexHooksFile, hookProblemText)
import Pantry.Install
import Pantry.Manifest (Manifest (..), ManifestCatalog (..), ManifestComponent (..))
import Pantry.ManifestResolve (CatalogMatch (..), ResolvedComponent (..), resolveManifest)
import Pantry.ManifestState (Managed (..), addManaged, readManaged, removeManagedFolders)
import Pantry.Subscriptions (Location (..), Subscription (..), readSubscriptions)
import Pantry.Upgrade
import System.Directory (doesDirectoryExist)
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory)

-- | What @pantry sync@ was given.
newtype SyncRequest = SyncRequest
  { syncForce :: Bool
  -- ^ @--force@.
  }
  deriving stock (Eq, Show)

-- | What @pantry sync@ would do. Lists of entries are in manifest order.
--
-- An entry in 'syncSkipped' can be in 'syncAdopt', because adopting only
-- records the install. It is in 'syncInstall', 'syncUpgrade', or
-- 'syncUninstall' only when what was skipped is uninstalling a copy in
-- another tool.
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
  -- ^ Installs the manifest made and no longer asks for: one per tool.
  , syncSkipped :: [(Text, SyncSkip)]
  -- ^ Entries left as they are, as @CATALOG/ENTRY@ with the local catalog
  -- name, and why. An entry with unrelated problems appears once for each
  -- kind.
  , syncNotes :: [Text]
  -- ^ Messages that stop nothing, without a @note:@ prefix.
  , syncForced :: Bool
  -- ^ Whether 'runSync' may delete files the user edited: 'syncForce'.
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
  | -- | It has an update, or the manifest no longer asks for it, and the
    -- user edited its files.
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
    Left ds -> loadFailed (SubscriptionsProblems ds)
    Right subs -> do
      loaded <- loadEntries dirs
      statuses <- installStatus dirs
      case (,) <$> loaded <*> statuses of
        Left err -> loadFailed err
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
              (uninstalls, kept) = planUninstalls req world (map subscriptionName subs) (Map.elems catalogMatches) (usable <> conflicted)
              -- What this sync uninstalls doesn't count for @requires@.
              after = world {worldRecords = filter (`notElem` uninstalls) records}
          (failed, items) <- planWork dirs env req after (mapMaybe (decidedWork . snd) decisions)
          let skips =
                [(resolvedName rc, SkipRefConflict wanted have) | rc <- conflicted, Just (RefConflict _ wanted have) <- [matchOf rc]]
                  <> [(resolvedName rc, SkipNotFollowedYet) | rc <- usable, Just (ToFollow _ _) <- [matchOf rc]]
                  <> [(q, s) | (q, d) <- decisions, s <- decidedSkips d]
                  <> failed
                  <> kept
              order = [(compCatalog (rcComponent rc), compEntry (rcComponent rc), resolvedName rc) | rc <- usable <> conflicted]
              names = [q | c <- manifestComponents manifest, (cat, e, q) <- order, cat == compCatalog c, e == compEntry c]
          pure
            SyncPlan
              { syncFollow = nub toFollow
              , syncInstall = [i | (Just i, _) <- items]
              , syncUpgrade = [u | (_, Just u) <- items]
              , syncAdopt = concatMap (decidedAdopt . snd) decisions
              , syncUninstall = uninstalls
              , -- Entries the manifest no longer lists come last.
                syncSkipped = sortOn (fromMaybe (length names) . (`elemIndex` names) . fst) (nub skips)
              , syncNotes =
                  pathNotes
                    <> [claudeXdgNote | ClaudeXdgOnly `elem` warnings]
                    <> concatMap (decidedNotes . snd) decisions
                    <> [ qualified e <> " is experimental and may change without notice"
                       | (Just i, _) <- items
                       , let e = planEntry i
                       , componentStatus (entryComponent e) == Just Experimental
                       ]
              , syncForced = syncForce req
              }
  where
    loadFailed err = do
      managed <- filterM (doesDirectoryExist . managedFolder) =<< readManaged dirs
      let listed = [compCatalog c <> "/" <> compEntry c | c <- manifestComponents manifest]
          -- With nothing listed, the installs to remove carry the error.
          names = if null listed then nub (map managedName managed) else listed
      pure
        SyncPlan
          { syncFollow = []
          , syncInstall = []
          , syncUpgrade = []
          , syncAdopt = []
          , syncUninstall = []
          , syncSkipped = [(q, SkipInstall [LoadFailed err]) | q <- names]
          , syncNotes = pathNotes
          , syncForced = syncForce req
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
                m = managedOf i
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

-- | Finds the installs that came from the manifest and that it no longer
-- asks for: those to uninstall, and those left in place, with why. Takes
-- the names of the followed catalogs, how the manifest's catalogs match
-- them, and every listed entry.
planUninstalls :: SyncRequest -> World -> [Text] -> [CatalogMatch] -> [ResolvedComponent] -> ([Installed], [(Text, SyncSkip)])
planUninstalls req world followed catalogMatches listed = (map statusInstall removable, conflictSkips <> editSkips)
  where
    -- The whole record has to match. When the user has since put another
    -- entry in the folder, that install isn't the manifest's.
    unwanted =
      [ st
      | st <- worldStatuses world
      , managedOf (statusInstall st) `elem` worldManaged world
      , not (any (wants (statusInstall st)) listed)
      ]
    (conflicting, rest) = partition (isJust . conflictOf) unwanted
    (edited, removable) = partition (\st -> not (syncForce req) && not (null (edits st))) rest

    conflictOf st = listToMaybe [SkipRefConflict wanted have | RefConflict name wanted have <- catalogMatches, name == installedCatalog (statusInstall st)]
    conflictSkips = [(nameOf st, s) | st <- conflicting, Just s <- [conflictOf st]]
    editSkips = [(q, SkipEdited (nub (concat [edits st | st <- edited, nameOf st == q]))) | q <- nub (map nameOf edited)]
    nameOf = installedName . statusInstall
    -- As for 'uninstall', a command that is already gone is no edit.
    edits st = [c | c <- statusChanges st, not (isCommandDeleted c)]
    isCommandDeleted = \case
      CommandDeleted {} -> True
      _ -> False

    -- Whether this listed entry is a reason to leave the install.
    wants i rc
      | compEntry (rcComponent rc) /= installedEntry i = False
      | Just t <- installedTool i, Just ts <- compTools (rcComponent rc), t `notElem` ts = False
      | rcLocalName rc == installedCatalog i = True
      -- The install may be from this same catalog, under the name it had
      -- before the user renamed it.
      | installedCatalog i `notElem` followed = True
      -- The entry now comes from another catalog. Where it goes in the same
      -- folder, 'planWork' reports the install, or replaces it with
      -- @--force@.
      | otherwise = case [entryComponent e | e <- worldEntries world, qualified e == resolvedName rc] of
          [] -> True
          c : _ -> componentType c == installedType i && maybe True (\t -> t `elem` componentWorksWith c && t `elem` map folderTool (worldTools world)) (installedTool i)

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

-- Showing the plan ----------------------------------------------------------

-- | The plan as @pantry sync@ prints it before asking: a block for each
-- catalog to follow, and entry to upgrade, install, adopt, and uninstall.
-- Leaves out 'syncSkipped' and 'syncNotes'.
renderSyncPlan :: SyncPlan -> Text
renderSyncPlan p =
  Text.concat (map follow (syncFollow p))
    <> renderUpgradePlan (syncUpgrade p)
    <> renderPlan (syncInstall p)
    <> Text.concat [adopt q [managedFolder m | m <- syncAdopt p, managedName m == q] | q <- nub (map managedName (syncAdopt p))]
    <> Text.concat [remove q [i | i <- syncUninstall p, installedName i == q] | q <- nub (map installedName (syncUninstall p))]
  where
    follow (name, loc) =
      Text.unlines $
        ("follow " <> name)
          : ("  from: " <> place loc)
          : ["  for: " <> Text.intercalate ", " waiting | not (null waiting)]
      where
        waiting = [q | (q, SkipNotFollowedYet) <- syncSkipped p, (name <> "/") `Text.isPrefixOf` q]
    place = \case
      GitUrl url ref -> url <> maybe "" (\r -> " (" <> r <> ")") ref
      LocalPath dir -> Text.pack dir
    adopt q folders =
      Text.unlines (("adopt " <> q) : zipWith (<>) ("  installed in: " : repeat "                ") (map Text.pack folders))
    remove q is = Text.unlines (("uninstall " <> q) : zipWith (<>) ("  from: " : repeat "        ") (map location is))
    location i = Text.pack (installedFolder i) <> case (installedCommand i, installedTool i) of
      (Just (cmd, _), _) -> " (command: " <> Text.pack cmd <> ")"
      (_, Just t) -> " (" <> toolText t <> ")"
      _ -> ""

-- | The @CATALOG/ENTRY@ of an install.
installedName :: Installed -> Text
installedName i = installedCatalog i <> "/" <> installedEntry i

-- | The record that says an install came from the manifest.
managedOf :: Installed -> Managed
managedOf i = Managed (installedFolder i) (installedCatalog i) (installedEntry i)

-- | The @CATALOG/ENTRY@ of a record.
managedName :: Managed -> Text
managedName m = managedCatalog m <> "/" <> managedEntry m

-- Syncing -------------------------------------------------------------------

-- | What 'runSync' did. Entries are @CATALOG/ENTRY@, with the local catalog
-- name.
data SyncResult = SyncResult
  { resultDone :: [Text]
  -- ^ Entries that were upgraded, installed, adopted, or uninstalled.
  , resultFailed :: [(Text, Text)]
  -- ^ Entries that couldn't be upgraded or installed, and why. An entry
  -- that was adopted before its upgrade failed is in both lists.
  , resultMoved :: [HooksMoved]
  -- ^ Other groups in Codex's @hooks.json@ that moved, by event.
  , resultUninstalled :: [Uninstalled]
  -- ^ What was uninstalled, one per entry.
  , resultNotUninstalled :: [(Text, Text)]
  -- ^ Entries with a copy that couldn't be uninstalled, and why. Such an
  -- entry may still have been installed in another tool.
  }
  deriving stock (Eq, Show)

-- | Everything to copy for one entry.
data Step = Step Entry [PlanItem]

-- | Records the adopted installs, and uninstalls what the manifest no
-- longer asks for. Then it upgrades and installs each entry, and records it
-- as coming from the manifest. Doesn't follow the catalogs in
-- 'syncFollow'.
--
-- Uninstalling comes first so that a hook installed by the same sync gets
-- its final place in Codex's @hooks.json@.
--
-- Each entry is copied on its own, after the entries it requires, into
-- every tool or none. When one fails, the others still go ahead, except an
-- entry that requires it and would be left without it.
runSync :: Dirs -> SyncPlan -> IO SyncResult
runSync dirs p = do
  addManaged dirs (syncAdopt p)
  removals <- concat <$> mapM remove (nub (map installedName (syncUninstall p)))
  let removed = [u | (_, Right (us, _)) <- removals, u <- us]
  outcomes <- go [] (requiresOrder steps)
  pure
    SyncResult
      { resultDone = nub (map managedName (syncAdopt p) <> [q | Uninstalled q _ _ <- removed] <> [q | (q, Right _) <- outcomes])
      , resultFailed = [(q, why) | (q, Left why) <- outcomes]
      , resultMoved =
          [ HooksMoved e n
          | (e, n) <- Map.toList (Map.fromListWith (+) [(e, n) | moved <- [m | (_, Right (_, m)) <- removals] <> [m | (_, Right m) <- outcomes], HooksMoved e n <- moved])
          ]
      , resultUninstalled =
          [ Uninstalled q (concat [ts | Uninstalled q' ts _ <- removed, q' == q]) (listToMaybe [cmd | Uninstalled q' _ (Just cmd) <- removed, q' == q])
          | q <- nub [q | Uninstalled q _ _ <- removed]
          ]
      , resultNotUninstalled = [(q, why) | (q, Left why) <- removals]
      }
  where
    items = map upgradePlan (syncUpgrade p) <> syncInstall p
    steps =
      [ Step e [i | i <- items, qualified (planEntry i) == qualified e]
      | e <- nubBy (\a b -> qualified a == qualified b) (map planEntry items)
      ]

    -- Uninstalls an entry's planned copies, one tool at a time, so that a
    -- copy the plan doesn't name stays. A CLI has no tool to name.
    remove q = mapM (fmap (q,) . removeFrom q) (if Nothing `elem` targets then [Nothing] else targets)
      where
        targets = nub [installedTool i | i <- syncUninstall p, installedName i == q]
    removeFrom q target = do
      records <- readInstalls dirs
      -- What 'uninstall' takes for this name and tool. An entry that
      -- changed its type can have a second install there.
      let selected = [installedFolder i | i <- records, installedName i == q, isNothing target || installedTool i == target]
          others = filter (`notElem` map installedFolder (syncUninstall p)) selected
      if not (null others)
        then pure (Left ("it's also installed in " <> Text.intercalate ", " (map Text.pack others) <> ", which the manifest didn't ask to remove; use pantry uninstall to remove both"))
        else
          try (uninstall dirs (UninstallRequest [q] target (syncForced p))) >>= \case
            Left (e :: IOException) -> pure (Left ("uninstalling failed: " <> Text.pack (show e)))
            Right (Left problems) -> pure (Left (Text.intercalate "; " (map uninstallProblem problems)))
            Right (Right done) -> removeManagedFolders dirs selected >> pure (Right done)

    -- The first argument holds the entries that failed so far.
    go _ [] = pure []
    go failed (step@(Step entry _) : rest) = do
      records <- readInstalls dirs
      outcome <- case unmet failed records step of
        why : _ -> pure (Left why)
        [] -> runStep step
      let q = qualified entry
      ((q, outcome) :) <$> go ([q | Left _ <- [outcome]] <> failed) rest

    -- 'runInstall' copies all of an entry's folders before it moves any
    -- into place. It reports a failed copy, and throws when a move fails.
    runStep (Step _ is) =
      try (runInstall dirs is) >>= \case
        Left (e :: IOException) -> pure (Left (Text.pack (show e)))
        Right (Left problems) -> pure (Left (Text.intercalate "; " (map copyProblem problems)))
        Right (Right (installed, moved)) -> do
          addManaged dirs (map managedOf installed)
          pure (Right moved)

-- | Why an entry can't go ahead now that these entries failed: each one it
-- requires that isn't installed where it's needed. An entry whose upgrade
-- failed is still installed, so it counts, as it does for
-- @pantry install@.
unmet :: [Text] -> [Installed] -> Step -> [Text]
unmet failed records (Step entry is) =
  [ "it requires " <> r <> ", which couldn't be installed"
  | r <- requiredNames entry
  , r `elem` failed
  , not (all (has r) targets)
  ]
  where
    targets = case concatMap planTools is of
      [] -> [Nothing]
      ts -> map Just ts
    has r target = any (\i -> installedCatalog i <> "/" <> installedEntry i == r && counts target (installedTool i)) records
    counts _ Nothing = True
    counts (Just t) (Just t') = t == t'
    counts Nothing (Just t) = t `elem` componentWorksWith (entryComponent entry)

-- | The entries this one requires, as @CATALOG/ENTRY@. They come from its
-- own catalog.
requiredNames :: Entry -> [Text]
requiredNames e = [refName (entryCatalog e) <> "/" <> locValue r | r <- componentRequires (entryComponent e)]

-- | Puts each step after the steps of the entries it requires, and keeps
-- the order otherwise. Entries that require each other stay in some order.
requiresOrder :: [Step] -> [Step]
requiresOrder steps = reverse (snd (foldl' visit ([], []) steps))
  where
    visit (seen, out) step@(Step e _)
      | qualified e `elem` seen = (seen, out)
      | otherwise =
          let needed = [s | r <- requiredNames e, s@(Step e' _) <- steps, qualified e' == r]
              (seen', out') = foldl' visit (qualified e : seen, out) needed
           in (seen', step : out')

-- | Why a copy failed, without the entry's name. Covers what 'runInstall'
-- returns: a failed copy, or upstream files that couldn't be fetched.
copyProblem :: InstallProblem -> Text
copyProblem = \case
  CopyFailed _ m -> "copying failed: " <> m
  FetchFailed _ (GitFailed m) -> "git failed: " <> m
  FetchFailed _ GitMissing -> "git isn't installed; Pantry needs it to fetch upstream files"
  HasSymlink _ link -> "it contains a symlink, " <> Text.pack link <> "; Pantry doesn't copy symlinks"
  other -> Text.pack (show other)

-- | Why uninstalling a copy failed, without the entry's name.
uninstallProblem :: UninstallProblem -> Text
uninstallProblem = \case
  NotInstalled _ _ -> "it's no longer installed"
  FolderDiffers f _ -> Text.pack f <> " changed since Pantry installed it; use --force to delete it"
  UninstallBadCodexHooks f why -> Text.pack f <> " isn't a hooks file Codex reads: " <> hookProblemText why
  AmbiguousInstall _ names -> "it's installed from more than one catalog: " <> Text.intercalate ", " names

-- | The exit code of a sync that went ahead, or had nothing to do: 0 when
-- the machine matches the manifest, 1 when no entry changed, and 2 when
-- some entries changed and others didn't. The plan is the one given to
-- 'runSync'.
syncExitCode :: SyncPlan -> SyncResult -> ExitCode
syncExitCode p r
  | null (syncSkipped p) && null (resultFailed r) && null (resultNotUninstalled r) = ExitSuccess
  | null (resultDone r) = ExitFailure 1
  | otherwise = ExitFailure 2
