-- | Command-line interface: argument parsing and dispatch.
module Pantry.Cli
  ( main
  , Command (..)
  , parseArgs
  , parseInvocation
  , versionString
  , printable
  , pathNotes
  , noticeAllowed
  , validateReport
  , renderInstallProblem
  , renderWarning

    -- * @pantry sync@
  , SyncTerminal (..)
  , syncCommand
  ) where

import Control.Exception (finally)
import Control.Monad (forM_, unless, when)
import Data.List (nub, (\\))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Version (showVersion)
import Options.Applicative
import Pantry.Agent (agentProblemText, toolLabel)
import Pantry.Catalogs
import Pantry.Color (ColorWhen (..), Span, colorFor, colorWhenText, diffSpans, labelSpans, printable, renderSpans, widthFor)
import Pantry.Catalog (Component (..), ComponentType (..), Status, Tool (..))
import Pantry.Entries
import Pantry.Hook (HookProblem, hookProblemText)
import Pantry.Install
import Pantry.Manifest (Manifest (..), ManifestCatalog (..), ManifestComponent (..), manifestFile, readManifest)
import Pantry.ManifestEdit (ManifestResult (..), manifestAfterInstall, manifestAfterUninstall)
import Pantry.ManifestInit
import Pantry.ManifestResolve (CatalogMatch (..), resolveManifest)
import Pantry.ManifestState (Managed (..))
import Pantry.SelfUpdate (Version, currentVersion, detectInstallMethod, detectPlatform, parseVersion, settingsFromEnvironment)
import Pantry.SelfUpdate.Command (UpdateEnv (..), UpdateRequest (..), renderOutcome, renderProblem, selfUpdate)
import Pantry.UpdateNotice (withUpdateNotice)
import Pantry.Upgrade
import Pantry.Site
import Pantry.Store qualified as S
import Pantry.Diagnostic (Diagnostic, isError, renderDiagnostic)
import Pantry.Subscriptions (Location (..), Subscription (..), readSubscriptions)
import Pantry.Sync
import Pantry.Validate (validateDir)
import Paths_pantry (version)
import System.Directory (createDirectoryIfMissing, doesFileExist, removePathForcibly)
import System.Environment (getArgs, getExecutablePath, lookupEnv)
import System.Exit (ExitCode (..), exitFailure, exitWith)
import System.FilePath (dropTrailingPathSeparator, splitSearchPath, takeDirectory, takeFileName, (</>))
import System.IO (hFlush, hIsEOF, hIsTerminalDevice, stderr, stdin, stdout)

data Command
  = -- | Check the catalog in this directory.
    Validate FilePath
  | -- | Show the catalogs in the subscriptions file.
    CatalogList
  | -- | Add a catalog: location, @--name@, @--ref@.
    CatalogAdd Text (Maybe Text) (Maybe Text)
  | -- | Stop following a catalog.
    CatalogRemove Text
  | -- | Fetch the latest commit of these catalogs, or of all of them.
    CatalogUpdate [Text]
  | -- | List the entries of every catalog that match, in the format.
    List Filter ListFormat
  | -- | Show one entry.
    Show Text
  | -- | Install entries: names, @--tool@, @--force@, @--yes@,
    -- @--no-manifest@.
    Install [Text] (Maybe Tool) Bool Bool Bool
  | -- | Uninstall entries: names, @--tool@, @--force@, @--no-manifest@.
    Uninstall [Text] (Maybe Tool) Bool Bool
  | -- | Show the state of every install.
    Status
  | -- | Upgrade installs: names, empty for all, @--force@, @--yes@.
    Upgrade [Text] Bool Bool
  | -- | Make the machine match the manifest.
    Sync
      { syncFile :: Maybe FilePath
      -- ^ @--file@.
      , syncYes :: Bool
      , syncForceFlag :: Bool
      , syncUpdate :: Bool
      }
  | -- | Build the browse page: catalog directory, output folder, options.
    Site FilePath FilePath SiteOptions
  | -- | Copy a referenced entry into the catalog: entry, @--dir@.
    Store Text FilePath
  | -- | Compare stored entries with upstream: entry or all, @--dir@.
    Drift (Maybe Text) FilePath
  | -- | Check entries for upstream changes: entry or all, @--dir@.
    Watch (Maybe Text) FilePath
  | -- | Write a manifest that lists every install: @--file@.
    ManifestInit (Maybe FilePath)
  | -- | Replace this binary with a newer release: @--check@, @--version@.
    SelfUpdate Bool (Maybe Version)
  deriving stock (Eq, Show)

main :: IO ()
main = do
  (colors, cmd) <- getArgs >>= handleParseResult . parseInvocation
  out <- Out <$> colorFor colors stdout <*> colorFor colors stderr
  withUpdateNotice (noticeAllowed cmd) (run out cmd)

-- | Returns whether the update notice may follow the command: every
-- command but @self update@, which reports versions itself. @--version@
-- and @--help@ never reach it: the parser prints and exits first. Each
-- command is named, so a new one needs a decision here.
noticeAllowed :: Command -> Bool
noticeAllowed = \case
  SelfUpdate {} -> False
  Validate {} -> True
  CatalogList -> True
  CatalogAdd {} -> True
  CatalogRemove {} -> True
  CatalogUpdate {} -> True
  List {} -> True
  Show {} -> True
  Install {} -> True
  Uninstall {} -> True
  Status -> True
  Upgrade {} -> True
  Sync {} -> True
  Site {} -> True
  Store {} -> True
  Drift {} -> True
  Watch {} -> True
  ManifestInit {} -> True

-- | Whether standard output and standard error get colors.
data Out = Out
  { outColor :: Bool
  , errColor :: Bool
  }

run :: Out -> Command -> IO ()
run out = \case
  Validate dir -> do
    (outputLines, valid) <- validateReport dir <$> validateDir dir
    mapM_ (putLine out) outputLines
    unless valid exitFailure
  CatalogList -> do
    dirs <- defaultDirs
    readSubscriptions (dirsSubscriptions dirs) >>= \case
      Left ds -> (failWith out) (SubscriptionsProblems ds)
      Right subs -> do
        state <- currentCommits dirs subs
        (putText out) (renderSubscriptions state subs)
  CatalogAdd loc name ref -> do
    dirs <- defaultDirs
    addCatalog dirs (AddRequest loc name ref) >>= \case
      Left err -> (failWith out) err
      Right sub -> do
        state <- currentCommits dirs [sub]
        (putLine out) ("added " <> subscriptionName sub <> ": " <> describe state sub)
  CatalogRemove name -> do
    dirs <- defaultDirs
    removeCatalog dirs name >>= \case
      Left err -> (failWith out) err
      Right () -> (putLine out) ("removed " <> name)
  CatalogUpdate names -> do
    dirs <- defaultDirs
    updateCatalogs dirs names >>= \case
      Left err -> (failWith out) err
      Right results -> do
        mapM_ ((putText out) . renderUpdate) results
        unless (all succeeded results) exitFailure
  List f format -> do
    dirs <- defaultDirs
    (entries, skipped, names) <- load dirs
    case filterCatalog f of
      Just c | c `notElem` names -> (failWith out) (UnknownCatalog c)
      _ -> pure ()
    screen <- Screen <$> hIsTerminalDevice stdout <*> widthFor stdout
    putSpans out (renderListSpans format screen (filter (matches f) entries))
    unless (all isNote skipped) exitFailure
  Show arg -> do
    dirs <- defaultDirs
    (entries, _, names) <- load dirs
    case findEntry names arg entries of
      Found e -> (putText out) (renderEntry e)
      Ambiguous es ->
        failText
          ( "\"" <> arg <> "\" is in more than one catalog; name one of: "
              <> Text.intercalate ", " [refName (entryCatalog e) <> "/" <> arg | e <- es]
          )
      NoEntry -> failText ("no entry named \"" <> arg <> "\"; see pantry list")
      NoCatalog c -> (failWith out) (UnknownCatalog c)
  Install names tool force yes noManifest -> do
    dirs <- defaultDirs
    env <- getEnv
    planInstall dirs env (InstallRequest names tool force) >>= \case
      Left problems -> mapM_ ((errText out) . renderInstallProblem) problems >> exitFailure
      Right (warnings, plan) -> do
        mapM_ ((errLine out) . renderWarning) warnings
        (putText out) (renderPlan plan)
        confirmed <- confirm out "install" yes
        unless confirmed exitFailure
        runInstall dirs plan >>= \case
          Left problems -> mapM_ ((errText out) . renderInstallProblem) problems >> exitFailure
          Right (installed, moved) -> do
            mapM_
              (\item -> (putLine out) ("installed " <> qualifiedName (planEntry item) <> installedWhere item))
              [item | item <- plan, any ((== head' (planFolders item)) . installedFolder) installed]
            notes <- notOnPath [cmd | item <- plan, Just cmd <- [planCommand item]]
            mapM_ (errLine out) notes
            mapM_ ((errLine out) . renderMoved) moved
            mapM_ ((errLine out) . approveNote . qualifiedName . planEntry) (codexHooks plan)
            unless noManifest $ do
              path <- manifestFile
              manifestAfterInstall dirs path tool installed >>= showManifest path
  Status -> do
    dirs <- defaultDirs
    installStatus dirs >>= \case
      Left err -> (failWith out) err
      Right statuses -> putSpans out (renderStatusSpans statuses)
  Upgrade names force yes -> do
    dirs <- defaultDirs
    planUpgrade dirs (UpgradeRequest names force) >>= \case
      Left problems -> mapM_ ((errText out) . renderUpgradeProblem) problems >> exitFailure
      Right (notes, items) -> do
        mapM_ showNote notes
        if null items
          then (putLine out) "nothing to upgrade"
          else do
            (putText out) (renderUpgradePlan items)
            confirmed <- confirm out "upgrade" yes
            unless confirmed exitFailure
            runUpgrade dirs items >>= \case
              Left problems -> mapM_ ((errText out) . renderInstallProblem) problems >> exitFailure
              Right (_, moved) -> do
                mapM_
                  (\item -> (putLine out) ("upgraded " <> qualifiedName (planEntry (upgradePlan item)) <> forTools (planTools (upgradePlan item))))
                  items
                mapM_ ((errLine out) . renderMoved) moved
                mapM_ ((errLine out) . approveNote . qualifiedName . planEntry) (codexHooks (map upgradePlan items))
    where
      showNote = \case
        AlreadyUpToDate n -> (putLine out) (n <> " is up to date")
        ToolDropped n t f -> (errLine out) ("note: " <> n <> " no longer works with " <> toolText t <> "; left " <> Text.pack f <> " as it is")
        SkippedChanged n t f ->
          (errLine out) ("note: skipped " <> n <> maybe "" ((" for " <>) . toolText) t <> ": " <> Text.pack f <> " changed since Pantry installed it; name it with --force to replace it")
        SkippedUnavailable n why -> (errLine out) ("note: skipped " <> n <> ": " <> unavailableText why)
        SkippedBroken n -> (errLine out) ("note: " <> n <> " is broken; use --force to upgrade it anyway")
        SkippedRetired n r -> (errLine out) ("note: " <> retiredText n r)
        UpgradingDeprecated n r caveats ->
          (errLine out) ("warning: " <> n <> " is deprecated" <> maybe (maybe "" (": " <>) caveats) (\x -> "; use " <> x <> " instead") r)
  Uninstall names tool force noManifest -> do
    dirs <- defaultDirs
    before <- readInstalls dirs
    uninstall dirs (UninstallRequest names tool force) >>= \case
      Left problems -> mapM_ ((errText out) . renderUninstallProblem) problems >> exitFailure
      Right (removed, moved) -> do
        mapM_ (putLine out . renderUninstalled) removed
        mapM_ ((errLine out) . renderMoved) moved
        unless noManifest $ do
          path <- manifestFile
          left <- map installedFolder <$> readInstalls dirs
          manifestAfterUninstall dirs path (filter ((`notElem` left) . installedFolder) before) >>= showManifest path
  Sync file yes force update -> do
    dirs <- defaultDirs
    env <- getEnv
    path <- maybe manifestFile pure file
    let terminal = SyncTerminal {termOut = putText out, termErr = errText out, termAsk = \verb -> confirm out verb yes}
    syncCommand terminal dirs env path (SyncRequest force) update >>= exitWith
  Site dir outDir opts ->
    buildSite opts dir outDir >>= \case
      Left ds -> mapM_ ((putLine out) . renderDiagnostic) ds >> exitFailure
      Right file -> (putLine out) ("wrote " <> Text.pack file)
  Store name dir ->
    defaultDirs >>= \dirs ->
    S.store dirs dir name >>= \case
      Left problem -> mapM_ (errLine out) (renderMaintainProblem problem) >> exitFailure
      Right result -> (putLine out) ("stored " <> S.storeEntry result <> " in " <> Text.pack (S.storeFolder result) <> ", from " <> S.storeFrom result)
  Drift wanted dir ->
    defaultDirs >>= \dirs ->
    S.drift dirs dir wanted >>= \case
      Left problem -> mapM_ (errLine out) (renderMaintainProblem problem) >> exitFailure
      Right ds -> case wanted of
        Just _ -> forM_ ds $ \entryDrift ->
          if S.driftFiles entryDrift == 0 then (putLine out) (S.driftEntry entryDrift <> " has no local changes") else putSpans out (diffSpans (S.driftDiff entryDrift))
        Nothing -> forM_ ds $ \entryDrift ->
          (putLine out) (S.driftEntry entryDrift <> ": " <> if S.driftFiles entryDrift == 0 then "no local changes" else plural (S.driftFiles entryDrift) "file changed" "files changed")
  Watch wanted dir ->
    defaultDirs >>= \dirs ->
    S.watch dirs dir wanted >>= \case
      Left problem -> mapM_ (errLine out) (renderMaintainProblem problem) >> exitFailure
      Right (moved, problems) -> do
        forM_ moved $ \entryMoved ->
          (putLine out) (S.movedEntry entryMoved <> ": " <> plural (S.movedCount entryMoved) "new commit changes" "new commits change" <> " " <> S.movedPath entryMoved <> " (" <> Text.take 7 (S.movedOld entryMoved) <> " to " <> Text.take 7 (S.movedNew entryMoved) <> ")")
        mapM_ (mapM_ (errLine out) . renderMaintainProblem) problems
        if null problems
          then case (moved, wanted) of
            ([], Just name) -> (putLine out) (name <> ": no upstream changes")
            ([], Nothing) -> (putLine out) "no upstream changes"
            _ -> pure ()
          else exitFailure
  ManifestInit file -> do
    dirs <- defaultDirs
    env <- getEnv
    path <- maybe manifestFile pure file
    initManifest dirs env path >>= \case
      Left problem -> (errText out) (renderInitProblem path problem) >> exitFailure
      Right (InitResult written leftOut) -> do
        let count n one many' = plural (length n) one many'
        (putLine out) ("wrote " <> Text.pack path <> ": " <> count (manifestComponents written) "component" "components" <> " from " <> count (manifestCatalogs written) "catalog" "catalogs")
        mapM_ (errLine out) $
          [ "note: catalog " <> mcName c <> " is the folder " <> Text.pack dir <> ", so this manifest won't work on another machine"
          | c <- manifestCatalogs written
          , LocalPath dir <- [mcLocation c]
          ]
            <> map renderLeftOut leftOut
  SelfUpdate True (Just _) -> failText "use --check or --version, not both"
  SelfUpdate check wanted -> do
    let request = if check then CheckOnly else UpdateTo wanted
    settings <- settingsFromEnvironment
    binary <- getExecutablePath
    method <- detectInstallMethod binary
    platform <- detectPlatform
    let env = UpdateEnv {envSettings = settings, envBinary = binary, envCurrent = currentVersion, envPlatform = platform, envInstallMethod = method}
    selfUpdate env request >>= \case
      Left problem -> failText (renderProblem problem)
      Right outcome -> (putLine out) (renderOutcome outcome)
  where
    head' = \case
      x : _ -> x
      [] -> ""
    showManifest path result = do
      when (manifestChanged result) $ (putLine out) ("updated the manifest, " <> Text.pack path)
      mapM_ (errLine out) (manifestMessages result)
    qualifiedName = qualified
    -- Read every catalog, and print why any were skipped.
    load dirs =
      loadEntries dirs >>= \case
        Left err -> (failWith out) err
        Right (entries, skipped) -> do
          mapM_ ((errText out) . renderSkipped) skipped
          names <- either (const []) (map subscriptionName) <$> readSubscriptions (dirsSubscriptions dirs)
          pure (entries, skipped, names)
    isNote = \case
      HasProblems {} -> False
      _ -> True
    failText m = (errLine out) ("error: " <> m) >> exitFailure
    succeeded = \case
      Kept {} -> False
      UpdateFailed {} -> False
      _ -> True

-- | How 'syncCommand' talks to the user. Tests give their own.
data SyncTerminal = SyncTerminal
  { termOut :: Text -> IO ()
  -- ^ Prints on standard output.
  , termErr :: Text -> IO ()
  -- ^ Prints on standard error.
  , termAsk :: Text -> IO Bool
  -- ^ Asks whether to go ahead with this verb. With @--yes@, answers yes
  -- without reading standard input.
  }

-- | @pantry sync@ with the manifest at this path. The last argument is
-- @--update@. Returns the exit code, as docs/cli.md describes.
--
-- Until the user says yes, this changes no config, state, or tool folder,
-- apart from what @--update@ fetches. It asks once, before following new
-- catalogs, so that a no never comes after a change.
syncCommand :: SyncTerminal -> Dirs -> Env -> FilePath -> SyncRequest -> Bool -> IO ExitCode
syncCommand term dirs env path request update =
  readManifest path >>= \case
    Left ds -> termErr term (renderDiagnostics ds) >> pure (ExitFailure 1)
    Right Nothing -> do
      err ("error: no manifest at " <> Text.pack path <> "; create it, or name another file with --file")
      pure (ExitFailure 1)
    Right (Just manifest) -> do
      first <- withPlanningDirs dirs $ \planning -> do
        when update (updateUsed planning manifest)
        planSync planning env request manifest
      if null (syncFollow first)
        then do
          _ <- report [] first
          if syncPlanIsEmpty first
            then nothingToDo first
            else out (renderSyncPlan first) >> asked (carryOut first)
        else do
          shown <- report [] first
          out (renderSyncPlan first)
          out "Pantry follows new catalogs first, then shows the plan with their entries and installs them without asking again.\n"
          asked $ do
            forM_ (syncFollow first) $ \(name, loc) ->
              addCatalog dirs (followRequest name loc) >>= \case
                Left e -> termErr term ("error: couldn't follow " <> name <> ": " <> Text.drop (Text.length "error: ") (renderError e))
                Right _ -> out ("followed " <> name <> "\n")
            second <- planSync dirs env request manifest
            -- What is still to follow failed just now, so don't try again.
            let final = second {syncFollow = []}
            _ <- report shown final
            if syncPlanIsEmpty final
              then nothingToDo final
              else out (renderSyncPlan final) >> carryOut final
  where
    out = termOut term
    err = termErr term . (<> "\n")
    asked go = termAsk term "sync" >>= \yes -> if yes then go else pure (ExitFailure 1)
    followRequest name = \case
      GitUrl url ref -> AddRequest url (Just name) ref
      LocalPath dir -> AddRequest (Text.pack dir) (Just name) Nothing

    -- Prints the notes and the skipped entries, without the messages
    -- already shown. Returns every message shown so far.
    report shown p = do
      let waiting = not (null (syncFollow p))
          messages =
            nub $
              ["note: " <> n <> "\n" | n <- syncNotes p]
                <> concat [renderSyncSkip q s | (q, s) <- syncSkipped p, not (waiting && s == SkipNotFollowedYet)]
      mapM_ (termErr term) (messages \\ shown)
      pure (shown <> messages)

    nothingToDo p = out "nothing to sync\n" >> pure (syncExitCode p (SyncResult [] [] [] [] []))

    carryOut p = do
      result <- runSync dirs p
      showResult p result
      pure (syncExitCode p result)

    showResult p result = do
      let worked item = qualified (planEntry item) `notElem` map fst (resultFailed result)
          upgraded = filter worked (map upgradePlan (syncUpgrade p))
          installed = filter worked (syncInstall p)
      forM_ (nub [managedCatalog m <> "/" <> managedEntry m | m <- syncAdopt p]) $ \q -> out ("adopted " <> q <> "\n")
      forM_ upgraded $ \i -> out ("upgraded " <> qualified (planEntry i) <> forTools (planTools i) <> "\n")
      forM_ installed $ \i -> out ("installed " <> qualified (planEntry i) <> installedWhere i <> "\n")
      forM_ (resultUninstalled result) $ \u -> out (renderUninstalled u <> "\n")
      forM_ (resultFailed result <> resultNotUninstalled result) $ \(q, why) -> err ("error: " <> q <> ": " <> why)
      notOnPath [cmd | Just cmd <- map planCommand installed] >>= mapM_ err
      mapM_ (err . renderMoved) (resultMoved result)
      mapM_ (err . approveNote) (nub (map (qualified . planEntry) (codexHooks (upgraded <> installed))))

    -- Fetches the followed catalogs that an entry of the manifest uses. A
    -- failed fetch is reported, and sync goes on with the copy it has. This
    -- runs before the question, so it takes the folders for planning.
    updateUsed planning manifest =
      readSubscriptions (dirsSubscriptions planning) >>= \case
        -- Planning reports these problems.
        Left _ -> pure ()
        Right subs -> do
          let (found, _, _) = resolveManifest subs manifest
              used = nub [name | c <- manifestComponents manifest, Just (Followed name) <- [Map.lookup (compCatalog c) found]]
          unless (null used) $
            updateCatalogs planning used >>= \case
              Left e -> termErr term (renderError e)
              Right results -> forM_ results $ \case
                r@(UpdateFailed {}) -> termErr term ("error: " <> renderUpdate r)
                r@(Kept {}) -> termErr term ("error: " <> renderUpdate r)
                Local _ -> pure ()
                r -> out (renderUpdate r)

-- | Runs what comes before the question on these folders: the fetch of
-- @--update@, and planning. Reading a missing subscriptions file creates
-- it, and nothing may before the user says yes, so then the action gets a
-- scratch path in the cache for it.
withPlanningDirs :: Dirs -> (Dirs -> IO a) -> IO a
withPlanningDirs dirs plan = do
  exists <- doesFileExist (dirsSubscriptions dirs)
  if exists
    then plan dirs
    else do
      let scratch = takeDirectory (dirsCache dirs) </> "sync-plan"
      removePathForcibly scratch
      createDirectoryIfMissing True scratch
      plan dirs {dirsSubscriptions = scratch </> "catalogs.yaml"} `finally` removePathForcibly scratch

-- | The messages for an entry that @pantry sync@ leaves as it is.
renderSyncSkip :: Text -> SyncSkip -> [Text]
renderSyncSkip q = \case
  SkipInstall ps -> map renderInstallProblem ps
  SkipUpgrade ps -> map renderUpgradeProblem ps
  SkipRefConflict wanted have -> ["error: " <> q <> ": the manifest wants its catalog at " <> ref wanted <> ", and you follow it at " <> ref have <> "\n"]
  SkipNotFollowedYet -> ["error: " <> q <> ": its catalog isn't followed\n"]
  SkipEdited changes -> ["note: skipped " <> q <> ": its files changed since Pantry installed it; use --force to replace or delete them\n" <> Text.concat (map renderFileChange changes)]
  SkipForeignInstall other -> ["error: " <> q <> ": " <> other <> "/" <> Text.drop 1 (Text.dropWhile (/= '/') q) <> " is installed in its place; use --force to replace it\n"]
  where
    ref = maybe "its default branch" (\r -> "\"" <> r <> "\"")

-- | @ for TOOL, TOOL@, or nothing for a CLI.
forTools :: [Tool] -> Text
forTools ts = if null ts then "" else " for " <> Text.intercalate ", " (map toolText ts)

-- | What was uninstalled, and from where: its tools, or a CLI's command.
renderUninstalled :: Uninstalled -> Text
renderUninstalled (Uninstalled n ts cmd) =
  "uninstalled " <> n <> maybe (" from " <> Text.intercalate ", " (map toolText ts)) ((" and the command " <>) . Text.pack) cmd

-- | Where an entry was installed: its tools, or a CLI's command.
installedWhere :: PlanItem -> Text
installedWhere item = case planCommand item of
  Just cmd -> " as the command " <> Text.pack cmd
  Nothing -> forTools (planTools item)

-- | Print an error and exit with code 1.
failWith :: Out -> CatalogError -> IO a
failWith out err = do
  (errText out) (renderError err)
  exitFailure

renderError :: CatalogError -> Text
renderError = \case
  SubscriptionsProblems ds -> renderDiagnostics ds
  CatalogProblems ds -> "error: the catalog has problems, so Pantry didn't add it:\n" <> renderDiagnostics ds
  NameTaken n -> line ("a catalog named " <> q n <> " already exists; choose another name with --name")
  InvalidName n -> line (q n <> " isn't a valid catalog name; start with a lowercase letter or digit, use only lowercase letters, digits, and hyphens, and choose one with --name")
  UnknownCatalog n -> line ("no catalog named " <> q n <> "; see pantry catalog list")
  InvalidLocation m -> line m
  GitMissing -> line "git isn't installed; Pantry needs it to fetch catalogs"
  GitFailed m -> line ("git failed: " <> m)
  where
    line m = "error: " <> m <> "\n"
    q n = "\"" <> n <> "\""

renderDiagnostics :: [Diagnostic] -> Text
renderDiagnostics = Text.unlines . map renderDiagnostic

-- | What @pantry validate@ prints for the catalog in this directory and
-- the problems found in it, and whether the catalog is valid. Problems
-- come in the order given. The catalog is valid when none is an error,
-- and then the last line says so.
validateReport :: FilePath -> [Diagnostic] -> ([Text], Bool)
validateReport dir diagnostics
  | valid = (problemLines <> [Text.pack (dir </> "catalog.yaml") <> ": valid"], True)
  | otherwise = (problemLines, False)
  where
    problemLines = map renderDiagnostic diagnostics
    valid = not (any isError diagnostics)

renderWarning :: Warning -> Text
renderWarning = \case
  ClaudeXdgOnly -> "warning: claude-code: ~/.claude doesn't exist but $XDG_CONFIG_HOME/claude does; set CLAUDE_CONFIG_DIR to use it"
  IsExperimental n -> "warning: " <> n <> " is experimental and may change without notice"
  IsDeprecated n replacement caveats ->
    "warning: " <> n <> " is deprecated" <> case (replacement, caveats) of
      (Just r, _) -> "; use " <> r <> " instead"
      (Nothing, Just c) -> ": " <> c
      (Nothing, Nothing) -> ""

-- | The lines Pantry prints for a problem of @store@, @drift@, or
-- @watch@.
renderMaintainProblem :: S.MaintainProblem -> [Text]
renderMaintainProblem = \case
  S.CatalogProblems file ds -> ("error: " <> Text.pack file <> " has problems:") : map renderDiagnostic ds
  S.NoSuchEntry name file -> ["error: no entry " <> name <> " in " <> Text.pack file]
  S.AlreadyStored name path -> ["error: " <> name <> " is already stored, in " <> Text.pack path]
  S.NothingToCopy name -> ["error: " <> name <> " is planned, so there's nothing to copy from"]
  S.FolderExists folder -> ["error: " <> Text.pack folder <> " already exists"]
  S.NotStored name -> ["error: " <> name <> " isn't stored, so there's nothing to compare"]
  S.NoSourceCommit name -> ["error: " <> name <> " has no source.commit to compare with"]
  S.NotOnDefaultBranch name repo -> ["error: " <> name <> ": source.commit isn't on " <> repo <> "'s default branch"]
  S.SourceFailed p -> Text.lines (renderInstallProblem p)
  S.PathNotAdded name folder ->
    ["error: copied " <> name <> " to " <> Text.pack folder <> ", but couldn't add its path to catalog.yaml; add this line to the entry: path: " <> Text.pack folder]

-- | Renders why @pantry manifest init@ wrote nothing at this path.
renderInitProblem :: FilePath -> InitProblem -> Text
renderInitProblem path = \case
  ManifestExists -> "error: " <> Text.pack path <> " already exists, so Pantry didn't write a manifest\n"
  InitLoadFailed err -> renderError err
  InitInvalid ds -> "error: the manifest would have problems, so Pantry didn't write it:\n" <> renderDiagnostics ds

-- | Renders the note for an install the new manifest doesn't list.
renderLeftOut :: LeftOut -> Text
renderLeftOut = \case
  CatalogNotFollowed n c -> "note: left out " <> n <> ", because you no longer follow the catalog " <> c
  SameEntryName n other -> "note: left out " <> n <> ", because " <> other <> " has the same entry name"
  SamePlace n c other -> "note: left out " <> n <> ", because the catalogs " <> c <> " and " <> other <> " are in the same place"

-- | A count and the words that follow it, singular for 1.
plural :: Int -> Text -> Text -> Text
plural 1 one _ = "1 " <> one
plural n _ many' = Text.pack (show n) <> " " <> many'

renderInstallProblem :: InstallProblem -> Text
renderInstallProblem = \case
  LoadFailed err -> renderError err
  LookupFailed arg l -> case l of
    Ambiguous es -> line ("\"" <> arg <> "\" is in more than one catalog; name one of: " <> Text.intercalate ", " [refName (entryCatalog e) <> "/" <> arg | e <- es])
    NoCatalog c -> renderError (UnknownCatalog c)
    _ -> line ("no entry named \"" <> arg <> "\"; see pantry list")
  LookupSkipped arg skipped
    | "/" `Text.isInfixOf` arg -> Text.concat (map (asError . renderSkipped) skipped)
    | otherwise -> line ("no entry named \"" <> arg <> "\"; see pantry list") <> Text.concat (map renderSkipped skipped)
  IsPlanned n -> line (n <> " is planned, so it can't be installed yet")
  IsBroken n caveats -> line (n <> " is broken" <> (if Text.null caveats then "" else ": " <> caveats) <> "; use --force to install it anyway")
  IsRetired n replacement -> line (n <> " is retired" <> maybe "" (\r -> "; use " <> r <> " instead") replacement)
  NotInstallable n t -> line (n <> " is a " <> typeText t <> "; Pantry installs only skills, agents, hooks, and CLIs for now")
  CliWithTool n -> line (n <> " is a cli, which doesn't install into a tool; leave out --tool")
  NoCliProgram n -> line (n <> " has no bin/" <> snd (Text.breakOnEnd "/" n))
  CliNotExecutable n -> line (n <> ": bin/" <> snd (Text.breakOnEnd "/" n) <> " isn't executable")
  DoesntWorkWith n t -> line (n <> " doesn't work with " <> toolText t)
  CantInstallInto t -> line ("Pantry can't install into " <> toolText t <> " yet")
  NoTool n -> line (n <> ": no tool to install into; Pantry found neither Claude Code nor Codex")
  NoSkillMd n -> line (n <> " has no SKILL.md")
  NameMismatch n other -> line (n <> ": SKILL.md is named \"" <> other <> "\", not \"" <> snd (Text.breakOnEnd "/" n) <> "\"")
  NoAgentFile n f t -> line (n <> " has no " <> Text.pack f <> ", which " <> toolText t <> " needs")
  BadAgentFile n f t why -> line (n <> ": " <> Text.pack f <> " isn't an agent " <> toolLabel t <> " loads: " <> agentProblemText why)
  AgentNameMismatch n f other expected -> line (n <> ": " <> Text.pack f <> " is named \"" <> other <> "\", not \"" <> expected <> "\"")
  NoHooksFile n -> line (n <> " has no hooks/hooks.json")
  BadHooksFile n t why -> line (n <> ": hooks/hooks.json isn't a hook " <> toolLabel t <> " runs: " <> hookProblemText why)
  BadCodexHooks f why -> line (badCodexHooks f why)
  MissingRequires n t missing -> line (n <> " requires " <> Text.intercalate ", " missing <> ", which " <> (if length missing == 1 then "isn't" else "aren't") <> " installed" <> maybe "" ((" for " <>) . toolText) t)
  NoLicense n up -> line (n <> ": no license file in " <> up <> " or the folders above it")
  FolderNotOurs f -> line (Text.pack f <> " exists and Pantry didn't install it; use --force to replace it")
  FolderChanged f -> line (Text.pack f <> " changed since Pantry installed it; use --force to replace it")
  FetchFailed _ err -> renderError err
  HasSymlink n link -> line (n <> " contains a symlink, " <> Text.pack link <> "; Pantry doesn't copy symlinks")
  OtherCatalogFolder f other -> line (Text.pack f <> " holds " <> other <> "; use --force to replace it")
  CopyFailed n m -> line (n <> ": copying failed: " <> m)
  where
    line m = "error: " <> m <> "\n"

renderUpgradeProblem :: UpgradeProblem -> Text
renderUpgradeProblem = \case
  UpgradeNotInstalled n -> "error: " <> n <> " isn't installed\n"
  UpgradeAmbiguous n names -> "error: \"" <> n <> "\" is installed from more than one catalog; name one of: " <> Text.intercalate ", " names <> "\n"
  CantUpgrade n why -> "error: " <> n <> " can't be upgraded: " <> unavailableText why <> "\n"
  UpgradeFolderChanged f -> "error: " <> Text.pack f <> " changed since Pantry installed it; use --force to replace it\n"
  UpgradeBroken n -> "error: " <> n <> " is broken; use --force to upgrade it anyway\n"
  UpgradeRetired n r -> "error: " <> retiredText n r <> "\n"
  UpgradeCheckFailed p -> renderInstallProblem p
  UpgradeLoadFailed err -> renderError err

-- | Says a retired entry isn't upgraded: @NAME is retired; use REPLACEMENT
-- instead@, or @NAME is retired@ without @replaced_by@.
retiredText :: Text -> Maybe Text -> Text
retiredText n r = n <> " is retired" <> maybe "" (\x -> "; use " <> x <> " instead") r

-- | Asks whether to go ahead with the verb, as install and upgrade do.
-- Returns 'True' without asking when @yes@ is set. Otherwise exits with an
-- error when standard input isn't a terminal, and returns 'False' at the
-- end of input.
confirm :: Out -> Text -> Bool -> IO Bool
confirm out verb yes
  | yes = pure True
  | otherwise = do
      terminal <- hIsTerminalDevice stdin
      if terminal
        then do
          (putText out) (Text.toUpper (Text.take 1 verb) <> Text.drop 1 verb <> "? [y/N] ")
          hFlush stdout
          eof <- hIsEOF stdin
          if eof
            then (putLine out) "" >> pure False
            else do
              answer <- Text.toLower . Text.strip <$> Text.getLine
              pure (answer `elem` ["y", "yes"])
        else (errLine out) ("error: add --yes to " <> verb <> " without asking") >> exitFailure

renderUninstallProblem :: UninstallProblem -> Text
renderUninstallProblem = \case
  NotInstalled n Nothing -> "error: " <> n <> " isn't installed\n"
  NotInstalled n (Just t) -> "error: " <> n <> " isn't installed for " <> toolText t <> "\n"
  AmbiguousInstall n names -> "error: \"" <> n <> "\" is installed from more than one catalog; name one of: " <> Text.intercalate ", " names <> "\n"
  FolderDiffers f changes ->
    "error: " <> Text.pack f <> " changed since Pantry installed it; use --force to delete it\n"
      <> Text.concat (map renderFileChange changes)
  UninstallBadCodexHooks f why -> "error: " <> badCodexHooks f why <> "\n"

-- | One indented line for a difference between an install and its record.
renderFileChange :: FileChange -> Text
renderFileChange = \case
  FileChanged p -> "  changed: " <> Text.pack p <> "\n"
  FileAdded p -> "  added: " <> Text.pack p <> "\n"
  FileDeleted p -> "  deleted: " <> Text.pack p <> "\n"
  HooksChanged p event -> "  changed: " <> Text.pack p <> " (" <> event <> ")\n"
  CommandChanged p -> "  changed: " <> Text.pack p <> "\n"
  CommandDeleted p -> "  deleted: " <> Text.pack p <> "\n"

-- | A note for each folder of these commands that isn't on @PATH@.
notOnPath :: [FilePath] -> IO [Text]
notOnPath cmds = (`pathNotes` cmds) . maybe [] splitSearchPath <$> lookupEnv "PATH"

-- | Given the folders on @PATH@ and the commands installed, a note for
-- each folder of the commands that isn't on @PATH@, naming its commands.
pathNotes :: [FilePath] -> [FilePath] -> [Text]
pathNotes path cmds =
  [ "note: " <> Text.pack dir <> " isn't on your PATH; add it to run " <> Text.intercalate ", " [Text.pack (takeFileName c) | c <- cmds, takeDirectory c == dir] <> " by name"
  | dir <- nub (map takeDirectory cmds)
  , dropTrailingPathSeparator dir `notElem` map dropTrailingPathSeparator path
  ]

-- | Renders why Pantry won't change Codex's @hooks.json@.
badCodexHooks :: FilePath -> HookProblem -> Text
badCodexHooks f why = Text.pack f <> " isn't a hooks file Codex reads: " <> hookProblemText why

-- | Renders the note for other Codex hooks that moved in @hooks.json@.
renderMoved :: HooksMoved -> Text
renderMoved (HooksMoved event n) =
  "note: Codex will ask you to approve " <> Text.pack (show n) <> " " <> event <> " hook" <> (if n == 1 then "" else "s")
    <> " again, because " <> (if n == 1 then "its place" else "their places") <> " in hooks.json changed"

-- | Renders the reminder to approve a hook in Codex.
approveNote :: Text -> Text
approveNote n =
  "note: Codex runs " <> n <> " only after you approve it: start Codex and trust it under \"Hooks need review\", or use /hooks"

-- | The planned hooks that go into Codex.
codexHooks :: [PlanItem] -> [PlanItem]
codexHooks plan = [item | item <- plan, componentType (entryComponent (planEntry item)) == Hook, Codex `elem` planTools item]

-- | Turns a skipped catalog's note into an error, for an entry asked for
-- by its catalog's name. Returns other text unchanged.
asError :: Text -> Text
asError t = maybe t ("error: " <>) (Text.stripPrefix "note: " t)

renderSkipped :: Skipped -> Text
renderSkipped = \case
  NotFetched n -> "note: " <> n <> " isn't fetched yet; run pantry catalog update\n"
  CacheMissing n -> "note: " <> n <> "'s fetched copy is missing; run pantry catalog update\n"
  HasProblems n ds -> "error: " <> n <> " has problems:\n" <> renderDiagnostics ds

renderUpdate :: UpdateResult -> Text
renderUpdate = \case
  Updated n Nothing new -> n <> ": updated to " <> shortCommit new <> "\n"
  Updated n (Just old) new -> n <> ": updated " <> shortCommit old <> " -> " <> shortCommit new <> "\n"
  Unchanged n c -> n <> ": up to date at " <> shortCommit c <> "\n"
  Kept n old ds ->
    n <> ": " <> maybe "not updated" (("kept " <>) . shortCommit) old <> "; the latest commit has problems:\n" <> renderDiagnostics ds
  Local n -> n <> ": a local directory, nothing to fetch\n"
  UpdateFailed n err -> n <> ": " <> Text.drop (Text.length "error: ") (renderError err)

-- | The first 7 characters of a commit hash.
shortCommit :: Text -> Text
shortCommit = Text.take 7

-- | One line per catalog: name, then where it lives, then the fetched
-- commit.
renderSubscriptions :: Map Text Text -> [Subscription] -> Text
renderSubscriptions state subs = Text.unlines (map row subs)
  where
    width = maximum (0 : map (Text.length . subscriptionName) subs)
    row sub = Text.justifyLeft width ' ' (subscriptionName sub) <> "  " <> describe state sub

-- | Where a catalog lives, and for a URL the commit fetched.
describe :: Map Text Text -> Subscription -> Text
describe state (Subscription name loc) = case loc of
  GitUrl u ref -> u <> maybe "" (\r -> " (" <> r <> ")") ref <> " " <> maybe "not fetched" (("at " <>) . shortCommit) (Map.lookup name state)
  LocalPath p -> Text.pack p

-- | Parses the command line into the @--color@ choice and the command.
-- @--color@ goes before or after the command name. When it appears in
-- both places, the one after the name wins. Without it, 'ColorAuto'.
-- With no arguments, shows the help text.
parseInvocation :: [String] -> ParserResult (ColorWhen, Command)
parseInvocation = execParserPure (prefs (showHelpOnEmpty <> subparserInline)) invocationInfo

-- | The @--color@ option: @auto@, @always@, or @never@. Given more than
-- once, the last one wins. Without it, 'ColorAuto'.
colorOption :: Parser ColorWhen
colorOption =
  lastOr ColorAuto
    <$> many
      ( option
          (enumReader (Text.unpack . colorWhenText))
          (long "color" <> metavar "WHEN" <> help "Color the output: auto, always, or never (default: auto)")
      )
  where
    lastOr fallback = foldl (\_ given -> given) fallback

invocationInfo :: ParserInfo (ColorWhen, Command)
invocationInfo =
  info
    (((,) <$> colorOption <*> commands) <**> simpleVersioner versionString <**> helper)
    ( fullDesc
        <> progDesc "Install components from catalogs you choose."
    )

-- | Parse the command line. With no arguments, show the help text.
parseArgs :: [String] -> ParserResult Command
parseArgs = fmap snd . parseInvocation

commands :: Parser Command
commands =
  hsubparser
    ( command
        "catalog"
        ( info
            ( hsubparser
                ( command
                    "list"
                    (info (pure CatalogList) (progDesc "Show the catalogs you follow."))
                    <> command
                      "add"
                      ( info
                          ( CatalogAdd
                              <$> strArgument (metavar "LOCATION" <> help "A git URL, or a catalog directory")
                              <*> optional (strOption (long "name" <> metavar "NAME" <> help "The name to give the catalog"))
                              <*> optional (strOption (long "ref" <> metavar "REF" <> help "The branch or tag to follow"))
                          )
                          (progDesc "Check a catalog and follow it.")
                      )
                    <> command
                      "remove"
                      ( info
                          (CatalogRemove <$> strArgument (metavar "NAME"))
                          (progDesc "Stop following a catalog.")
                      )
                    <> command
                      "update"
                      ( info
                          (CatalogUpdate <$> many (strArgument (metavar "NAME...")))
                          (progDesc "Fetch the latest commit of each catalog, or of the ones named.")
                      )
                )
            )
            (progDesc "Manage the catalogs you follow.")
        )
        <> command
          "list"
          ( info
              ( List
                  <$> ( Filter
                          <$> optional (strOption (long "catalog" <> metavar "NAME" <> help "Only entries in this catalog"))
                          <*> optional (option (enumReader (Text.unpack . typeText)) (long "type" <> metavar "TYPE" <> help "Only entries of this type: skill, agent, hook, script, library, or cli"))
                          <*> optional (option (enumReader (Text.unpack . toolText)) (long "tool" <> metavar "TOOL" <> help "Only entries that work with this tool: claude-code, codex, or cursor"))
                          <*> optional (strOption (long "category" <> metavar "NAME" <> help "Only entries in this category"))
                          <*> switch (long "ready" <> help "Only entries with status ready")
                          <*> many (option statusReader (long "status" <> metavar "STATUS" <> help "Only entries with this status; repeat for any of several: experimental, ready, needs-work, broken, deprecated, retired, or planned"))
                          <*> switch (long "all" <> help "Also list hidden and retired entries")
                      )
                  <*> listFormatOption
              )
              (progDesc "List the entries in your catalogs.")
          )
        <> command
          "show"
          ( info
              (Show <$> strArgument (metavar "NAME" <> help "CATALOG/ENTRY, or ENTRY when only one catalog has it"))
              (progDesc "Show one entry in full.")
          )
        <> command
          "install"
          ( info
              ( Install
                  <$> some (strArgument (metavar "NAME..." <> help "CATALOG/ENTRY, or ENTRY when only one catalog has it"))
                  <*> optional (option (enumReader (Text.unpack . toolText)) (long "tool" <> metavar "TOOL" <> help "Install into this tool only: claude-code or codex"))
                  <*> switch (long "force" <> help "Replace a folder Pantry didn't install, or whose files changed")
                  <*> switch (long "yes" <> help "Install without asking")
                  <*> switch (long "no-manifest" <> help "Leave the manifest as it is")
              )
              (progDesc "Install skills into Claude Code and Codex.")
          )
        <> command
          "uninstall"
          ( info
              ( Uninstall
                  <$> some (strArgument (metavar "NAME..." <> help "CATALOG/ENTRY, or ENTRY"))
                  <*> optional (option (enumReader (Text.unpack . toolText)) (long "tool" <> metavar "TOOL" <> help "Remove from this tool only"))
                  <*> switch (long "force" <> help "Delete the folder even when its files changed")
                  <*> switch (long "no-manifest" <> help "Leave the manifest as it is")
              )
              (progDesc "Remove installed skills.")
          )
        <> command
          "status"
          ( info
              (pure Status)
              (progDesc "Show which installed skills have an update or changed.")
          )
        <> command
          "upgrade"
          ( info
              ( Upgrade
                  <$> many (strArgument (metavar "NAME..." <> help "CATALOG/ENTRY, or ENTRY; none upgrades every install with an update"))
                  <*> switch (long "force" <> help "Replace a folder whose files changed")
                  <*> switch (long "yes" <> help "Upgrade without asking")
              )
              (progDesc "Install the newer version of installed skills.")
          )
        <> command
          "sync"
          ( info
              ( Sync
                  <$> optional (strOption (long "file" <> metavar "PATH" <> help "Read this manifest instead of the default one"))
                  <*> switch (long "yes" <> help "Sync without asking")
                  <*> switch (long "force" <> help "Replace folders Pantry didn't install or whose files changed, uninstall entries whose files changed, and install broken entries")
                  <*> switch (long "update" <> help "Fetch the latest commit of the manifest's catalogs first")
              )
              (progDesc "Make this machine match your manifest.")
          )
        <> command
          "site"
          ( info
              ( Site
                  <$> strArgument (metavar "DIR" <> value "." <> showDefault <> help "Catalog directory")
                  <*> strOption (long "out" <> metavar "OUT" <> value "_site" <> showDefault <> help "Folder to write index.html into")
                  <*> ( SiteOptions
                          <$> optional (strOption (long "repo-url" <> metavar "URL" <> help "The catalog's git URL, for links and the follow command"))
                          <*> strOption (long "ref" <> metavar "REF" <> value "main" <> showDefault <> help "Branch or tag that links to the catalog's files point at")
                      )
              )
              (progDesc "Build a browse page for a catalog.")
          )
        <> command
          "store"
          ( info
              (Store <$> strArgument (metavar "ENTRY" <> help "A referenced entry of the catalog") <*> dirOption)
              (progDesc "Copy a referenced entry into a catalog, so you can change it.")
          )
        <> command
          "drift"
          ( info
              (Drift <$> optional (strArgument (metavar "ENTRY" <> help "A stored entry; none compares every stored entry")) <*> dirOption)
              (progDesc "Show how a catalog's stored copies differ from upstream.")
          )
        <> command
          "watch"
          ( info
              (Watch <$> optional (strArgument (metavar "ENTRY" <> help "An entry with a source.commit; none checks them all")) <*> dirOption)
              (progDesc "Show which entries upstream has changed since their commit.")
          )
        <> command
          "manifest"
          ( info
              ( hsubparser
                  ( command
                      "init"
                      ( info
                          (ManifestInit <$> optional (strOption (long "file" <> metavar "PATH" <> help "Write the manifest here instead of the default place")))
                          (progDesc "Write a manifest that lists everything installed.")
                      )
                  )
              )
              (progDesc "Manage the list of components you want.")
          )
        <> command
          "self"
          ( info
              ( hsubparser
                  ( command
                      "update"
                      ( info
                          selfUpdateRequest
                          (progDesc "Replace this pantry with the latest release, or the version given.")
                      )
                  )
              )
              (progDesc "Manage this copy of pantry.")
          )
        <> command
        "validate"
        ( info
            (Validate <$> strArgument (metavar "DIR" <> value "." <> showDefault <> help "Catalog directory"))
            (progDesc "Check a catalog against the catalog format.")
        )
    )

-- | The options of @pantry self update@: @--check@ and @--version X.Y.Z@.
-- Both are parsed so that @--version@ after @--check@ isn't taken for
-- @pantry --version@; 'run' refuses the pair.
selfUpdateRequest :: Parser Command
selfUpdateRequest =
  SelfUpdate
    <$> switch (long "check" <> help "Say whether a newer release exists, and change nothing")
    <*> optional (option versionReader (long "version" <> metavar "X.Y.Z" <> help "Install this version, older or newer, instead of the latest"))
  where
    versionReader = eitherReader (maybe (Left "expected a version such as 0.9.1") Right . parseVersion . Text.pack)

-- | The format of @pantry list@: @-l@ or @--long@, @--names@, or
-- @--plain@. Only one can be given. Without any, 'Grouped'.
listFormatOption :: Parser ListFormat
listFormatOption =
  flag' Long (short 'l' <> long "long" <> help "One card per entry, with the full description")
    <|> flag' Names (long "names" <> help "Entry names only: in columns in a terminal, one per line otherwise")
    <|> flag' Plain (long "plain" <> help "One table row per entry, for scripts")
    <|> pure Grouped

-- | @--dir DIR@, the catalog directory, defaulting to the current one.
dirOption :: Parser FilePath
dirOption = strOption (long "dir" <> metavar "DIR" <> value "." <> showDefault <> help "Catalog directory")

-- | Read one of a fixed set of values by name.
enumReader :: (Enum a, Bounded a) => (a -> String) -> ReadM a
enumReader name = eitherReader $ \s' ->
  case [x | x <- [minBound .. maxBound], name x == s'] of
    x : _ -> Right x
    [] -> Left ("expected one of: " <> unwords (map name [minBound .. maxBound]))

-- | Read a status for @pantry list --status@: a catalog status, or
-- @planned@ for 'Nothing'.
statusReader :: ReadM (Maybe Status)
statusReader = eitherReader $ \s' ->
  case [x | x <- values, name x == s'] of
    x : _ -> Right x
    [] -> Left ("expected one of: " <> unwords (map name values))
  where
    values = map Just [minBound .. maxBound] <> [Nothing]
    name = Text.unpack . statusText

-- | The version @pantry --version@ prints.
versionString :: String
versionString = showVersion version

-- | Prints text on standard output or standard error, as 'printable', with
-- the labels of 'labelSpans' in color when the stream gets colors.
putText, putLine, errText, errLine :: Out -> Text -> IO ()
putText out = putSpans out . labelSpans
putLine out = putText out . (<> "\n")
errText out = errSpans out . labelSpans
errLine out = errText out . (<> "\n")

-- | Prints spans on standard output or standard error, in color when the
-- stream gets colors.
putSpans, errSpans :: Out -> [Span] -> IO ()
putSpans out = Text.putStr . renderSpans (outColor out)
errSpans out = Text.hPutStr stderr . renderSpans (errColor out)

-- | The recorded commit of each catalog fetched from its current @url@
-- and @ref@.
currentCommits :: Dirs -> [Subscription] -> IO (Map Text Text)
currentCommits dirs subs = do
  state <- readFetched dirs
  pure (Map.fromList [(subscriptionName s, c) | s <- subs, Just c <- [fetchedFor state s]])
