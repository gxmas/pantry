-- | Installing skills, agents, and hooks into Claude Code and Codex, and
-- CLIs on the PATH, and removing them. See docs/installs.md.
module Pantry.Install
  ( -- * Where tools read skills
    Env (..)
  , getEnv
  , ToolFolder (..)
  , Warning (..)
  , toolFolders
  , CliPlace (..)
  , cliPlace

    -- * Installing
  , InstallRequest (..)
  , PlanItem (..)
  , InstallProblem (..)
  , planInstall
  , runInstall
  , renderPlan

    -- * The install record
  , Installed (..)
  , readInstalls
  , installRecordFile
  , cliRecordFile
  , sourcesCache

    -- * For Pantry.Upgrade
  , planOne
  , planBlock
  , Origin (..)
  , locateSource
  , findLicense
  , agentSource
  , copyTree
  , copyHookTree
  , listTree
  , symlinksIn
  , isUnder
  , hexHash
  , cachedSource
  , expectedFiles
  , folderChanges
  , commandChanges
  , qualified

    -- * Uninstalling
  , UninstallRequest (..)
  , FileChange (..)
  , UninstallProblem (..)
  , Uninstalled (..)
  , HooksMoved (..)
  , uninstall
  ) where

import Control.Exception (IOException, finally, try)
import Control.Monad (filterM, forM, forM_)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.Either (lefts, rights)
import Data.List (find, inits, isPrefixOf, nub, partition, sort, sortOn)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.IO qualified as Text
import Data.YAML qualified as Y
import Pantry.Agent (AgentProblem (..), agentFile, agentFileTool, readAgent)
import Pantry.Catalog
import Pantry.Catalogs (CatalogError (..), Dirs (..))
import Pantry.Entries
import Pantry.Git qualified as Git
import Pantry.Hook
  ( HookGroups
  , HookProblem
  , codexGroups
  , codexHooksFile
  , decodeGroups
  , encodeGroups
  , leftOutParts
  , missingGroups
  , pluginManifest
  , readCodexHooks
  , readHooks
  , removeGroups
  , removePrefixed
  , writeCodexHooks
  , addGroups
  )
import Pantry.Skill (skillName)
import Pantry.Subscriptions (Subscription (..), readSubscriptions)
import Pantry.Yaml (andThen, decodeDocument, list, nodePos, optional, problem, quoted, required, runDecode, text, withFields, withFormat)
import System.Directory
import System.Environment (lookupEnv)
import System.FilePath (joinPath, splitDirectories, takeDirectory, takeFileName, (</>))

-- | The environment variables that decide where each tool reads skills.
-- Tests build one by hand. 'Nothing' means the variable isn't set.
data Env = Env
  { envHome :: FilePath
  , envClaudeConfigDir :: Maybe FilePath
  , envCodexHome :: Maybe FilePath
  , envXdgConfigHome :: Maybe FilePath
  , envXdgDataHome :: Maybe FilePath
  , envPantryBinDir :: Maybe FilePath
  }
  deriving stock (Eq, Show)

-- | Read 'Env' from the process: @HOME@, @CLAUDE_CONFIG_DIR@,
-- @CODEX_HOME@, @XDG_CONFIG_HOME@, @XDG_DATA_HOME@, and
-- @PANTRY_BIN_DIR@. An empty variable counts as unset.
getEnv :: IO Env
getEnv =
  Env
    <$> getHomeDirectory
    <*> var "CLAUDE_CONFIG_DIR"
    <*> var "CODEX_HOME"
    <*> var "XDG_CONFIG_HOME"
    <*> var "XDG_DATA_HOME"
    <*> var "PANTRY_BIN_DIR"
  where
    var name = (\v -> if v == Just "" then Nothing else v) <$> lookupEnv name

-- | A tool Pantry found, and the folders to install into.
data ToolFolder = ToolFolder
  { folderTool :: Tool
  , folderSkills :: FilePath
  -- ^ Such as @~/.claude/skills@. May not exist yet.
  , folderAgents :: FilePath
  -- ^ Such as @~/.claude/agents@. May not exist yet.
  , folderHooks :: FilePath
  -- ^ Where hooks go: the skills folder for Claude Code, and
  -- @CODEX_HOME/pantry/hooks@ for Codex. May not exist yet.
  , folderHooksFile :: Maybe FilePath
  -- ^ Codex's @CODEX_HOME/hooks.json@. 'Nothing' for Claude Code. May
  -- not exist yet.
  }
  deriving stock (Eq, Show)

data Warning
  = -- | @CLAUDE_CONFIG_DIR@ isn't set, @~/.claude@ doesn't exist, and
    -- @$XDG_CONFIG_HOME/claude@ does. Pantry skips Claude Code.
    ClaudeXdgOnly
  | -- | The entry's status is @experimental@: the entry's name.
    IsExperimental Text
  | -- | The entry's status is @deprecated@: the entry's name, its
    -- @replaced_by@ as @CATALOG/ENTRY@, and its @caveats@.
    IsDeprecated Text (Maybe Text) (Maybe Text)
  deriving stock (Eq, Show)

-- | The tools Pantry finds, in the order @claude-code@, @codex@, with the
-- rules of docs/installs.md, "Where skills go".
toolFolders :: Env -> IO ([ToolFolder], [Warning])
toolFolders env = do
  claude <- case envClaudeConfigDir env of
    Just dir -> do
      exists <- doesDirectoryExist dir
      pure (if exists then Right (Just dir) else Right Nothing)
    Nothing -> do
      let dir = home </> ".claude"
          xdg = fromMaybe (home </> ".config") (envXdgConfigHome env) </> "claude"
      exists <- doesDirectoryExist dir
      xdgExists <- doesDirectoryExist xdg
      pure $
        if exists
          then Right (Just dir)
          else if xdgExists then Left ClaudeXdgOnly else Right Nothing
  codex <- or <$> mapM doesDirectoryExist (maybe [] pure (envCodexHome env) <> [home </> ".codex"])
  pure
    ( [ToolFolder ClaudeCode (dir </> "skills") (dir </> "agents") (dir </> "skills") Nothing | Right (Just dir) <- [claude]]
        <> [ ToolFolder Codex (home </> ".agents" </> "skills") (codexHome </> "agents") (codexHome </> "pantry" </> "hooks") (Just (codexHome </> "hooks.json"))
           | codex
           ]
    , [w | Left w <- [claude]]
    )
  where
    home = envHome env
    codexHome = fromMaybe (home </> ".codex") (envCodexHome env)

-- | Where CLIs go: their folders, and their commands.
data CliPlace = CliPlace
  { cliFolders :: FilePath
  -- ^ @$XDG_DATA_HOME/pantry/cli@. May not exist yet.
  , cliCommands :: FilePath
  -- ^ @$PANTRY_BIN_DIR@, or @~/.local/bin@. May not exist yet.
  }
  deriving stock (Eq, Show)

-- | Where CLIs go, with the rules of docs/installs.md, "Where installs
-- go".
cliPlace :: Env -> CliPlace
cliPlace env =
  CliPlace
    (fromMaybe (envHome env </> ".local" </> "share") (envXdgDataHome env) </> "pantry" </> "cli")
    (fromMaybe (envHome env </> ".local" </> "bin") (envPantryBinDir env))

-- | What @pantry install@ was given.
data InstallRequest = InstallRequest
  { installNames :: [Text]
  -- ^ Each @CATALOG/ENTRY@ or bare @ENTRY@.
  , installTool :: Maybe Tool
  -- ^ @--tool@.
  , installForce :: Bool
  -- ^ @--force@.
  }
  deriving stock (Eq, Show)

-- | One entry to install, and where.
data PlanItem = PlanItem
  { planEntry :: Entry
  , planFolders :: [FilePath]
  -- ^ The folder each tool gets, @SKILLS_FOLDER/ENTRY@, in the order of
  -- 'planTools'.
  , planTools :: [Tool]
  -- ^ Empty for a CLI, which installs into no tool.
  , planCommand :: Maybe FilePath
  -- ^ The command a CLI's launcher goes to. 'Nothing' for other types.
  }
  deriving stock (Eq, Show)

-- | Why Pantry installs nothing. Names are @CATALOG/ENTRY@, except in
-- 'LookupFailed', which holds the name as given.
data InstallProblem
  = -- | The subscriptions file or a catalog couldn't be read.
    LoadFailed CatalogError
  | LookupFailed Text Lookup
  | -- | No entry has the name, and catalogs that could hold it were
    -- skipped: the name as given, and those catalogs. For @CATALOG/ENTRY@,
    -- only that catalog. For a bare name, every skipped catalog.
    LookupSkipped Text [Skipped]
  | IsPlanned Text
  | -- | The entry's status is @broken@ and @--force@ wasn't given: the
    -- entry's name, and its @caveats@, empty when it has none.
    IsBroken Text Text
  | -- | The entry's status is @retired@, which no flag overrides: the
    -- entry's name, and its @replaced_by@ as @CATALOG/ENTRY@.
    IsRetired Text (Maybe Text)
  | -- | The entry's type isn't skill, agent, hook, or cli.
    NotInstallable Text ComponentType
  | -- | @--tool@ was given for a CLI: the entry's name.
    CliWithTool Text
  | -- | A CLI has no @bin/ENTRY@: the entry's name.
    NoCliProgram Text
  | -- | A CLI's @bin/ENTRY@ isn't executable: the entry's name.
    CliNotExecutable Text
  | -- | @--tool@ names a tool the entry doesn't list in @works_with@.
    DoesntWorkWith Text Tool
  | -- | @--tool cursor@.
    CantInstallInto Tool
  | -- | No tool left to install into.
    NoTool Text
  | NoSkillMd Text
  | -- | The entry's name, and the symlink: its path inside the folder,
    -- or @source.path@ when the link is on the way to the folder.
    HasSymlink Text FilePath
  | -- | The entry's name, the @name@ in @SKILL.md@.
    NameMismatch Text Text
  | -- | An agent has no file for a tool it installs into: the entry's
    -- name, the file, such as @agent.md@, and the tool.
    NoAgentFile Text FilePath Tool
  | -- | The tool wouldn't load the agent file: the entry's name, the file,
    -- the tool, and why.
    BadAgentFile Text FilePath Tool AgentProblem
  | -- | The entry's name, the file, the @name@ it sets, and the name it
    -- must set: @source.name@ when the entry sets it, else the entry's.
    AgentNameMismatch Text FilePath Text Text
  | -- | A hook has no @hooks/hooks.json@: the entry's name.
    NoHooksFile Text
  | -- | The tool wouldn't run the hook: the entry's name, the tool, and
    -- why.
    BadHooksFile Text Tool HookProblem
  | -- | Codex's @hooks.json@ can't be read, so Pantry won't change it: the
    -- file, and why.
    BadCodexHooks FilePath HookProblem
  | -- | The entry's name, the tool, and the missing entries, bare. No
    -- tool for a CLI.
    MissingRequires Text (Maybe Tool) [Text]
  | -- | The entry's name, and @source.path@.
    NoLicense Text Text
  | -- | The folder, or a CLI's command, exists and isn't in the install
    -- record.
    FolderNotOurs FilePath
  | -- | The folder, or a CLI's command, is in the install record, but
    -- its files changed.
    FolderChanged FilePath
  | -- | The folder, or a CLI's command, holds the same entry name from
    -- another catalog: the path, and the install as @CATALOG/ENTRY@.
    OtherCatalogFolder FilePath Text
  | -- | Copying into a temporary folder failed: the entry's name, and the
    -- error. Pantry deleted every temporary folder.
    CopyFailed Text Text
  | -- | Fetching upstream failed: 'Pantry.Catalogs.GitFailed' or
    -- 'Pantry.Catalogs.GitMissing'.
    FetchFailed Text CatalogError
  deriving stock (Eq, Show)

-- | Run every check of docs/installs.md for every name, fetching upstream
-- folders into 'sourcesCache' as needed, and return the plan. Copies
-- nothing into a skills folder. 'Left' holds every problem found.
planInstall :: Dirs -> Env -> InstallRequest -> IO (Either [InstallProblem] ([Warning], [PlanItem]))
planInstall dirs env req =
  loadEntries dirs >>= \case
    Left err -> pure (Left [LoadFailed err])
    Right (entries, skipped) -> do
      names <- either (const []) (map subscriptionName) <$> readSubscriptions (dirsSubscriptions dirs)
      (folders, warnings) <- toolFolders env
      records <- readInstalls dirs
      let lookups = [(arg, findEntry names arg entries) | arg <- nub (installNames req)]
          -- The same entry named twice, such as restate and
          -- official/restate, installs once.
          found = nubOn entryKey [e | (_, Found e) <- lookups]
          lookupProblems = [lookupProblem arg l | (arg, l) <- lookups, not (isFound l)]
          -- Say why when a skipped catalog could hold the missing entry.
          lookupProblem arg NoEntry
            | relevant@(_ : _) <- skippedFor arg = LookupSkipped arg relevant
          lookupProblem arg l = LookupFailed arg l
          skippedFor arg = case Text.breakOn "/" arg of
            (cat, rest) | "/" `Text.isPrefixOf` rest -> [skip | skip <- skipped, skippedCatalog skip == cat]
            _ -> skipped
          -- Two entries with the same name would share a folder.
          clashes =
            [ LookupFailed n (Ambiguous es)
            | n <- nub (map entryName' found)
            , let es = [e | e <- found, entryName' e == n]
            , length es > 1
            ]
          toolProblems = [CantInstallInto Cursor | installTool req == Just Cursor]
          ready = if null toolProblems && null clashes then found else []
      -- A broken entry without --force, or a retired one, isn't
      -- checked further: nothing else would let it install.
      results <-
        forM ready $ \e ->
          maybe (planOne dirs req folders (cliPlace env) records entries found e) (pure . Left . pure) (statusProblem e)
      let problems = lookupProblems <> clashes <> toolProblems <> concat (lefts results)
          statusWarnings = [w | item <- rights results, Just w <- [statusWarning (planEntry item)]]
      pure (if null problems then Right (warnings <> statusWarnings, rights results) else Left problems)
  where
    statusProblem e@(Entry _ c) = case componentStatus c of
      Just Retired -> Just (IsRetired (qualified e) (replacement e))
      Just Broken | not (installForce req) -> Just (IsBroken (qualified e) (fromMaybe "" (componentCaveats c)))
      _ -> Nothing
    statusWarning e@(Entry _ c) = case componentStatus c of
      Just Experimental -> Just (IsExperimental (qualified e))
      Just Deprecated -> Just (IsDeprecated (qualified e) (replacement e) (componentCaveats c))
      _ -> Nothing
    -- replaced_by names an entry in the same catalog.
    replacement (Entry ref c) = (\r -> refName ref <> "/" <> locValue r) <$> componentReplacedBy c
    isFound = \case
      Found _ -> True
      _ -> False
    entryName' = locValue . componentName . entryComponent
    entryKey e = (refName (entryCatalog e), entryName' e)
    nubOn f = foldr (\x acc -> x : filter ((/= f x) . f) acc) []

-- | Check one entry. 'Left' holds every problem with it.
planOne :: Dirs -> InstallRequest -> [ToolFolder] -> CliPlace -> [Installed] -> [Entry] -> [Entry] -> Entry -> IO (Either [InstallProblem] PlanItem)
planOne dirs req folders place records everything requested entry@(Entry ref c)
  | Planned <- componentAvailability c = pure (Left [IsPlanned q])
  | componentType c `notElem` installableTypes = pure (Left [NotInstallable q (componentType c)])
  | isCli, Just _ <- installTool req = pure (Left [CliWithTool q])
  | not isCli, Just t <- installTool req, t `notElem` componentWorksWith c = pure (Left [DoesntWorkWith q t])
  | not isCli && null targets = pure (Left [NoTool q])
  | otherwise =
      locateSource dirs entry >>= \case
        Left problem' -> pure (Left [problem'])
        Right source -> do
          links <- symlinkProblems source
          fileProblems <-
            if null links
              then case componentType c of
                Agent -> concat <$> mapM (checkAgent source . folderTool) targets
                Hook -> checkHooks source
                Cli -> checkCli source
                _ -> checkSkill source
              else pure []
          license <- findLicense source
          folderProblems <-
            if isCli
              then (<>) <$> checkFolder cliFolder <*> checkCommand cliCommand
              else concat <$> mapM (checkFolder . folderFor) targets
          let licenseProblems = [NoLicense q (sourceLabel c) | isNothing license]
              problems = links <> fileProblems <> licenseProblems <> requireProblems <> folderProblems
          pure $
            if null problems
              then
                Right $
                  if isCli
                    then PlanItem entry [cliFolder] [] (Just cliCommand)
                    else PlanItem entry [folderFor t | t <- targets] (map folderTool targets) Nothing
              else Left problems
  where
    q = qualified entry
    name = locValue (componentName c)
    isCli = componentType c == Cli
    targets =
      [ t
      | not isCli
      , t <- folders
      , folderTool t `elem` componentWorksWith c
      , maybe True (== folderTool t) (installTool req)
      ]
    folderFor t =
      ( case componentType c of
          Agent -> folderAgents t
          Hook -> folderHooks t
          _ -> folderSkills t
      )
        </> Text.unpack name
    cliFolder = cliFolders place </> Text.unpack name
    cliCommand = cliCommands place </> Text.unpack name
    -- Pantry can't rename an upstream agent, so its name is source.name.
    agentName = case componentAvailability c of
      Referenced {} -> fromMaybe name (sourceName =<< componentSource c)
      _ -> name
    checkAgent source tool = case agentSource source tool of
      Nothing -> pure [NoAgentFile q (fromMaybe "" (agentFile tool)) tool]
      Just file -> do
        let shown = takeFileName file
        exists <- doesFileExist file
        if not exists
          then pure [NoAgentFile q shown tool]
          else do
            contents <- Text.decodeUtf8Lenient <$> BS.readFile file
            pure $ case readAgent tool contents of
              Left why -> [BadAgentFile q shown tool why]
              Right set
                | set /= agentName -> [AgentNameMismatch q shown set agentName]
                | otherwise -> []
    -- The hooks file must be one each tool runs, and Codex's hooks.json
    -- one Pantry can change.
    checkHooks source = do
      let file = hooksFileIn (sourceFolder source)
      exists <- doesFileExist file
      if not exists
        then pure [NoHooksFile q]
        else do
          bytes <- BS.readFile file
          codexFileProblems <- forM [f | t <- targets, Just f <- [folderHooksFile t]] $ \f ->
            either (\why -> [BadCodexHooks f why]) (const []) <$> readCodexHooks f
          pure $
            [BadHooksFile q (folderTool t) why | t <- targets, Left why <- [readHooks (folderTool t) bytes]]
              <> concat codexFileProblems
    -- A CLI's program is bin/ENTRY, a file you can run.
    checkCli source = do
      let file = sourceFolder source </> cliProgram name
      exists <- doesFileExist file
      if not exists
        then pure [NoCliProgram q]
        else do
          runnable <- isExecutable file
          pure [CliNotExecutable q | not runnable]
    checkSkill source = do
      let file = sourceFolder source </> "SKILL.md"
      exists <- doesFileExist file
      if not exists
        then pure [NoSkillMd q]
        else do
          set <- skillName . Text.decodeUtf8Lenient <$> BS.readFile file
          pure [NameMismatch q n | Just n <- [set], n /= name]
    requireProblems
      | isCli =
          [ MissingRequires q Nothing missing
          | let missing = [locValue r | r <- componentRequires c, not (satisfied Nothing (locValue r))]
          , not (null missing)
          ]
      | otherwise =
          [ MissingRequires q (Just (folderTool t)) missing
          | t <- targets
          , let missing = [locValue r | r <- componentRequires c, not (satisfied (Just (folderTool t)) (locValue r))]
          , not (null missing)
          ]
    -- For a tool, the required entry must be installed for that tool. For
    -- a CLI, for any tool it works with. A required CLI counts once it's
    -- installed.
    satisfied tool r =
      not (installable r)
        || any (\i -> installedEntry i == r && installedCatalog i == refName ref && counts tool (installedTool i)) records
        || any (\e -> refName (entryCatalog e) == refName ref && locValue (componentName (entryComponent e)) == r) requested
    counts _ Nothing = True
    counts (Just tool) (Just t) = t == tool
    counts Nothing (Just t) = t `elem` componentWorksWith c
    -- A required entry that is planned, a script, or a library can't be
    -- installed yet, so it doesn't block this one.
    installable r =
      any
        ( \e ->
            refName (entryCatalog e) == refName ref
              && locValue (componentName (entryComponent e)) == r
              && componentType (entryComponent e) `elem` installableTypes
              && not (isPlanned (entryComponent e))
        )
        everything
    isPlanned x = case componentAvailability x of
      Planned -> True
      _ -> False
    -- Never copy what a link points to. A link on the way to the folder
    -- is reported as source.path.
    symlinkProblems source = do
      inside <- isUnder (sourceTop source) (fromMaybe (sourceFolder source) (sourceFile source))
      if not inside
        then pure [HasSymlink q (Text.unpack (sourceLabel c))]
        else do
          links <- symlinksIn (sourceFolder source)
          pure [HasSymlink q l | l <- links]
    checkFolder folder = do
      exists <- doesPathExist folder
      if not exists || installForce req
        then pure []
        else case find ((== folder) . installedFolder) records of
          Nothing -> pure [FolderNotOurs folder]
          Just i
            | installedCatalog i /= refName ref ->
                pure [OtherCatalogFolder folder (installedCatalog i <> "/" <> installedEntry i)]
          Just i -> do
            -- checkCommand reports a CLI's command.
            changes <- filter (not . commandChange) <$> folderChanges i
            pure [FolderChanged folder | not (null changes)]
    commandChange = \case
      CommandChanged {} -> True
      CommandDeleted {} -> True
      _ -> False
    -- The same rules for a CLI's command, which Pantry records with its
    -- hash.
    checkCommand command = do
      exists <- doesPathExist command
      if not exists || installForce req
        then pure []
        else case find ((== Just command) . fmap fst . installedCommand) records of
          Nothing -> pure [FolderNotOurs command]
          Just i
            | installedCatalog i /= refName ref ->
                pure [OtherCatalogFolder command (installedCatalog i <> "/" <> installedEntry i)]
          Just i -> do
            changes <- commandChanges i
            pure [FolderChanged command | not (null changes)]

-- | The types Pantry installs.
installableTypes :: [ComponentType]
installableTypes = [Skill, Agent, Hook, Cli]

-- | A CLI's program inside its folder: @bin/ENTRY@.
cliProgram :: Text -> FilePath
cliProgram name = "bin" </> Text.unpack name

-- | True for a file whose owner may run it.
isExecutable :: FilePath -> IO Bool
isExecutable file = executable <$> getPermissions file

-- | The launcher Pantry writes for a CLI: runs the program in the folder
-- with the same arguments.
launcher :: FilePath -> BS.ByteString
launcher program =
  Text.encodeUtf8 ("#!/bin/sh\nexec " <> shellQuote (Text.pack program) <> " \"$@\"\n")
  where
    shellQuote t = "'" <> Text.replace "'" "'\\''" t <> "'"

-- | Copy each planned entry into its folders, add a Codex hook's groups
-- to Codex's @hooks.json@, and update the install record. Returns what was
-- installed, and the other groups in @hooks.json@ that moved to an
-- earlier place, by event.
runInstall :: Dirs -> [PlanItem] -> IO (Either [InstallProblem] ([Installed], [HooksMoved]))
runInstall dirs items = flip finally (mapM_ removePathForcibly allTmps) $ do
  -- First copy every entry beside its targets. Nothing is in place yet,
  -- so a failure here installs nothing.
  staged <- forM items $ \item@(PlanItem entry@(Entry ref c) _ _ command) ->
    locateSource dirs entry >>= \case
      Left problem' -> pure (Left problem')
      Right source -> do
        r <- try $ do
          license <- findLicense source
          forM (planTargets item) $ \(tool, folder) -> do
            let tmp = tmpFor folder
            createDirectoryIfMissing True (takeDirectory folder)
            removePathForcibly tmp
            case componentType c of
              Agent -> do
                createDirectory tmp
                forM_ (tool >>= \t -> (,) <$> agentSource source t <*> agentFile t) $ \(from, to) ->
                  copyFile from (tmp </> to)
                forM_ license $ \(path, _) -> copyFile path (tmp </> "LICENSE")
              Hook -> do
                copyHookTree (sourceFolder source) tmp
                case license of
                  Just (path, False) -> copyFile path (tmp </> "LICENSE")
                  _ -> pure ()
                case tool of
                  Just ClaudeCode -> do
                    createDirectoryIfMissing True (tmp </> ".claude-plugin")
                    BS.writeFile (tmp </> pluginJson) (pluginManifest (locValue (componentName c)))
                  _ -> pure ()
              Cli -> do
                copyTree (sourceFolder source) tmp
                case license of
                  Just (path, False) -> copyFile path (tmp </> "LICENSE")
                  _ -> pure ()
                makeExecutable (tmp </> cliProgram (locValue (componentName c)))
              _ -> do
                copyTree (sourceFolder source) tmp
                case license of
                  Just (path, False) -> copyFile path (tmp </> "LICENSE")
                  _ -> pure ()
            files <- hashTree tmp
            groups <-
              if componentType c == Hook && tool == Just Codex
                then either (const Nothing) (Just . codexGroups folder) . readHooks Codex <$> BS.readFile (hooksFileIn tmp)
                else pure Nothing
            -- A CLI's launcher goes beside its command until every copy
            -- is done.
            commandHash <- forM command $ \cmd -> do
              let bytes = launcher (folder </> cliProgram (locValue (componentName c)))
                  cmdTmp = tmpFor cmd
              createDirectoryIfMissing True (takeDirectory cmd)
              removePathForcibly cmdTmp
              BS.writeFile cmdTmp bytes
              makeExecutable cmdTmp
              pure (cmd, hexHash bytes)
            pure
              ( tmp
              , Installed
                  { installedEntry = locValue (componentName c)
                  , installedCatalog = refName ref
                  , installedCatalogCommit = refCommit ref
                  , installedTool = tool
                  , installedFolder = folder
                  , installedFiles = files
                  , installedSourceCommit = case componentAvailability c of
                      Referenced {referencedCommit = h} -> Just (commitHashText h)
                      _ -> Nothing
                  , installedType = componentType c
                  , installedHooks = groups
                  , installedCommand = commandHash
                  , installedVersion = componentVersion c
                  }
              )
        pure $ case r of
          Left (e :: IOException) -> Left (CopyFailed (qualified entry) (Text.pack (show e)))
          Right done -> Right done
  case [p | Left p <- staged] of
    problems@(_ : _) -> pure (Left problems)
    [] -> do
      -- Then move each folder into place, swap a Codex hook's groups in
      -- hooks.json, and record it right away.
      old <- readInstalls dirs
      let go _ moved [] = pure moved
          go record moved ((tmp, i) : rest) = do
            removePathForcibly (installedFolder i)
            renameDirectory tmp (installedFolder i)
            -- Renaming replaces the old launcher in one step, so a shell
            -- running it keeps reading the old file.
            forM_ (installedCommand i) $ \(cmd, _) -> renameFile (tmpFor cmd) cmd
            moved' <- case installedHooks i of
              Just groups -> swapCodexGroups (installedFolder i) groups
              Nothing -> pure []
            let record' = filter ((/= installedFolder i) . installedFolder) record <> [i]
            writeInstalls dirs record'
            go record' (moved <> moved') rest
          done = concat [d | Right d <- staged]
      moved <- go old [] done
      pure (Right (map snd done, totalMoved moved))
  where
    tmpFor folder = takeDirectory folder </> (".pantry-tmp-" <> takeFileName folder)
    allTmps = [tmpFor f | item <- items, f <- planFolders item <> maybe [] pure (planCommand item)]

-- | Each tool and its folder, or for a CLI, no tool and its folder.
planTargets :: PlanItem -> [(Maybe Tool, FilePath)]
planTargets item
  | null (planTools item) = [(Nothing, f) | f <- planFolders item]
  | otherwise = zip (map Just (planTools item)) (planFolders item)

-- | Lets the file's owner run it.
makeExecutable :: FilePath -> IO ()
makeExecutable file = do
  exists <- doesFileExist file
  if exists
    then getPermissions file >>= setPermissions file . setOwnerExecutable True
    else pure ()

-- | The plan as @pantry install@ prints it before asking.
renderPlan :: [PlanItem] -> Text
renderPlan = Text.concat . map (Text.unlines . planBlock "install" Nothing)

-- | One entry's lines in a plan: the verb and the entry, where it comes
-- from, followed by @, was OLD@ when an old commit is given, where it
-- goes, and the agent's name when a referenced agent's @source.name@
-- differs from the entry's.
planBlock :: Text -> Maybe Text -> PlanItem -> [Text]
planBlock verb was (PlanItem entry@(Entry ref c) folders tools command) =
  (verb <> " " <> qualified entry)
    : ("  from: " <> from <> maybe "" ((", was " <>) . Text.take 7) was)
    : intoLines
    <> agentNameLine
    <> caveats
  where
    from = case componentAvailability c of
      Stored {storedPath = p} -> catalogLabel <> ", " <> Text.pack (locValue p)
      Referenced {referencedCommit = h} -> sourceLabelFull <> " at " <> Text.take 7 (commitHashText h)
      Planned -> "nowhere"
    catalogLabel =
      "the catalog " <> refName ref <> maybe (" in " <> Text.pack (refDir ref)) ((" at " <>) . Text.take 7) (refCommit ref)
    sourceLabelFull = maybe "" (\s' -> sourceRepo s' <> " " <> sourcePath s') (componentSource c)
    intoLines = case command of
      Just cmd -> ["  into: " <> Text.pack folder <> " (command: " <> Text.pack cmd <> ")" | folder <- take 1 folders]
      Nothing -> zipWith into [0 :: Int ..] (zip folders tools)
    into i (folder, tool) =
      (if i == 0 then "  into: " else "        ") <> Text.pack folder <> " (" <> toolText tool <> ")"
    caveats = case componentStatus c of
      Just NeedsWork -> ["  caveats: " <> fromMaybe "none listed" (componentCaveats c)]
      Just s | s `elem` [Experimental, Broken, Deprecated] -> ["  caveats: " <> t | Just t <- [componentCaveats c]]
      _ -> []
    agentNameLine = case (componentType c, componentAvailability c, sourceName =<< componentSource c) of
      (Agent, Referenced {}, Just other) | other /= locValue (componentName c) -> ["  agent name: " <> other]
      _ -> []

-- | One entry installed in one tool's folder.
data Installed = Installed
  { installedEntry :: Text
  , installedCatalog :: Text
  , installedCatalogCommit :: Maybe Text
  , installedTool :: Maybe Tool
  -- ^ 'Nothing' for a CLI, which installs into no tool.
  , installedFolder :: FilePath
  , installedFiles :: Map FilePath Text
  -- ^ Each file's path inside the folder, and its SHA-256 hash in
  -- lowercase hex.
  , installedSourceCommit :: Maybe Text
  -- ^ The upstream commit fetched, for a referenced entry. 'Nothing' for
  -- a stored entry, and for installs recorded by Pantry 0.1.0.
  , installedType :: ComponentType
  -- ^ 'Skill', 'Agent', or 'Hook'. 'Skill' for installs recorded by
  -- Pantry 0.2.0 and earlier.
  , installedHooks :: Maybe HookGroups
  -- ^ The groups Pantry added to Codex's @hooks.json@, as it wrote them.
  -- 'Nothing' for everything but a Codex hook.
  , installedCommand :: Maybe (FilePath, Text)
  -- ^ A CLI's launcher, and its SHA-256 hash in lowercase hex. 'Nothing'
  -- for other types.
  , installedVersion :: Maybe Text
  -- ^ The entry's @version@ when it was installed. 'Nothing' when the
  -- entry had none, and for installs recorded by Pantry 0.7.0 and
  -- earlier.
  }
  deriving stock (Eq, Show)

-- | Everything in the install record: @installed.yaml@, then
-- @installed-cli.yaml@. A file that is missing, or can't be read, adds
-- nothing.
readInstalls :: Dirs -> IO [Installed]
readInstalls dirs = (<>) <$> readRecord (installRecordFile dirs) toolDoc <*> readRecord (cliRecordFile dirs) cliDoc
  where
    readRecord path doc = do
      exists <- doesFileExist path
      if not exists
        then pure []
        else do
          bytes <- BL.fromStrict <$> BS.readFile path
          -- Pantry writes these files. When one can't be read, treat it as
          -- empty.
          pure . either (const []) id $
            either (Left . map snd) Right (decodeDocument "install record" bytes)
              >>= either (Left . map snd) Right . runDecode . doc
    toolDoc root =
      withFields "install record" ["format", "installs"] root $ \fs ->
        withFormat fs (fromMaybe [] <$> optional "installs" (list install) fs)
    cliDoc root =
      withFields "install record" ["format", "installs"] root $ \fs ->
        withFormat fs (fromMaybe [] <$> optional "installs" (list cliInstall) fs)
    install key node =
      withFields key ["entry", "type", "version", "catalog", "catalog_commit", "source_commit", "tool", "folder", "files", "hooks"] node $ \fs ->
        Installed
          <$> required "entry" text fs
          <*> required "catalog" text fs
          <*> optional "catalog_commit" text fs
          <*> (Just <$> required "tool" tool fs)
          <*> required "folder" (\k n -> Text.unpack <$> text k n) fs
          <*> required "files" files fs
          <*> optional "source_commit" text fs
          <*> (fromMaybe Skill <$> optional "type" installType fs)
          <*> optional "hooks" groups fs
          <*> pure Nothing
          <*> optional "version" text fs
    cliInstall key node =
      withFields key ["entry", "version", "catalog", "catalog_commit", "source_commit", "folder", "command", "command_sha256", "files"] node $ \fs ->
        (\e cat cc folder fl sc cmd h v -> Installed e cat cc Nothing folder fl sc Cli Nothing (Just (cmd, h)) v)
          <$> required "entry" text fs
          <*> required "catalog" text fs
          <*> optional "catalog_commit" text fs
          <*> required "folder" (\k n -> Text.unpack <$> text k n) fs
          <*> required "files" files fs
          <*> optional "source_commit" text fs
          <*> required "command" (\k n -> Text.unpack <$> text k n) fs
          <*> required "command_sha256" text fs
          <*> optional "version" text fs
    installType key node = text key node `andThen` \t ->
      case [x | x <- [Skill, Agent, Hook], typeText x == t] of
        x : _ -> pure x
        [] -> problem (nodePos node) (quoted key <> " must be skill, agent, or hook")
    groups key node = text key node `andThen` \t ->
      maybe (problem (nodePos node) (quoted key <> " must be hook groups as JSON")) pure (decodeGroups t)
    tool key node = text key node `andThen` \t ->
      case [x | x <- [minBound .. maxBound], toolText x == t] of
        x : _ -> pure x
        [] -> problem (nodePos node) (quoted key <> " is not a tool")
    files key = \case
      Y.Mapping _ _ m ->
        Map.fromList <$> traverse (\(k, v) -> (,) <$> (Text.unpack <$> text key k) <*> text key v) (Map.toList m)
      node -> problem (nodePos node) (quoted key <> " must be a mapping")

-- | @installed.yaml@, beside the state file.
installRecordFile :: Dirs -> FilePath
installRecordFile dirs = takeDirectory (dirsState dirs) </> "installed.yaml"

-- | @installed-cli.yaml@, beside 'installRecordFile'. CLIs are recorded
-- apart so that Pantry 0.6.0 and earlier, which treat an install record
-- they can't read as empty, still read @installed.yaml@.
cliRecordFile :: Dirs -> FilePath
cliRecordFile dirs = takeDirectory (dirsState dirs) </> "installed-cli.yaml"

-- | @sources/@, beside the catalog cache.
sourcesCache :: Dirs -> FilePath
sourcesCache dirs = takeDirectory (dirsCache dirs) </> "sources"

-- | What @pantry uninstall@ was given.
data UninstallRequest = UninstallRequest
  { uninstallNames :: [Text]
  , uninstallTool :: Maybe Tool
  , uninstallForce :: Bool
  }
  deriving stock (Eq, Show)

-- | A difference between an installed folder and the install record.
-- Paths are inside the folder.
data FileChange
  = FileChanged FilePath
  | FileAdded FilePath
  | FileDeleted FilePath
  | -- | A recorded group of a Codex hook isn't in Codex's @hooks.json@ as
    -- Pantry wrote it: the file, and the group's event.
    HooksChanged FilePath Text
  | -- | A CLI's command isn't as Pantry wrote it: its full path.
    CommandChanged FilePath
  | -- | A CLI's command is gone: its full path.
    CommandDeleted FilePath
  deriving stock (Eq, Show)

data UninstallProblem
  = -- | The name as given, and @--tool@.
    NotInstalled Text (Maybe Tool)
  | -- | The bare name, and each @CATALOG/ENTRY@ installed, sorted.
    AmbiguousInstall Text [Text]
  | -- | The folder, and its differences, sorted by path.
    FolderDiffers FilePath [FileChange]
  | -- | Codex's @hooks.json@ can't be read, so Pantry won't change it: the
    -- file, and why.
    UninstallBadCodexHooks FilePath HookProblem
  deriving stock (Eq, Show)

-- | One entry removed, as @CATALOG/ENTRY@, the tools it was removed
-- from, and for a CLI, the command removed.
data Uninstalled = Uninstalled Text [Tool] (Maybe FilePath)
  deriving stock (Eq, Show)

-- | Other groups in Codex's @hooks.json@ that moved to an earlier place
-- when Pantry removed a hook's groups: the event, and how many. Codex
-- asks you to approve each again.
data HooksMoved = HooksMoved Text Int
  deriving stock (Eq, Show)

-- | Remove the named entries. Removes nothing when any name has a
-- problem. Returns what was removed, and the other groups in Codex's
-- @hooks.json@ that moved, by event. 'Left' holds every problem found.
uninstall :: Dirs -> UninstallRequest -> IO (Either [UninstallProblem] ([Uninstalled], [HooksMoved]))
uninstall dirs req = do
  records <- readInstalls dirs
  checked <- forM (nub (uninstallNames req)) $ \arg -> do
    let matching = case Text.breakOn "/" arg of
          (cat, rest)
            | Just e <- Text.stripPrefix "/" rest -> [i | i <- records, installedCatalog i == cat, installedEntry i == e]
            | otherwise -> [i | i <- records, installedEntry i == arg]
        catalogs = sort (nub (map installedCatalog matching))
        selected = [i | i <- matching, maybe True ((== installedTool i) . Just) (uninstallTool req)]
    if length catalogs > 1 && not ("/" `Text.isInfixOf` arg)
      then pure (Left [AmbiguousInstall arg [c <> "/" <> arg | c <- catalogs]])
      else
        if null selected
          then pure (Left [NotInstalled arg (uninstallTool req)])
          else do
            diffs <- forM selected $ \i -> do
              exists <- doesDirectoryExist (installedFolder i)
              -- A command that is already gone is no reason to stop.
              command <- filter (not . isCommandDeleted) <$> commandChanges i
              changes <- if exists then filter (not . isCommandDeleted) <$> folderChanges i else pure command
              unreadable <- case installedHooks i of
                Just _ -> do
                  let f = codexHooksFile (installedFolder i)
                  either (\why -> [UninstallBadCodexHooks f why]) (const []) <$> readCodexHooks f
                Nothing -> pure []
              -- An unreadable hooks.json says nothing about the groups in
              -- it, so report only the folder's own differences alongside it.
              let shown = if null unreadable then changes else [c | c <- changes, not (isHooksChange c)]
              pure (unreadable <> [FolderDiffers (installedFolder i) shown | not (null shown), not (uninstallForce req)])
            let problems = concat diffs
            pure (if null problems then Right selected else Left problems)
  let problems = concat (lefts checked)
  if not (null problems)
    then pure (Left problems)
    else do
      let removed = concat (rights checked)
      forM_ removed (removePathForcibly . installedFolder)
      forM_ removed $ \i -> forM_ (installedCommand i) (removePathForcibly . fst)
      moved <- forM removed $ \i -> case installedHooks i of
        Just groups -> do
          let f = codexHooksFile (installedFolder i)
              -- Without --force the groups are as Pantry wrote them, so
              -- remove exactly those. With it, remove what still runs
              -- from the hook's folder.
              remove
                | uninstallForce req = removePrefixed (installedFolder i)
                | otherwise = removeGroups groups
          readCodexHooks f >>= \case
            Right top -> do
              let (top', m) = remove top
              writeCodexHooks f top'
              pure m
            Left _ -> pure []
        Nothing -> pure []
      let gone = map installedFolder removed
      writeInstalls dirs (filter ((`notElem` gone) . installedFolder) records)
      pure . Right . (,totalMoved (concat moved)) $
        [ Uninstalled (installedCatalog i <> "/" <> installedEntry i) (sort' [t | x <- is, Just t <- [installedTool x]]) (fst <$> installedCommand i)
        | is@(i : _) <- rights checked
        ]
  where
    sort' = sortOn fromEnum . nub
    isCommandDeleted = \case
      CommandDeleted {} -> True
      _ -> False
    isHooksChange = \case
      HooksChanged {} -> True
      _ -> False

-- Helpers -------------------------------------------------------------------

-- | Returns the name of a catalog Pantry skipped.
skippedCatalog :: Skipped -> Text
skippedCatalog = \case
  NotFetched n -> n
  CacheMissing n -> n
  HasProblems n _ -> n

-- | Where an entry's files come from.
data Origin = Origin
  { sourceFolder :: FilePath
  -- ^ The folder to copy, or the folder holding 'sourceFile'.
  , sourceTop :: FilePath
  -- ^ The highest folder to look in for a license file: the catalog's or
  -- the upstream repository's root.
  , sourceFile :: Maybe FilePath
  -- ^ The one file a referenced agent's @source.path@ names.
  }

-- | Find an entry's folder, fetching upstream for a referenced entry.
locateSource :: Dirs -> Entry -> IO (Either InstallProblem Origin)
locateSource dirs entry@(Entry ref c) = case componentAvailability c of
  Stored {storedPath = p} -> pure (Right (Origin (refDir ref </> locValue p) (refDir ref) Nothing))
  Referenced {referencedCommit = h} | Just src <- componentSource c -> do
    let commit = commitHashText h
        (dest, path) = upstreamPaths dirs src commit
        single = singleFile c
    ready <- doesDirectoryExist dest
    fetched <-
      if ready
        then pure (Right ())
        else do
          createDirectoryIfMissing True (takeDirectory dest)
          let tmp = dest <> ".tmp"
          removePathForcibly tmp
          r <- Git.fetchFolder (sourceRepo src) commit (sparsePatterns single path) tmp
          case r of
            Right () -> renameDirectory tmp dest >> pure (Right ())
            Left err -> removePathForcibly tmp >> pure (Left err)
    case fetched of
      Left Git.GitNotFound -> pure (Left (FetchFailed (qualified entry) GitMissing))
      Left (Git.GitError m) -> pure (Left (FetchFailed (qualified entry) (GitFailed m)))
      Right () -> do
        let folder = if null path then dest else dest </> path
            parents = [joinPath ds | ds <- drop 1 (inits (splitDirectories path))]
        exists <- if single then doesFileExist folder else doesDirectoryExist folder
        -- Sparse checkout leaves out a folder reached through a symlink,
        -- so ask git about the folders on the way.
        links <- if exists then pure (Right []) else Git.symlinksAt dest parents
        pure $
          if exists
            then Right (originAt single folder dest)
            else if either (const False) (not . null) links
              then Left (HasSymlink (qualified entry) (Text.unpack (sourcePath src)))
              else Left (FetchFailed (qualified entry) (GitFailed (Text.pack path <> " isn't in " <> sourceRepo src <> " at " <> commit)))
  _ -> pure (Left (IsPlanned (qualified entry)))

-- | Returns where a referenced entry's upstream copy lives in
-- 'sourcesCache', and @source.path@ normalised: no leading or trailing @/@, no @.@, and empty
-- for the repository's root.
upstreamPaths :: Dirs -> Source -> Text -> (FilePath, FilePath)
upstreamPaths dirs src commit = (dest, path)
  where
    path = joinPath [d | d <- splitDirectories (Text.unpack (Text.dropAround (== '/') (sourcePath src))), d /= "."]
    key = hexHash (Text.encodeUtf8 (sourceRepo src <> "\n" <> sourcePath src))
    dest = sourcesCache dirs </> Text.unpack (Text.take 16 key) </> Text.unpack commit

-- | Finds an entry's folder without fetching: the catalog's folder for a
-- stored entry, or the upstream copy already in 'sourcesCache'. 'Nothing' when
-- the upstream copy isn't there, or for a planned entry.
cachedSource :: Dirs -> Entry -> IO (Maybe Origin)
cachedSource dirs (Entry ref c) = case componentAvailability c of
  Stored {storedPath = p} -> pure (Just (Origin (refDir ref </> locValue p) (refDir ref) Nothing))
  Referenced {referencedCommit = h} | Just src <- componentSource c -> do
    let (dest, path) = upstreamPaths dirs src (commitHashText h)
        folder = if null path then dest else dest </> path
        single = singleFile c
    exists <- if single then doesFileExist folder else doesDirectoryExist folder
    pure (if exists then Just (originAt single folder dest) else Nothing)
  _ -> pure Nothing

-- | Lists the files @pantry install@ would copy into a tool's folder for
-- the named entry, with their SHA-256 hashes. For a skill: the folder's
-- files without a top @.git@, and the nearest license file above it as
-- @LICENSE@ when the folder has none. For an agent: the tool's
-- 'agentFile' and @LICENSE@, each when there is one. For a hook: as for a
-- skill, without 'leftOutParts', and with @.claude-plugin/plugin.json@
-- for Claude Code.
expectedFiles :: Origin -> ComponentType -> Maybe Tool -> Text -> IO (Map FilePath Text)
expectedFiles origin ty tool name = do
  license <- findLicense origin
  case ty of
    Agent | Just t <- tool -> do
      agent <- case (,) <$> agentFile t <*> agentSource origin t of
        Just (file, path) -> do
          exists <- doesFileExist path
          if exists then (\h -> [(file, h)]) . hexHash <$> BS.readFile path else pure []
        Nothing -> pure []
      licensed <- case license of
        Just (path, _) -> (\h -> [("LICENSE", h)]) . hexHash <$> BS.readFile path
        Nothing -> pure []
      pure (Map.fromList (agent <> licensed))
    _ -> do
      let folder = sourceFolder origin
          hook = ty == Hook
      entries <- filter (\(rel, _) -> not (hook && leftOut rel)) <$> listTree True folder
      files <- Map.fromList <$> mapM (hashEntry folder) entries
      let manifest = [(pluginJson, hexHash (pluginManifest name)) | hook, tool == Just ClaudeCode]
      licensed <- case license of
        Just (path, False) -> (\h -> Map.insert "LICENSE" h files) . hexHash <$> BS.readFile path
        _ -> pure files
      pure (Map.union (Map.fromList manifest) licensed)

-- | The folder itself, and the license files in it and above it.
-- With the flag set, the path is one file, and the license files are
-- those in its folder and above.
sparsePatterns :: Bool -> FilePath -> [String]
sparsePatterns False "" = ["/*"]
sparsePatterns single path =
  ("/" <> path <> if single then "" else "/")
    : [ "/" <> concatMap (<> "/") ancestor <> file
      | ancestor <- inits' (splitDirectories (if single then takeDirectory path else path))
      , ancestor /= ["."]
      , file <- licenseNames
      ]
  where
    inits' xs = [take n xs | n <- [0 .. length xs]]

-- | True for a referenced agent whose @source.path@ names one file.
singleFile :: Component -> Bool
singleFile c =
  componentType c == Agent
    && any (isJust . agentFileTool . Text.unpack . sourcePath) (componentSource c)

-- | Returns an 'Origin' for a fetched folder, or for one fetched file.
originAt :: Bool -> FilePath -> FilePath -> Origin
originAt single path top
  | single = Origin (takeDirectory path) top (Just path)
  | otherwise = Origin path top Nothing

-- | Returns the file to install into a tool's agents folder: the one
-- file @source.path@ names, when it is for that tool, or the tool's
-- 'agentFile' in the folder. 'Nothing' when there is none for the tool.
agentSource :: Origin -> Tool -> Maybe FilePath
agentSource origin tool = case sourceFile origin of
  Just f -> if agentFileTool f == Just tool then Just f else Nothing
  Nothing -> (sourceFolder origin </>) <$> agentFile tool

licenseNames :: [FilePath]
licenseNames = ["LICENSE", "LICENSE.md", "LICENSE.txt", "COPYING", "COPYING.md", "COPYING.txt"]

-- | The nearest license file: in the folder, or above it up to the top.
-- The flag is 'True' when the file is in the folder itself.
findLicense :: Origin -> IO (Maybe (FilePath, Bool))
findLicense (Origin folder top _) = go folder True
  where
    go dir inside = do
      hits <- filterM doesFileExist [dir </> n | n <- licenseNames]
      case hits of
        f : _ -> pure (Just (f, inside))
        []
          | dir == top || takeDirectory dir == dir -> pure Nothing
          | otherwise -> go (takeDirectory dir) False

-- | @source.path@, for messages.
sourceLabel :: Component -> Text
sourceLabel c = maybe (either (const "") (Text.pack . locValue) storedP) sourcePath (componentSource c)
  where
    storedP = case componentAvailability c of
      Stored {storedPath = p} -> Right p
      _ -> Left ()

qualified :: Entry -> Text
qualified (Entry ref c) = refName ref <> "/" <> locValue (componentName c)

-- | Differences between an installed folder and its record. For a Codex
-- hook, also each event with a recorded group that isn't in Codex's
-- @hooks.json@ as Pantry wrote it, after the folder's differences.
folderChanges :: Installed -> IO [FileChange]
folderChanges i = do
  actual <- hashTree (installedFolder i)
  let recorded = installedFiles i
      changed = [FileChanged p | (p, h) <- Map.toList recorded, Just h' <- [Map.lookup p actual], h /= h']
      added = [FileAdded p | p <- Map.keys actual, Map.notMember p recorded]
      deleted = [FileDeleted p | p <- Map.keys recorded, Map.notMember p actual]
  hooks <- case installedHooks i of
    Just groups -> do
      let f = codexHooksFile (installedFolder i)
      missing <- either (const (map fst groups)) (missingGroups groups) <$> readCodexHooks f
      pure [HooksChanged f e | e <- missing]
    Nothing -> pure []
  -- A CLI's program must still be one you can run.
  notRunnable <-
    if installedType i == Cli
      then do
        let program = cliProgram (installedEntry i)
            file = installedFolder i </> program
        exists <- doesFileExist file
        runnable <- if exists then isExecutable file else pure True
        pure [FileChanged program | not runnable, FileChanged program `notElem` changed]
      else pure []
  command <- commandChanges i
  pure (sortOn changePath (changed <> notRunnable <> added <> deleted) <> hooks <> command)
  where
    changePath = \case
      FileChanged p -> p
      FileAdded p -> p
      FileDeleted p -> p
      HooksChanged p _ -> p
      CommandChanged p -> p
      CommandDeleted p -> p

-- | For a CLI, whether its command is as Pantry wrote it. Empty for other
-- types.
commandChanges :: Installed -> IO [FileChange]
commandChanges i = case installedCommand i of
  Nothing -> pure []
  Just (cmd, recorded) -> do
    exists <- doesFileExist cmd
    if not exists
      then pure [CommandDeleted cmd]
      else do
        actual <- hexHash <$> BS.readFile cmd
        pure [CommandChanged cmd | actual /= recorded]

-- | Each file under a folder, relative to it, with its SHA-256 hash. A
-- symlink counts as a file, hashed from where it points, and is never
-- followed.
hashTree :: FilePath -> IO (Map FilePath Text)
hashTree top = do
  entries <- listTree False top
  Map.fromList <$> mapM (hashEntry top) entries

-- | Hashes one file and returns its path with the hash. A symlink is
-- hashed from where it points.
hashEntry :: FilePath -> (FilePath, Bool) -> IO (FilePath, Text)
hashEntry top (rel, isLink)
  | isLink = (rel,) . hexHash . Text.encodeUtf8 . ("symlink " <>) . Text.pack <$> getSymbolicLinkTarget (top </> rel)
  | otherwise = (rel,) . hexHash <$> BS.readFile (top </> rel)

-- | Every file and symlink under a folder, relative to it, sorted, with
-- 'True' for a symlink. Doesn't follow symlinks. With the flag set, skips
-- a @.git@ folder at the top.
listTree :: Bool -> FilePath -> IO [(FilePath, Bool)]
listTree skipGit top = sortOn fst <$> go ""
  where
    go rel = do
      names <- listDirectory (top </> rel)
      concat <$> forM [n | n <- names, not (skipGit && null rel && n == ".git")] (\n -> do
        let r = if null rel then n else rel <> "/" <> n
        isLink <- pathIsSymbolicLink (top </> r)
        isDir <- if isLink then pure False else doesDirectoryExist (top </> r)
        if isDir then go r else pure [(r, isLink)])

-- | Every symlink under a folder, relative to it, sorted. Skips a @.git@
-- folder at the top.
symlinksIn :: FilePath -> IO [FilePath]
symlinksIn top = map fst . filter snd <$> listTree True top

-- | True when the path, with symlinks resolved, is the top folder or
-- under it.
isUnder :: FilePath -> FilePath -> IO Bool
isUnder top path = do
  top' <- canonicalizePath top
  path' <- canonicalizePath path
  pure (splitDirectories top' `isPrefixOf` splitDirectories path')

-- | Copy a folder's files, without a @.git@ folder at the top. Fails on
-- a symlink instead of copying what it points to.
copyTree :: FilePath -> FilePath -> IO ()
copyTree from to = do
  entries <- listTree True from
  createDirectoryIfMissing True to
  forM_ entries $ \(rel, isLink) -> do
    if isLink
      then ioError (userError (rel <> " is a symlink"))
      else do
        createDirectoryIfMissing True (takeDirectory (to </> rel))
        copyFile (from </> rel) (to </> rel)

-- | A hook's @hooks/hooks.json@ in a folder.
hooksFileIn :: FilePath -> FilePath
hooksFileIn folder = folder </> "hooks" </> "hooks.json"

-- | Where Pantry writes a Claude Code hook's plugin manifest.
pluginJson :: FilePath
pluginJson = ".claude-plugin/plugin.json"

-- | True for a path, inside a hook's folder, that 'leftOutParts' names:
-- a file at the top, or anything under a folder at the top.
leftOut :: FilePath -> Bool
leftOut rel = any covers leftOutParts
  where
    (top, rest) = break (== '/') rel
    covers part = case reverse part of
      '/' : folder -> reverse folder == top && not (null rest)
      _ -> part == rel

-- | Copies a hook's folder as 'copyTree' does, without 'leftOutParts'.
copyHookTree :: FilePath -> FilePath -> IO ()
copyHookTree from to = do
  entries <- filter (not . leftOut . fst) <$> listTree True from
  createDirectoryIfMissing True to
  forM_ entries $ \(rel, isLink) ->
    if isLink
      then ioError (userError (rel <> " is a symlink"))
      else do
        createDirectoryIfMissing True (takeDirectory (to </> rel))
        copyFile (from </> rel) (to </> rel)

-- | Replaces a Codex hook's groups in Codex's @hooks.json@: removes what
-- runs from the folder and adds the groups at the end. Returns the other
-- groups that moved, by event.
swapCodexGroups :: FilePath -> HookGroups -> IO [(Text, Int)]
swapCodexGroups folder groups = do
  let f = codexHooksFile folder
  readCodexHooks f >>= \case
    Right top -> do
      let (top', moved) = removePrefixed folder top
      writeCodexHooks f (addGroups groups top')
      pure moved
    -- planInstall refused an unreadable file, so this only happens when
    -- it changed since. Leave it as it is.
    Left _ -> pure []

-- | Adds up moved groups by event, sorted by event.
totalMoved :: [(Text, Int)] -> [HooksMoved]
totalMoved moved = [HooksMoved e n | (e, n) <- Map.toList (Map.fromListWith (+) moved)]

hexHash :: BS.ByteString -> Text
hexHash = Text.decodeUtf8 . BL.toStrict . Builder.toLazyByteString . Builder.byteStringHex . SHA256.hash

writeInstalls :: Dirs -> [Installed] -> IO ()
writeInstalls dirs installs = do
  let (clis, others) = partition ((== Cli) . installedType) installs
  write (installRecordFile dirs) (renderRecord others)
  -- No installed-cli.yaml until a CLI is installed.
  cliExists <- doesFileExist (cliRecordFile dirs)
  if null clis && not cliExists
    then pure ()
    else write (cliRecordFile dirs) (renderRecord clis)
  where
    write path contents = do
      let tmp = path <> ".tmp"
      createDirectoryIfMissing True (takeDirectory path)
      Text.writeFile tmp contents
      renameFile tmp path

renderRecord :: [Installed] -> Text
renderRecord [] = "format: 1\ninstalls: []\n"
renderRecord installs =
  Text.unlines ("format: 1" : "installs:" : concatMap one (sortOn key installs))
  where
    key i = (installedCatalog i, installedEntry i, maybe (-1) fromEnum (installedTool i))
    -- A CLI, in installed-cli.yaml, has no type or tool, and has its
    -- command.
    cli i = installedType i == Cli
    one i =
      ["  - entry: " <> str (installedEntry i)]
        <> ["    type: " <> typeText (installedType i) | not (cli i)]
        -- Only when set: Pantry 0.7.0 and earlier reject the field.
        <> ["    version: " <> str v | Just v <- [installedVersion i]]
        <> ["    catalog: " <> str (installedCatalog i)]
        <> ["    catalog_commit: " <> c | Just c <- [installedCatalogCommit i]]
        <> ["    source_commit: " <> c | Just c <- [installedSourceCommit i]]
        <> ["    tool: " <> toolText t | Just t <- [installedTool i]]
        <> ["    folder: " <> str (Text.pack (installedFolder i))]
        <> concat [["    command: " <> str (Text.pack cmd), "    command_sha256: " <> h] | Just (cmd, h) <- [installedCommand i]]
        <> ["    files:"]
        <> ["      " <> str (Text.pack p) <> ": " <> h | (p, h) <- Map.toList (installedFiles i)]
        <> ["    hooks: " <> str (encodeGroups g) | Just g <- [installedHooks i]]
    -- Always double-quoted, so any path reads back unchanged.
    str t = "\"" <> Text.concatMap esc t <> "\""
    esc = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      ch -> Text.singleton ch
