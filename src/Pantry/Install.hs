-- | Installing skills and agents into Claude Code and Codex, and removing
-- them. See docs/installs.md.
module Pantry.Install
  ( -- * Where tools read skills
    Env (..)
  , getEnv
  , ToolFolder (..)
  , Warning (..)
  , toolFolders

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
  , sourcesCache

    -- * For Pantry.Upgrade
  , planOne
  , planBlock
  , Origin
  , cachedSource
  , expectedFiles
  , folderChanges
  , qualified

    -- * Uninstalling
  , UninstallRequest (..)
  , FileChange (..)
  , UninstallProblem (..)
  , Uninstalled (..)
  , uninstall
  ) where

import Control.Exception (IOException, finally, try)
import Control.Monad (filterM, forM, forM_)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.ByteString.Builder qualified as Builder
import Data.ByteString.Lazy qualified as BL
import Data.Either (lefts, rights)
import Data.List (find, inits, isPrefixOf, nub, sort, sortOn)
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
  }
  deriving stock (Eq, Show)

-- | Read 'Env' from the process: @HOME@, @CLAUDE_CONFIG_DIR@,
-- @CODEX_HOME@, and @XDG_CONFIG_HOME@. An empty variable counts as unset.
getEnv :: IO Env
getEnv =
  Env
    <$> getHomeDirectory
    <*> var "CLAUDE_CONFIG_DIR"
    <*> var "CODEX_HOME"
    <*> var "XDG_CONFIG_HOME"
  where
    var name = (\v -> if v == Just "" then Nothing else v) <$> lookupEnv name

-- | A tool Pantry found, and the folders to install into.
data ToolFolder = ToolFolder
  { folderTool :: Tool
  , folderSkills :: FilePath
  -- ^ Such as @~/.claude/skills@. May not exist yet.
  , folderAgents :: FilePath
  -- ^ Such as @~/.claude/agents@. May not exist yet.
  }
  deriving stock (Eq, Show)

data Warning
  = -- | @CLAUDE_CONFIG_DIR@ isn't set, @~/.claude@ doesn't exist, and
    -- @$XDG_CONFIG_HOME/claude@ does. Pantry skips Claude Code.
    ClaudeXdgOnly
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
    ( [ToolFolder ClaudeCode (dir </> "skills") (dir </> "agents") | Right (Just dir) <- [claude]]
        <> [ToolFolder Codex (home </> ".agents" </> "skills") (codexHome </> "agents") | codex]
    , [w | Left w <- [claude]]
    )
  where
    home = envHome env
    codexHome = fromMaybe (home </> ".codex") (envCodexHome env)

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
  }
  deriving stock (Eq, Show)

-- | Why Pantry installs nothing. Names are @CATALOG/ENTRY@, except in
-- 'LookupFailed', which holds the name as given.
data InstallProblem
  = -- | The subscriptions file or a catalog couldn't be read.
    LoadFailed CatalogError
  | LookupFailed Text Lookup
  | IsPlanned Text
  | -- | The entry's type is neither skill nor agent.
    NotInstallable Text ComponentType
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
  | -- | The entry's name, the tool, and the missing entries, bare.
    MissingRequires Text Tool [Text]
  | -- | The entry's name, and @source.path@.
    NoLicense Text Text
  | -- | The folder exists and isn't in the install record.
    FolderNotOurs FilePath
  | -- | The folder is in the install record, but its files changed.
    FolderChanged FilePath
  | -- | The folder holds the same entry name from another catalog: the
    -- folder, and the install as @CATALOG/ENTRY@.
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
    Right (entries, _) -> do
      names <- either (const []) (map subscriptionName) <$> readSubscriptions (dirsSubscriptions dirs)
      (folders, warnings) <- toolFolders env
      records <- readInstalls dirs
      let lookups = [(arg, findEntry names arg entries) | arg <- nub (installNames req)]
          -- The same entry named twice, such as restate and
          -- official/restate, installs once.
          found = nubOn entryKey [e | (_, Found e) <- lookups]
          lookupProblems = [LookupFailed arg l | (arg, l) <- lookups, not (isFound l)]
          -- Two entries with the same name would share a folder.
          clashes =
            [ LookupFailed n (Ambiguous es)
            | n <- nub (map entryName' found)
            , let es = [e | e <- found, entryName' e == n]
            , length es > 1
            ]
          toolProblems = [CantInstallInto Cursor | installTool req == Just Cursor]
          ready = if null toolProblems && null clashes then found else []
      results <- mapM (planOne dirs req folders records entries found) ready
      let problems = lookupProblems <> clashes <> toolProblems <> concat (lefts results)
      pure (if null problems then Right (warnings, rights results) else Left problems)
  where
    isFound = \case
      Found _ -> True
      _ -> False
    entryName' = locValue . componentName . entryComponent
    entryKey e = (refName (entryCatalog e), entryName' e)
    nubOn f = foldr (\x acc -> x : filter ((/= f x) . f) acc) []

-- | Check one entry. 'Left' holds every problem with it.
planOne :: Dirs -> InstallRequest -> [ToolFolder] -> [Installed] -> [Entry] -> [Entry] -> Entry -> IO (Either [InstallProblem] PlanItem)
planOne dirs req folders records everything requested entry@(Entry ref c)
  | Planned <- componentAvailability c = pure (Left [IsPlanned q])
  | componentType c `notElem` [Skill, Agent] = pure (Left [NotInstallable q (componentType c)])
  | Just t <- installTool req, t `notElem` componentWorksWith c = pure (Left [DoesntWorkWith q t])
  | null targets = pure (Left [NoTool q])
  | otherwise =
      locateSource dirs entry >>= \case
        Left problem' -> pure (Left [problem'])
        Right source -> do
          links <- symlinkProblems source
          fileProblems <-
            if null links
              then case componentType c of
                Agent -> concat <$> mapM (checkAgent source . folderTool) targets
                _ -> checkSkill source
              else pure []
          license <- findLicense source
          folderProblems <- concat <$> mapM checkFolder targets
          let licenseProblems = [NoLicense q (sourceLabel c) | isNothing license]
              problems = links <> fileProblems <> licenseProblems <> requireProblems <> folderProblems
          pure $
            if null problems
              then Right (PlanItem entry [folderFor t | t <- targets] (map folderTool targets))
              else Left problems
  where
    q = qualified entry
    name = locValue (componentName c)
    targets =
      [ t
      | t <- folders
      , folderTool t `elem` componentWorksWith c
      , maybe True (== folderTool t) (installTool req)
      ]
    folderFor t = (if componentType c == Agent then folderAgents t else folderSkills t) </> Text.unpack name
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
    checkSkill source = do
      let file = sourceFolder source </> "SKILL.md"
      exists <- doesFileExist file
      if not exists
        then pure [NoSkillMd q]
        else do
          set <- skillName . Text.decodeUtf8Lenient <$> BS.readFile file
          pure [NameMismatch q n | Just n <- [set], n /= name]
    requireProblems =
      [ MissingRequires q (folderTool t) missing
      | t <- targets
      , let missing = [locValue r | r <- componentRequires c, not (satisfied (folderTool t) (locValue r))]
      , not (null missing)
      ]
    satisfied tool r =
      not (installable r)
        || any (\i -> installedEntry i == r && installedCatalog i == refName ref && installedTool i == tool) records
        || any (\e -> refName (entryCatalog e) == refName ref && locValue (componentName (entryComponent e)) == r) requested
    -- A required entry that is planned, or is neither a skill nor an
    -- agent, can't be installed yet, so it doesn't block this one.
    installable r =
      any
        ( \e ->
            refName (entryCatalog e) == refName ref
              && locValue (componentName (entryComponent e)) == r
              && componentType (entryComponent e) `elem` [Skill, Agent]
              && not (isPlanned (entryComponent e))
        )
        everything
    isPlanned x = case componentAvailability x of
      Planned -> True
      _ -> False
    -- Never copy what a link points to. A link on the way to the folder
    -- is reported as source.path.
    symlinkProblems source = do
      inside <- isUnder (_sourceTop source) (fromMaybe (sourceFolder source) (sourceFile source))
      if not inside
        then pure [HasSymlink q (Text.unpack (sourceLabel c))]
        else do
          links <- symlinksIn (sourceFolder source)
          pure [HasSymlink q l | l <- links]
    checkFolder t = do
      let folder = folderFor t
      exists <- doesPathExist folder
      if not exists || installForce req
        then pure []
        else case find ((== folder) . installedFolder) records of
          Nothing -> pure [FolderNotOurs folder]
          Just i
            | installedCatalog i /= refName ref ->
                pure [OtherCatalogFolder folder (installedCatalog i <> "/" <> installedEntry i)]
          Just i -> do
            changes <- folderChanges i
            pure [FolderChanged folder | not (null changes)]

-- | Copy each planned entry into its folders and update the install
-- record. Returns what was installed.
runInstall :: Dirs -> [PlanItem] -> IO (Either [InstallProblem] [Installed])
runInstall dirs items = flip finally (mapM_ removePathForcibly allTmps) $ do
  -- First copy every entry beside its targets. Nothing is in place yet,
  -- so a failure here installs nothing.
  staged <- forM items $ \item@(PlanItem entry@(Entry ref c) _ _) ->
    locateSource dirs entry >>= \case
      Left problem' -> pure (Left problem')
      Right source -> do
        r <- try $ do
          license <- findLicense source
          forM (zip (planTools item) (planFolders item)) $ \(tool, folder) -> do
            let tmp = tmpFor folder
            createDirectoryIfMissing True (takeDirectory folder)
            removePathForcibly tmp
            case componentType c of
              Agent -> do
                createDirectory tmp
                forM_ ((,) <$> agentSource source tool <*> agentFile tool) $ \(from, to) ->
                  copyFile from (tmp </> to)
                forM_ license $ \(path, _) -> copyFile path (tmp </> "LICENSE")
              _ -> do
                copyTree (sourceFolder source) tmp
                case license of
                  Just (path, False) -> copyFile path (tmp </> "LICENSE")
                  _ -> pure ()
            files <- hashTree tmp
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
                  }
              )
        pure $ case r of
          Left (e :: IOException) -> Left (CopyFailed (qualified entry) (Text.pack (show e)))
          Right done -> Right done
  case [p | Left p <- staged] of
    problems@(_ : _) -> pure (Left problems)
    [] -> do
      -- Then move each folder into place, and record it right away.
      old <- readInstalls dirs
      let go record [] = pure record
          go record ((tmp, i) : rest) = do
            removePathForcibly (installedFolder i)
            renameDirectory tmp (installedFolder i)
            let record' = filter ((/= installedFolder i) . installedFolder) record <> [i]
            writeInstalls dirs record'
            go record' rest
          done = concat [d | Right d <- staged]
      _ <- go old done
      pure (Right (map snd done))
  where
    tmpFor folder = takeDirectory folder </> (".pantry-tmp-" <> takeFileName folder)
    allTmps = [tmpFor f | item <- items, f <- planFolders item]

-- | The plan as @pantry install@ prints it before asking.
renderPlan :: [PlanItem] -> Text
renderPlan = Text.concat . map (Text.unlines . planBlock "install" Nothing)

-- | One entry's lines in a plan: the verb and the entry, where it comes
-- from, followed by @, was OLD@ when an old commit is given, where it
-- goes, and the agent's name when a referenced agent's @source.name@
-- differs from the entry's.
planBlock :: Text -> Maybe Text -> PlanItem -> [Text]
planBlock verb was (PlanItem entry@(Entry ref c) folders tools) =
  (verb <> " " <> qualified entry)
    : ("  from: " <> from <> maybe "" ((", was " <>) . Text.take 7) was)
    : zipWith into [0 :: Int ..] (zip folders tools)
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
    into i (folder, tool) =
      (if i == 0 then "  into: " else "        ") <> Text.pack folder <> " (" <> toolText tool <> ")"
    caveats = case componentAvailability c of
      Stored {storedStatus = NeedsWork} -> caveatLine
      Referenced {referencedStatus = NeedsWork} -> caveatLine
      _ -> []
    caveatLine = ["  caveats: " <> fromMaybe "none listed" (componentCaveats c)]
    agentNameLine = case (componentType c, componentAvailability c, sourceName =<< componentSource c) of
      (Agent, Referenced {}, Just other) | other /= locValue (componentName c) -> ["  agent name: " <> other]
      _ -> []

-- | One entry installed in one tool's folder.
data Installed = Installed
  { installedEntry :: Text
  , installedCatalog :: Text
  , installedCatalogCommit :: Maybe Text
  , installedTool :: Tool
  , installedFolder :: FilePath
  , installedFiles :: Map FilePath Text
  -- ^ Each file's path inside the folder, and its SHA-256 hash in
  -- lowercase hex.
  , installedSourceCommit :: Maybe Text
  -- ^ The upstream commit fetched, for a referenced entry. 'Nothing' for
  -- a stored entry, and for installs recorded by Pantry 0.1.0.
  , installedType :: ComponentType
  -- ^ 'Skill' or 'Agent'. 'Skill' for installs recorded by Pantry 0.2.0
  -- and earlier.
  }
  deriving stock (Eq, Show)

-- | Everything in the install record. Empty when the file is missing.
readInstalls :: Dirs -> IO [Installed]
readInstalls dirs = do
  let path = installRecordFile dirs
  exists <- doesFileExist path
  if not exists
    then pure []
    else do
      bytes <- BL.fromStrict <$> BS.readFile path
      -- Pantry writes this file. When it can't be read, treat it as empty.
      pure . either (const []) id $
        either (Left . map snd) Right (decodeDocument "install record" bytes)
          >>= either (Left . map snd) Right . runDecode . recordDoc
  where
    recordDoc root =
      withFields "install record" ["format", "installs"] root $ \fs ->
        withFormat fs (fromMaybe [] <$> optional "installs" (list install) fs)
    install key node =
      withFields key ["entry", "type", "catalog", "catalog_commit", "source_commit", "tool", "folder", "files"] node $ \fs ->
        Installed
          <$> required "entry" text fs
          <*> required "catalog" text fs
          <*> optional "catalog_commit" text fs
          <*> required "tool" tool fs
          <*> required "folder" (\k n -> Text.unpack <$> text k n) fs
          <*> required "files" files fs
          <*> optional "source_commit" text fs
          <*> (fromMaybe Skill <$> optional "type" installType fs)
    installType key node = text key node `andThen` \t ->
      case [x | x <- [Skill, Agent], typeText x == t] of
        x : _ -> pure x
        [] -> problem (nodePos node) (quoted key <> " must be skill or agent")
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
  deriving stock (Eq, Show)

data UninstallProblem
  = -- | The name as given, and @--tool@.
    NotInstalled Text (Maybe Tool)
  | -- | The bare name, and each @CATALOG/ENTRY@ installed, sorted.
    AmbiguousInstall Text [Text]
  | -- | The folder, and its differences, sorted by path.
    FolderDiffers FilePath [FileChange]
  deriving stock (Eq, Show)

-- | One entry removed, as @CATALOG/ENTRY@, and the tools it was removed
-- from.
data Uninstalled = Uninstalled Text [Tool]
  deriving stock (Eq, Show)

-- | Remove the named entries. Removes nothing when any name has a
-- problem. 'Left' holds every problem found.
uninstall :: Dirs -> UninstallRequest -> IO (Either [UninstallProblem] [Uninstalled])
uninstall dirs req = do
  records <- readInstalls dirs
  checked <- forM (nub (uninstallNames req)) $ \arg -> do
    let matching = case Text.breakOn "/" arg of
          (cat, rest)
            | Just e <- Text.stripPrefix "/" rest -> [i | i <- records, installedCatalog i == cat, installedEntry i == e]
            | otherwise -> [i | i <- records, installedEntry i == arg]
        catalogs = sort (nub (map installedCatalog matching))
        selected = [i | i <- matching, maybe True (== installedTool i) (uninstallTool req)]
    if length catalogs > 1 && not ("/" `Text.isInfixOf` arg)
      then pure (Left [AmbiguousInstall arg [c <> "/" <> arg | c <- catalogs]])
      else
        if null selected
          then pure (Left [NotInstalled arg (uninstallTool req)])
          else do
            diffs <- forM selected $ \i -> do
              exists <- doesDirectoryExist (installedFolder i)
              changes <- if exists then folderChanges i else pure []
              pure [FolderDiffers (installedFolder i) changes | not (null changes), not (uninstallForce req)]
            let problems = concat diffs
            pure (if null problems then Right selected else Left problems)
  let problems = concat (lefts checked)
  if not (null problems)
    then pure (Left problems)
    else do
      let removed = concat (rights checked)
      forM_ removed (removePathForcibly . installedFolder)
      let gone = map installedFolder removed
      writeInstalls dirs (filter ((`notElem` gone) . installedFolder) records)
      pure . Right $
        [ Uninstalled (installedCatalog i <> "/" <> installedEntry i) (sort' [installedTool x | x <- is])
        | is@(i : _) <- rights checked
        ]
  where
    sort' = sortOn fromEnum . nub

-- Helpers -------------------------------------------------------------------

-- | Where an entry's files come from.
data Origin = Origin
  { sourceFolder :: FilePath
  -- ^ The folder to copy, or the folder holding 'sourceFile'.
  , _sourceTop :: FilePath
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

-- | Lists the files @pantry install@ would copy into a tool's folder,
-- with their SHA-256 hashes. For a skill: the folder's files without a
-- top @.git@, and the nearest license file above it as @LICENSE@ when
-- the folder has none. For an agent: the tool's 'agentFile' and
-- @LICENSE@, each when there is one.
expectedFiles :: Origin -> ComponentType -> Tool -> IO (Map FilePath Text)
expectedFiles origin ty tool = do
  license <- findLicense origin
  case ty of
    Agent -> do
      agent <- case (,) <$> agentFile tool <*> agentSource origin tool of
        Just (name, path) -> do
          exists <- doesFileExist path
          if exists then (\h -> [(name, h)]) . hexHash <$> BS.readFile path else pure []
        Nothing -> pure []
      licensed <- case license of
        Just (path, _) -> (\h -> [("LICENSE", h)]) . hexHash <$> BS.readFile path
        Nothing -> pure []
      pure (Map.fromList (agent <> licensed))
    _ -> do
      let folder = sourceFolder origin
      entries <- listTree True folder
      files <- Map.fromList <$> mapM (hashEntry folder) entries
      case license of
        Just (path, False) -> (\h -> Map.insert "LICENSE" h files) . hexHash <$> BS.readFile path
        _ -> pure files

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

-- | Differences between an installed folder and its record.
folderChanges :: Installed -> IO [FileChange]
folderChanges i = do
  actual <- hashTree (installedFolder i)
  let recorded = installedFiles i
      changed = [FileChanged p | (p, h) <- Map.toList recorded, Just h' <- [Map.lookup p actual], h /= h']
      added = [FileAdded p | p <- Map.keys actual, Map.notMember p recorded]
      deleted = [FileDeleted p | p <- Map.keys recorded, Map.notMember p actual]
  pure (sortOn changePath (changed <> added <> deleted))
  where
    changePath = \case
      FileChanged p -> p
      FileAdded p -> p
      FileDeleted p -> p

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

hexHash :: BS.ByteString -> Text
hexHash = Text.decodeUtf8 . BL.toStrict . Builder.toLazyByteString . Builder.byteStringHex . SHA256.hash

writeInstalls :: Dirs -> [Installed] -> IO ()
writeInstalls dirs installs = do
  let path = installRecordFile dirs
      tmp = path <> ".tmp"
  createDirectoryIfMissing True (takeDirectory path)
  Text.writeFile tmp (renderRecord installs)
  renameFile tmp path

renderRecord :: [Installed] -> Text
renderRecord [] = "format: 1\ninstalls: []\n"
renderRecord installs =
  Text.unlines ("format: 1" : "installs:" : concatMap one (sortOn key installs))
  where
    key i = (installedCatalog i, installedEntry i, fromEnum (installedTool i))
    one i =
      [ "  - entry: " <> str (installedEntry i)
      , "    type: " <> typeText (installedType i)
      , "    catalog: " <> str (installedCatalog i)
      ]
        <> ["    catalog_commit: " <> c | Just c <- [installedCatalogCommit i]]
        <> ["    source_commit: " <> c | Just c <- [installedSourceCommit i]]
        <> [ "    tool: " <> toolText (installedTool i)
           , "    folder: " <> str (Text.pack (installedFolder i))
           , "    files:"
           ]
        <> ["      " <> str (Text.pack p) <> ": " <> h | (p, h) <- Map.toList (installedFiles i)]
    -- Always double-quoted, so any path reads back unchanged.
    str t = "\"" <> Text.concatMap esc t <> "\""
    esc = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      ch -> Text.singleton ch
