-- | Installing skills into Claude Code and Codex, and removing them. See
-- docs/installs.md.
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

    -- * Uninstalling
  , UninstallRequest (..)
  , FileChange (..)
  , UninstallProblem (..)
  , Uninstalled (..)
  , uninstall
  ) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Pantry.Catalog (ComponentType, Tool)
import Pantry.Catalogs (CatalogError, Dirs (..))
import Pantry.Entries (Entry, Lookup)
import System.FilePath (takeDirectory, (</>))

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
getEnv = error "Pantry.Install.getEnv: not implemented yet"

-- | A tool Pantry found, and the skills folder to install into.
data ToolFolder = ToolFolder
  { folderTool :: Tool
  , folderSkills :: FilePath
  -- ^ Such as @~/.claude/skills@. May not exist yet.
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
toolFolders = error "Pantry.Install.toolFolders: not implemented yet"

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
  | NotASkill Text ComponentType
  | -- | @--tool@ names a tool the entry doesn't list in @works_with@.
    DoesntWorkWith Text Tool
  | -- | @--tool cursor@.
    CantInstallInto Tool
  | -- | No tool left to install into.
    NoTool Text
  | NoSkillMd Text
  | -- | The entry's name, the @name@ in @SKILL.md@.
    NameMismatch Text Text
  | -- | The entry's name, the tool, and the missing entries, bare.
    MissingRequires Text Tool [Text]
  | -- | The entry's name, and @source.path@.
    NoLicense Text Text
  | -- | The folder exists and isn't in the install record.
    FolderNotOurs FilePath
  | -- | The folder is in the install record, but its files changed.
    FolderChanged FilePath
  | -- | Fetching upstream failed: 'Pantry.Catalogs.GitFailed' or
    -- 'Pantry.Catalogs.GitMissing'.
    FetchFailed Text CatalogError
  deriving stock (Eq, Show)

-- | Run every check of docs/installs.md for every name, fetching upstream
-- folders into 'sourcesCache' as needed, and return the plan. Copies
-- nothing into a skills folder. 'Left' holds every problem found.
planInstall :: Dirs -> Env -> InstallRequest -> IO (Either [InstallProblem] ([Warning], [PlanItem]))
planInstall = error "Pantry.Install.planInstall: not implemented yet"

-- | Copy each planned entry into its folders and update the install
-- record. Returns what was installed.
runInstall :: Dirs -> [PlanItem] -> IO (Either [InstallProblem] [Installed])
runInstall = error "Pantry.Install.runInstall: not implemented yet"

-- | The plan as @pantry install@ prints it before asking.
renderPlan :: [PlanItem] -> Text
renderPlan = error "Pantry.Install.renderPlan: not implemented yet"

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
  }
  deriving stock (Eq, Show)

-- | Everything in the install record. Empty when the file is missing.
readInstalls :: Dirs -> IO [Installed]
readInstalls = error "Pantry.Install.readInstalls: not implemented yet"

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
uninstall = error "Pantry.Install.uninstall: not implemented yet"
