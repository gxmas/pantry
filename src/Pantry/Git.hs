-- | The few git commands Pantry runs, through the @git@ program.
module Pantry.Git
  ( GitError (..)
  , clone
  , fetch
  , checkout
  , revParse
  , fetchFolder
  , symlinksAt
  , fetchHistory
  , isAncestor
  , commitsChanging
  , diffFiles
  ) where

import Control.Exception (IOException, try)
import Data.Text (Text)
import Data.Text qualified as Text
import System.Environment (getEnvironment)
import System.Exit (ExitCode (..))
import System.Process (CreateProcess (..), proc, readCreateProcessWithExitCode)

data GitError
  = -- | @git@ couldn't be started.
    GitNotFound
  | -- | git exited with an error. Holds what it printed.
    GitError Text
  deriving stock (Eq, Show)

-- | Clone the latest commit of a branch or tag, or of the default branch,
-- into a new directory.
clone :: Text -> Maybe Text -> FilePath -> IO (Either GitError ())
clone url ref dest =
  const () <$$> git (["clone", "--quiet", "--depth", "1"] <> maybe [] (\r -> ["--branch", Text.unpack r]) ref <> ["--", Text.unpack url, dest])

-- | Fetch the latest commit of a branch or tag, or of the remote's default
-- branch, from this URL. Returns the fetched commit.
fetch :: FilePath -> Text -> Maybe Text -> IO (Either GitError Text)
fetch dir url ref = do
  r <- git ["-C", dir, "fetch", "--quiet", "--depth", "1", "--", Text.unpack url, maybe "HEAD" Text.unpack ref]
  either (pure . Left) (const (revParse dir "FETCH_HEAD")) r

-- | Check out a commit, detached.
checkout :: FilePath -> Text -> IO (Either GitError ())
checkout dir commit = const () <$$> git ["-C", dir, "checkout", "--quiet", "--detach", Text.unpack commit]

-- | The full commit hash a name points at.
revParse :: FilePath -> Text -> IO (Either GitError Text)
revParse dir name = Text.strip <$$> git ["-C", dir, "rev-parse", "--verify", "--quiet", Text.unpack name <> "^{commit}"]

-- | Fetch one commit into a new directory, checking out only the paths
-- the sparse patterns name, such as @/skills/x/@ and @/LICENSE*@. Downloads
-- file contents only for those paths when the server allows it.
fetchFolder :: Text -> Text -> [String] -> FilePath -> IO (Either GitError ())
fetchFolder url commit patterns dest = runAll
  [ ["init", "--quiet", dest]
  , ["-C", dest, "fetch", "--quiet", "--depth", "1", "--filter=blob:none", "--", Text.unpack url, Text.unpack commit]
  , ["-C", dest, "sparse-checkout", "set", "--no-cone"] <> patterns
  , ["-C", dest, "checkout", "--quiet", "--detach", "FETCH_HEAD"]
  ]
  where
    runAll [] = pure (Right ())
    runAll (args : rest) = git args >>= either (pure . Left) (const (runAll rest))

-- | Which of these paths are symlinks in the checked-out commit. Reads
-- the commit's trees, so it works for paths sparse checkout left out.
symlinksAt :: FilePath -> [FilePath] -> IO (Either GitError [FilePath])
symlinksAt _ [] = pure (Right [])
symlinksAt dir paths = do
  r <- git (["-C", dir, "ls-tree", "-z", "HEAD", "--"] <> paths)
  pure (map snd . filter ((== "120000") . fst) . map entry . filter (not . Text.null) . Text.splitOn "\0" <$> r)
  where
    -- MODE TYPE HASH<tab>PATH
    entry line =
      let (meta, rest) = Text.breakOn "\t" line
       in (Text.takeWhile (/= ' ') meta, Text.unpack (Text.drop 1 rest))

-- | Fetches the history of the remote's default branch, without file
-- contents, into a bare repository, creating it when missing. Returns
-- the branch's latest commit.
fetchHistory :: FilePath -> Text -> IO (Either GitError Text)
fetchHistory dir url = do
  made <- git ["init", "--quiet", "--bare", dir]
  case made of
    Left e -> pure (Left e)
    Right _ -> do
      fetched <- git ["-C", dir, "fetch", "--quiet", "--filter=blob:none", "--", Text.unpack url, "HEAD"]
      either (pure . Left) (const (revParse dir "FETCH_HEAD")) fetched

-- | True when the first commit is the second or one of its ancestors.
-- 'False' also when the first commit isn't in the repository.
isAncestor :: FilePath -> Text -> Text -> IO (Either GitError Bool)
isAncestor dir old new = do
  outcome <- gitCode ["-C", dir, "merge-base", "--is-ancestor", Text.unpack old, Text.unpack new]
  pure $ case outcome of
    Left e -> Left e
    Right (ExitSuccess, _, _) -> Right True
    Right (ExitFailure 1, _, _) -> Right False
    Right (ExitFailure _, out, err) -> Left (GitError (Text.strip (Text.pack (if null err then out else err))))

-- | The commits after the first one, up to and including the second,
-- that change the path, newest first. An empty path means every commit.
commitsChanging :: FilePath -> Text -> Text -> FilePath -> IO (Either GitError [Text])
commitsChanging dir old new path =
  Text.lines <$$> git (["-C", dir, "rev-list", Text.unpack old <> ".." <> Text.unpack new] <> if null path then [] else ["--", path])

-- | The differences between two files as @git diff --no-index@ prints
-- them. Either path may be @/dev/null@. Empty when the files match.
diffFiles :: FilePath -> FilePath -> IO (Either GitError Text)
diffFiles old new = do
  outcome <- gitCode ["diff", "--no-index", "--no-color", "--no-ext-diff", "--", old, new]
  pure $ case outcome of
    Left e -> Left e
    Right (ExitSuccess, _, _) -> Right ""
    Right (ExitFailure 1, out, _) -> Right (Text.pack out)
    Right (ExitFailure _, out, err) -> Left (GitError (Text.strip (Text.pack (if null err then out else err))))

git :: [String] -> IO (Either GitError Text)
git args = do
  result <- gitCode args
  pure $ case result of
    Left e -> Left e
    Right (ExitSuccess, out, _) -> Right (Text.pack out)
    Right (ExitFailure _, out, err) ->
      Left (GitError (Text.strip (Text.pack (if null err then out else err))))

-- | Runs git, and returns how it exited and what it printed.
gitCode :: [String] -> IO (Either GitError (ExitCode, String, String))
gitCode args = do
  env <- getEnvironment
  -- Never stop to ask for a password, and ignore the user's settings that
  -- could change the output.
  let env' = ("GIT_TERMINAL_PROMPT", "0") : ("LC_ALL", "C") : filter ((`notElem` ["GIT_TERMINAL_PROMPT", "LC_ALL", "GIT_DIR", "GIT_WORK_TREE"]) . fst) env
  result <- try (readCreateProcessWithExitCode (proc "git" args) {env = Just env'} "")
  pure $ case result of
    Left (_ :: IOException) -> Left GitNotFound
    Right outcome -> Right outcome

(<$$>) :: (Functor f, Functor g) => (a -> b) -> f (g a) -> f (g b)
(<$$>) = fmap . fmap
infixl 4 <$$>
