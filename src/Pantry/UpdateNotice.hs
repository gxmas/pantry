-- | The update notice: one line on standard error, after a command, when
-- a newer Pantry exists.
--
-- Pantry checks for the latest complete release at most once a day and
-- keeps what it found in @$XDG_CACHE_HOME\/pantry\/update-check.json@.
-- When the cache is older than 24 hours or missing, the check runs
-- alongside the command. After the command, Pantry waits at most one
-- second more for it; a check that hasn't finished is dropped. A failed
-- check prints nothing, and the command's own output and exit code never
-- change.
--
-- Whether to show the notice, use the cache, or start a check is decided
-- by 'decide', a pure function, so it is tested without a network or a
-- terminal.
module Pantry.UpdateNotice
  ( -- * Deciding
    Facts (..)
  , Decision (..)
  , decide
  , cacheMaxAge

    -- * The notice
  , noticeText

    -- * The cache
  , Cache (..)
  , defaultCachePath
  , readCache
  , writeCache

    -- * Running a command with the notice
  , Inputs (..)
  , gatherInputs
  , runWithNotice
  , withUpdateNotice
  ) where

import Control.Concurrent (forkIO, killThread, newEmptyMVar, putMVar, takeMVar)
import Control.Exception (Exception (..), SomeAsyncException, SomeException, catch, throwIO, try)
import Control.Monad (void)
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as LazyByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime, nominalDay)
import Pantry.SelfUpdate
  ( InstallMethod (..)
  , Settings (..)
  , Version
  , currentVersion
  , detectInstallMethod
  , latestVersion
  , parseVersion
  , renderVersion
  , settingsFromEnvironment
  )
import System.Directory (XdgDirectory (..), createDirectoryIfMissing, getXdgDirectory, removeFile, renameFile)
import System.Environment (getExecutablePath, lookupEnv)
import System.Exit (ExitCode)
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, hIsTerminalDevice, openBinaryTempFile, stderr)
import System.Timeout (timeout)

-- ---------------------------------------------------------------------
-- Deciding

-- | Everything the decision depends on.
data Facts = Facts
  { factsCommandAllowed :: Bool
  -- ^ False for commands that never show the notice, such as
  -- @pantry self update@.
  , factsInstallMethod :: InstallMethod
  -- ^ How this copy was installed.
  , factsCi :: Maybe String
  -- ^ The value of @CI@.
  , factsNoNotifier :: Maybe String
  -- ^ The value of @PANTRY_NO_UPDATE_NOTIFIER@.
  , factsStderrTerminal :: Bool
  -- ^ Whether standard error goes to a terminal.
  , factsNow :: UTCTime
  -- ^ The current time.
  , factsCache :: Maybe Cache
  -- ^ The cache, when it exists and can be read.
  }
  deriving stock (Eq, Show)

-- | What to do around the command.
data Decision
  = -- | No notice and no check.
    Skip
  | -- | The cache is fresh: use the version it holds, and contact nothing.
    -- 'Nothing' when the last check found no complete release.
    UseCached (Maybe Version)
  | -- | Start a check alongside the command.
    Check
  deriving stock (Eq, Show)

-- | How long a check stays fresh: 24 hours.
cacheMaxAge :: NominalDiffTime
cacheMaxAge = nominalDay

-- | Skips when the command doesn't allow the notice, the copy was built
-- from source, @CI@ is set (to anything, even empty),
-- @PANTRY_NO_UPDATE_NOTIFIER@ is set and not empty, or standard error
-- isn't a terminal. Otherwise uses the cache when it is under 24 hours
-- old, and starts a check when it is older, missing, or dated in the
-- future (the clock went back).
decide :: Facts -> Decision
decide facts
  | not (factsCommandAllowed facts) = Skip
  | factsInstallMethod facts == FromSource = Skip
  | Just _ <- factsCi facts = Skip
  | Just value <- factsNoNotifier facts, not (null value) = Skip
  | not (factsStderrTerminal facts) = Skip
  | Just cache <- factsCache facts
  , age <- diffUTCTime (factsNow facts) (cacheCheckedAt cache)
  , age >= 0 && age < cacheMaxAge =
      UseCached (cacheVersion cache)
  | otherwise = Check

-- ---------------------------------------------------------------------
-- The notice

-- | Returns the notice for a copy of this version, installed this way, when the
-- latest complete release is the other version. 'Nothing' when that
-- release isn't newer, or the copy was built from source.
noticeText :: InstallMethod -> Version -> Version -> Maybe Text
noticeText method current latest
  | latest <= current = Nothing
  | otherwise = case method of
      FromSource -> Nothing
      Homebrew -> Just (line "brew upgrade gxmas/pantry/pantry")
      Standalone _ -> Just (line "pantry self update")
  where
    line how =
      "notice: pantry " <> renderVersion latest <> " is available (you have "
        <> renderVersion current <> "). Update with: " <> how

-- ---------------------------------------------------------------------
-- The cache

-- | The time of the last successful check and the version it found.
data Cache = Cache
  { cacheCheckedAt :: UTCTime
  , cacheVersion :: Maybe Version
  -- ^ 'Nothing' when no release was complete.
  }
  deriving stock (Eq, Show)

instance Aeson.ToJSON Cache where
  toJSON cache =
    Aeson.object
      [ "checked_at" .= cacheCheckedAt cache
      , "version" .= fmap renderVersion (cacheVersion cache)
      ]

instance Aeson.FromJSON Cache where
  parseJSON = Aeson.withObject "update-check.json" $ \o -> do
    at <- o .: "checked_at"
    raw <- o .: "version"
    version <- case raw of
      Nothing -> pure Nothing
      Just t -> maybe (fail ("not a version: " <> Text.unpack t)) (pure . Just) (parseVersion t)
    pure Cache {cacheCheckedAt = at, cacheVersion = version}

-- | Returns the cache path, @$XDG_CACHE_HOME\/pantry\/update-check.json@.
defaultCachePath :: IO FilePath
defaultCachePath = (</> "update-check.json") <$> getXdgDirectory XdgCache "pantry"

-- | Returns the cache at this path, or 'Nothing' when it is missing or can't be
-- read, which makes Pantry check again.
readCache :: FilePath -> IO (Maybe Cache)
readCache path = do
  contents <- try (ByteString.readFile path)
  pure $ case contents of
    Left (_ :: SomeException) -> Nothing
    Right bytes -> Aeson.decodeStrict bytes

-- | Writes the cache to this path, creating its folder. It writes a file
-- beside it and renames it over the old one, so a reader never sees half
-- a file. Failures are ignored: the next run checks again.
writeCache :: FilePath -> Cache -> IO ()
writeCache path cache = ignoring $ do
  let dir = takeDirectory path
  createDirectoryIfMissing True dir
  (tempPath, h) <- openBinaryTempFile dir "update-check.json"
  (LazyByteString.hPut h (Aeson.encode cache) >> hClose h >> renameFile tempPath path)
    `catch` \(e :: SomeException) -> hClose h >> ignoring (removeFile tempPath) >> throwIO e

-- ---------------------------------------------------------------------
-- Running a command with the notice

-- | What 'runWithNotice' needs from the outside world, apart from the
-- time.
data Inputs = Inputs
  { inputsCommandAllowed :: Bool
  , inputsInstallMethod :: InstallMethod
  , inputsCi :: Maybe String
  , inputsNoNotifier :: Maybe String
  , inputsStderrTerminal :: Bool
  , inputsCachePath :: FilePath
  , inputsSettings :: Settings
  -- ^ Where the check looks for the latest release.
  , inputsCurrentVersion :: Version
  , inputsWait :: Int
  -- ^ How many microseconds to wait for the check after the command.
  }

-- | Returns the inputs for this copy of Pantry: its install method from the path
-- of the running binary, the environment, whether standard error is a
-- terminal, the default cache path, and the settings from the
-- environment with a 'checkTimeLimit' time limit. Waits
-- 'noticeWait' after the command.
gatherInputs :: Bool -> IO Inputs
gatherInputs allowed = do
  method <- detectInstallMethod =<< getExecutablePath
  ci <- lookupEnv "CI"
  noNotifier <- lookupEnv "PANTRY_NO_UPDATE_NOTIFIER"
  terminal <- hIsTerminalDevice stderr
  cachePath <- defaultCachePath
  settings <- settingsFromEnvironment
  pure
    Inputs
      { inputsCommandAllowed = allowed
      , inputsInstallMethod = method
      , inputsCi = ci
      , inputsNoNotifier = noNotifier
      , inputsStderrTerminal = terminal
      , inputsCachePath = cachePath
      , inputsSettings = settings {settingsTimeLimit = Just checkTimeLimit}
      , inputsCurrentVersion = currentVersion
      , inputsWait = noticeWait
      }

-- | How many seconds the check may take: 5.
checkTimeLimit :: Int
checkTimeLimit = 5

-- | How many microseconds Pantry waits for the check after the command:
-- one second.
noticeWait :: Int
noticeWait = 1000000

-- | Runs the command, and around it what 'decide' says, printing any
-- notice with the given function after the command. The command's result
-- is returned unchanged. When it exits with 'ExitCode', the notice is
-- still printed and the same 'ExitCode' is thrown again. Any other
-- exception, such as Ctrl-C, drops the check and goes through untouched.
runWithNotice :: Inputs -> (Text -> IO ()) -> IO a -> IO a
runWithNotice inputs printNotice command = do
  prepared <- try $ do
    now <- getCurrentTime
    cache <- readCache (inputsCachePath inputs)
    pure (decide (factsFor now cache))
  case prepared of
    Left (_ :: SomeException) -> command
    Right Skip -> command
    Right (UseCached latest) -> afterCommand command (const (notify latest))
    Right Check -> do
      result <- newEmptyMVar
      checker <- forkIO $ do
        outcome <- try (latestVersion (inputsSettings inputs))
        now <- getCurrentTime
        putMVar result (either (\(_ :: SomeException) -> Nothing) (either (const Nothing) (Just . (,) now)) outcome)
      afterCommand command $ \finished -> do
        found <- if finished then timeout (inputsWait inputs) (takeMVar result) else pure Nothing
        void (forkIO (killThread checker))
        case found of
          Just (Just (at, latest)) -> do
            writeCache (inputsCachePath inputs) Cache {cacheCheckedAt = at, cacheVersion = latest}
            notify latest
          _ -> pure ()
  where
    factsFor now cache =
      Facts
        { factsCommandAllowed = inputsCommandAllowed inputs
        , factsInstallMethod = inputsInstallMethod inputs
        , factsCi = inputsCi inputs
        , factsNoNotifier = inputsNoNotifier inputs
        , factsStderrTerminal = inputsStderrTerminal inputs
        , factsNow = now
        , factsCache = cache
        }
    notify latest = ignoring $
      mapM_ printNotice (latest >>= noticeText (inputsInstallMethod inputs) (inputsCurrentVersion inputs))

-- Runs the command, then the action, given True when the command finished
-- by returning or by throwing an 'ExitCode', and False for any other
-- exception. Returns the command's result or rethrows its exception; the
-- action's own failures are ignored.
afterCommand :: IO a -> (Bool -> IO ()) -> IO a
afterCommand command action = do
  outcome <- try command
  case outcome of
    Right a -> ignoring (action True) >> pure a
    Left (e :: SomeException)
      | Just (_ :: ExitCode) <- fromException e -> ignoring (action True) >> throwIO e
      | otherwise -> ignoring (action False) >> throwIO e

-- | Runs the command with the update notice for this copy of Pantry,
-- printed on standard error. Pass False for commands that never show it.
withUpdateNotice :: Bool -> IO a -> IO a
withUpdateNotice allowed command = do
  inputs <- try (gatherInputs allowed)
  case inputs of
    Left (_ :: SomeException) -> command
    Right ready -> runWithNotice ready (Text.hPutStrLn stderr) command

-- Runs the action and ignores its synchronous exceptions.
ignoring :: IO () -> IO ()
ignoring action =
  action `catch` \(e :: SomeException) -> case fromException e of
    Just (a :: SomeAsyncException) -> throwIO a
    Nothing -> pure ()
