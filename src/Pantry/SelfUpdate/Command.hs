-- | The @pantry self update@ command: replaces the running binary with the
-- latest complete release, or a given one.
--
-- The command takes everything it depends on as a value ('UpdateEnv'):
-- where releases live and which keys sign them, the path of the binary to
-- replace, its version, the platform, and how it was installed. So tests
-- run it against @file://@ releases and test keys, on a copy of a binary
-- in a temporary folder.
--
-- The new binary is downloaded and checked in a temporary folder beside
-- the old one, so the final rename stays on one file system. Any failure
-- leaves the old binary as it was and removes the temporary folder.
module Pantry.SelfUpdate.Command
  ( UpdateRequest (..)
  , UpdateEnv (..)
  , UpdateOutcome (..)
  , UpdateProblem (..)
  , selfUpdate
  , renderOutcome
  , renderProblem
  ) where

import Control.Exception (IOException, finally, try)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.SelfUpdate
import System.Directory
  ( createDirectory
  , getPermissions
  , removeFile
  , removePathForcibly
  , renameFile
  , setOwnerExecutable
  , setOwnerReadable
  , setPermissions
  )
import System.Exit (ExitCode (..))
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcessWithExitCode)
import System.Timeout (timeout)

-- | What to do.
data UpdateRequest
  = -- | @--check@: say whether a newer complete release exists, and change
    -- nothing.
    CheckOnly
  | -- | Install this version (@--version@), or the latest complete
    -- release.
    UpdateTo (Maybe Version)
  deriving stock (Eq, Show)

-- | Everything the command depends on.
data UpdateEnv = UpdateEnv
  { envSettings :: Settings
  -- ^ Where releases live and which keys may sign them.
  , envBinary :: FilePath
  -- ^ The binary to replace, after following links.
  , envCurrent :: Version
  -- ^ The version of that binary.
  , envPlatform :: Either PlatformError Platform
  -- ^ The platform whose release file to install.
  , envInstallMethod :: InstallMethod
  -- ^ How the binary was installed.
  }

-- | What the command did. Each is printed on standard output, and the
-- command exits with 0.
data UpdateOutcome
  = -- | Replaced the binary: the old and the new version.
    Updated Version Version
  | -- | A newer complete release exists: it, and the current version.
    Available Version Version
  | -- | No complete release is newer than this copy. Holds the latest.
    LatestIs Version
  | -- | @--version@ named the version already installed.
    AlreadyInstalled Version
  deriving stock (Eq, Show)

-- | Why the command changed nothing. Each is printed as an error, and the
-- command exits with 1.
data UpdateProblem
  = -- | Homebrew owns the binary.
    InstalledWithHomebrew
  | -- | The binary was built from source.
    BuiltFromSource
  | -- | @--version@ named a version older than the first signed release.
    TooOld Version
  | -- | No release is complete yet: @release.json@ is missing.
    NoCompleteRelease
  | -- | The release has no file, or no @.sha256@ or @.minisig@, for this
    -- platform. Holds the version, the platform, and the missing URL.
    NotInRelease Version Platform Text
  | -- | Pantry publishes no binary for this system.
    UnsupportedPlatform PlatformError
  | -- | Pantry can't create files in the binary's folder. Holds the folder.
    FolderNotWritable FilePath
  | -- | Finding, downloading, or checking the release failed.
    ReleaseFailed SelfUpdateError
  | -- | The new binary didn't print the expected version. Holds the
    -- expected version and what it printed or why it didn't run.
    WrongVersion Version Text
  | -- | Moving the new binary over the old one failed. Says why.
    ReplaceFailed Text
  deriving stock (Eq, Show)

-- | Runs @pantry self update@. Refuses copies that Homebrew owns or that
-- were built from source before contacting anything.
selfUpdate :: UpdateEnv -> UpdateRequest -> IO (Either UpdateProblem UpdateOutcome)
selfUpdate env request = case envInstallMethod env of
  Homebrew -> pure (Left InstalledWithHomebrew)
  FromSource -> pure (Left BuiltFromSource)
  Standalone _ -> case request of
    UpdateTo (Just v)
      | v < firstSignedVersion -> pure (Left (TooOld v))
      | v == current -> pure (Right (AlreadyInstalled v))
      | otherwise -> install v
    UpdateTo Nothing ->
      withLatest $ \latest ->
        if latest > current then install latest else pure (Right (LatestIs latest))
    CheckOnly ->
      withLatest $ \latest ->
        pure (Right (if latest > current then Available latest current else LatestIs latest))
  where
    current = envCurrent env
    settings = envSettings env
    binary = envBinary env
    folder = takeDirectory binary

    withLatest next =
      latestVersion settings >>= \case
        Left e -> pure (Left (ReleaseFailed e))
        Right Nothing -> pure (Left NoCompleteRelease)
        Right (Just latest) -> next latest

    install v = case envPlatform env of
      Left e -> pure (Left (UnsupportedPlatform e))
      Right p ->
        makeWorkFolder folder >>= \case
          Nothing -> pure (Left (FolderNotWritable folder))
          Just work -> replaceWith v p work `finally` removePathForcibly work

    replaceWith v p work =
      downloadRelease settings v p (work </> "download") >>= \case
        Left (DownloadNotFound url) -> pure (Left (NotInRelease v p url))
        Left e -> pure (Left (ReleaseFailed e))
        Right archive ->
          unpackRelease v p archive (work </> "unpacked") >>= \case
            Left e -> pure (Left (ReleaseFailed e))
            Right new -> do
              made <- try (getPermissions new >>= setPermissions new . setOwnerExecutable True . setOwnerReadable True)
              case made of
                Left (e :: IOException) -> pure (Left (ReplaceFailed (Text.pack (show e))))
                Right () ->
                  reportedVersion new >>= \case
                    Left printed -> pure (Left (WrongVersion v printed))
                    Right found
                      | found /= v -> pure (Left (WrongVersion v (renderVersion found)))
                      | otherwise ->
                          try (renameFile new binary) >>= \case
                            Left (e :: IOException) -> pure (Left (ReplaceFailed (Text.pack (show e))))
                            Right () -> pure (Right (Updated current v))

-- Creates an empty folder in this folder for the download. 'Nothing' when
-- the folder can't be written.
makeWorkFolder :: FilePath -> IO (Maybe FilePath)
makeWorkFolder folder = do
  r <- try $ do
    (path, h) <- openTempFile folder ".pantry-update"
    hClose h
    removeFile path
    createDirectory path
    pure path
  pure (either (\(_ :: IOException) -> Nothing) Just r)

-- How long the new binary may take to print its version.
versionCheckSeconds :: Int
versionCheckSeconds = 30

-- Runs the binary with @--version@, for at most 'versionCheckSeconds'.
-- Returns the version it printed, or what it printed when that isn't a
-- version.
reportedVersion :: FilePath -> IO (Either Text Version)
reportedVersion path = do
  outcome <- try (timeout (versionCheckSeconds * 1000000) (readProcessWithExitCode path ["--version"] ""))
  pure $ case outcome of
    Left (e :: IOException) -> Left ("it didn't run: " <> Text.pack (show e))
    Right Nothing -> Left ("it didn't finish within " <> Text.pack (show versionCheckSeconds) <> " seconds")
    Right (Just (ExitSuccess, out, _)) ->
      let printed = Text.strip (Text.pack out)
       in maybe (Left (quoted printed)) Right (parseVersion printed)
    Right (Just (ExitFailure code, _, err)) ->
      Left ("it exited with " <> Text.pack (show code) <> ": " <> Text.strip (Text.takeWhile (/= '\n') (Text.pack err)))
  where
    quoted t = "\"" <> t <> "\""

-- | The line printed on standard output for an outcome.
renderOutcome :: UpdateOutcome -> Text
renderOutcome = \case
  Updated old new -> "updated pantry " <> renderVersion old <> " to " <> renderVersion new
  Available new current -> "pantry " <> renderVersion new <> " is available (you have " <> renderVersion current <> ")"
  LatestIs latest -> "pantry " <> renderVersion latest <> " is the latest version"
  AlreadyInstalled v -> "pantry " <> renderVersion v <> " is already installed"

-- | The message for a problem, without the @error: @ label.
renderProblem :: UpdateProblem -> Text
renderProblem = \case
  InstalledWithHomebrew -> "pantry was installed with Homebrew. Update it with: brew upgrade gxmas/pantry/pantry"
  BuiltFromSource -> "this pantry was built from source. Update it by pulling the new version and rebuilding it"
  TooOld v ->
    "pantry " <> renderVersion v <> " is older than " <> renderVersion firstSignedVersion
      <> ", the first release Pantry can check. Install it with install.sh and PANTRY_VERSION="
      <> renderVersion v
      <> "; see https://github.com/gxmas/pantry/blob/main/docs/install-script.md"
  NoCompleteRelease -> "no pantry release is complete yet; try again later"
  NotInRelease v p url ->
    "the pantry " <> renderVersion v <> " release has no file for " <> platformName p <> " (" <> url
      <> "); the release may not be complete yet, so try again later"
  UnsupportedPlatform (MacOSTooOld v) -> "pantry needs macOS 15 or later; this is macOS " <> v
  UnsupportedPlatform (NoBinary os arch) ->
    "no pantry binary for " <> os <> " on " <> arch <> ". Build it from source: https://github.com/gxmas/pantry#development"
  FolderNotWritable dir -> "can't write to " <> Text.pack dir <> ", the folder of pantry"
  ReleaseFailed e -> releaseError e
  WrongVersion v printed -> "the downloaded pantry should print " <> renderVersion v <> " for --version, but " <> printed
  ReplaceFailed why -> "couldn't replace pantry: " <> why
  where
    releaseError = \case
      NoDownloader -> "pantry needs curl or wget to download releases"
      DownloadTimedOut url -> "downloading " <> url <> " took too long"
      DownloadNotFound url -> "couldn't download " <> url <> ": not found"
      DownloadFailed url why -> "couldn't download " <> url <> if Text.null why then "" else ": " <> why
      BadReleaseJson why -> "release.json doesn't name a version: " <> why
      ChecksumMismatch name expected actual ->
        "the SHA-256 of " <> name <> " doesn't match " <> name <> ".sha256 (expected " <> expected <> ", got " <> actual <> ")"
      BadSignature name e -> "the signature of " <> name <> " was refused: " <> signatureError e
      UnpackFailed why -> "couldn't unpack the release: " <> why
    signatureError = \case
      MalformedSignature why -> "it isn't a valid minisign signature: " <> why
      UnknownAlgorithm alg -> "it uses the unknown algorithm " <> alg
      UnknownKey keyId -> "it was made by the unknown key " <> keyId
      FileSignatureInvalid -> "it doesn't match the file"
      TrustedCommentSignatureInvalid -> "its trusted comment was changed"
      TrustedCommentMismatch expected found -> "its trusted comment is \"" <> found <> "\", not \"" <> expected <> "\""
