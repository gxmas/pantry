-- | Finds Pantry's latest complete release, downloads the file for this
-- system, and checks it: its SHA-256 and its minisign signature by one of
-- the public keys built into Pantry.
--
-- Releases live under a base URL laid out as GitHub lays out release
-- assets:
--
-- * @BASE\/latest\/download\/release.json@ holds @{"version": "X.Y.Z"}@,
--   the latest complete release. The release job uploads it last, so a
--   release without it isn't complete yet.
-- * @BASE\/download\/vX.Y.Z\/pantry-X.Y.Z-PLATFORM.tar.gz@, with @.sha256@
--   and @.minisig@ files beside it.
--
-- Downloads go through @curl@, or @wget@ when curl is missing, so Pantry
-- needs no HTTP or TLS library.
module Pantry.SelfUpdate
  ( -- * Settings
    Settings (..)
  , defaultReleasesUrl
  , releasesUrlFrom
  , settingsFromEnvironment

    -- * Versions
  , Version (..)
  , parseVersion
  , renderVersion
  , currentVersion
  , firstSignedVersion

    -- * Platforms
  , Platform (..)
  , platformName
  , PlatformFacts (..)
  , PlatformError (..)
  , platformFrom
  , detectPlatform

    -- * How this copy was installed
  , InstallMethod (..)
  , installMethodFrom
  , detectInstallMethod

    -- * Public keys and signatures
  , PublicKey
  , publicKeyId
  , parsePublicKey
  , builtInKeys
  , SignatureError (..)
  , trustedCommentFor
  , verifySignature
  , sha256Hex
  , checkSha256

    -- * Downloads
  , Downloader (..)
  , findDownloader
  , downloadCommand
  , releaseJsonUrl
  , releaseFileName
  , releaseFileUrl
  , SelfUpdateError (..)
  , latestVersion
  , downloadRelease
  , unpackRelease
  ) where

import Control.Exception (IOException, bracket, try)
import Crypto.Error (CryptoFailable (..))
import Crypto.Hash (Blake2b_512, Digest, hash)
import Crypto.Hash.SHA256 qualified as SHA256
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.Aeson ((.:))
import Data.Aeson qualified as Aeson
import Data.Aeson.Types qualified as Aeson
import Data.ByteArray qualified as ByteArray
import Data.ByteArray.Encoding (Base (..), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.Char (isDigit, isSpace)
import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Version qualified as DataVersion
import Paths_pantry qualified
import System.Directory (canonicalizePath, createDirectoryIfMissing, doesFileExist, findExecutable, getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv)
import System.Exit (ExitCode (..))
import System.FilePath (splitDirectories, takeDirectory, (</>))
import System.IO (hClose, openBinaryTempFile)
import System.Process (proc, readCreateProcessWithExitCode, readProcessWithExitCode)
import System.Timeout (timeout)
import Text.Read (readMaybe)

-- ---------------------------------------------------------------------
-- Settings

-- | Where releases live, which keys may sign them, and how long a
-- download may take.
data Settings = Settings
  { settingsReleasesUrl :: Text
  -- ^ The base URL, without a trailing slash.
  , settingsKeys :: [PublicKey]
  -- ^ A release file must be signed by one of these keys.
  , settingsTimeLimit :: Maybe Int
  -- ^ The most seconds one download may take. 'Nothing' means no limit.
  }

-- | The GitHub releases page of Pantry.
defaultReleasesUrl :: Text
defaultReleasesUrl = "https://github.com/gxmas/pantry/releases"

-- | The base URL from the value of @PANTRY_RELEASES_URL@: the default when
-- it is unset or empty, and otherwise the value without trailing slashes.
releasesUrlFrom :: Maybe String -> Text
releasesUrlFrom value = case Text.dropWhileEnd (== '/') . Text.strip . Text.pack <$> value of
  Just url | not (Text.null url) -> url
  _ -> defaultReleasesUrl

-- | Settings with the base URL from @PANTRY_RELEASES_URL@, the built-in
-- keys, and no time limit.
settingsFromEnvironment :: IO Settings
settingsFromEnvironment = do
  url <- releasesUrlFrom <$> lookupEnv "PANTRY_RELEASES_URL"
  pure Settings {settingsReleasesUrl = url, settingsKeys = builtInKeys, settingsTimeLimit = Nothing}

-- ---------------------------------------------------------------------
-- Versions

-- | A release version, @MAJOR.MINOR.PATCH@. Versions compare numerically,
-- so 0.10.0 is newer than 0.9.0.
data Version = Version Int Int Int
  deriving stock (Eq, Ord, Show)

-- | Reads @X.Y.Z@, with or without a leading @v@. 'Nothing' for anything
-- else.
parseVersion :: Text -> Maybe Version
parseVersion raw = case Text.splitOn "." (fromMaybe t (Text.stripPrefix "v" t)) of
  [a, b, c] -> Version <$> number a <*> number b <*> number c
  _ -> Nothing
  where
    t = Text.strip raw
    number part
      | not (Text.null part) && Text.all isDigit part = readMaybe (Text.unpack part)
      | otherwise = Nothing

-- | The version as @X.Y.Z@.
renderVersion :: Version -> Text
renderVersion (Version a b c) = Text.intercalate "." (map (Text.pack . show) [a, b, c])

-- | The version of this copy of Pantry, from its cabal file.
currentVersion :: Version
currentVersion = case DataVersion.versionBranch Paths_pantry.version <> repeat 0 of
  a : b : c : _ -> Version a b c
  _ -> Version 0 0 0

-- | The first release with signed files. Older releases can't be checked,
-- so Pantry never installs them itself.
firstSignedVersion :: Version
firstSignedVersion = Version 0 9 0

-- ---------------------------------------------------------------------
-- Platforms

-- | The systems Pantry publishes a binary for.
data Platform = X86_64Linux | Arm64MacOS | X86_64MacOS
  deriving stock (Eq, Show, Enum, Bounded)

-- | The platform's part of release file names, such as @x86_64-linux@.
platformName :: Platform -> Text
platformName = \case
  X86_64Linux -> "x86_64-linux"
  Arm64MacOS -> "arm64-macos"
  X86_64MacOS -> "x86_64-macos"

-- | What the system says about itself.
data PlatformFacts = PlatformFacts
  { factsOs :: Text
  -- ^ What @uname -s@ prints, such as @Linux@ or @Darwin@.
  , factsArch :: Text
  -- ^ What @uname -m@ prints, such as @x86_64@ or @arm64@.
  , factsMacOSVersion :: Maybe Text
  -- ^ What @sw_vers -productVersion@ prints, on macOS.
  , factsArm64Hardware :: Bool
  -- ^ True when @sysctl -n hw.optional.arm64@ prints 1, which it does on
  -- Apple silicon even under Rosetta.
  }
  deriving stock (Eq, Show)

-- | Why there is no binary for this system.
data PlatformError
  = -- | macOS older than 15. Holds its version.
    MacOSTooOld Text
  | -- | No binary for this system and processor. Holds both.
    NoBinary Text Text
  deriving stock (Eq, Show)

-- | The platform for these facts, by the same rules as @install.sh@.
platformFrom :: PlatformFacts -> Either PlatformError Platform
platformFrom facts = case factsOs facts of
  "Linux"
    | arch `elem` ["x86_64", "amd64"] -> Right X86_64Linux
  "Darwin"
    | majorBelow15 -> Left (MacOSTooOld macos)
    | arch == "arm64" || factsArm64Hardware facts -> Right Arm64MacOS
    | arch == "x86_64" -> Right X86_64MacOS
  os -> Left (NoBinary os arch)
  where
    arch = factsArch facts
    macos = fromMaybe "" (factsMacOSVersion facts)
    majorBelow15 = case readMaybe (Text.unpack (Text.takeWhile (/= '.') macos)) :: Maybe Int of
      Just major -> major < 15
      Nothing -> True

-- | The platform of this system, from @uname@, and on macOS @sw_vers@ and
-- @sysctl@.
detectPlatform :: IO (Either PlatformError Platform)
detectPlatform = do
  os <- run "uname" ["-s"]
  arch <- run "uname" ["-m"]
  (macos, arm64) <-
    if os == "Darwin"
      then (,) <$> (Just <$> run "sw_vers" ["-productVersion"]) <*> ((== "1") <$> run "sysctl" ["-n", "hw.optional.arm64"])
      else pure (Nothing, False)
  pure (platformFrom PlatformFacts {factsOs = os, factsArch = arch, factsMacOSVersion = macos, factsArm64Hardware = arm64})
  where
    -- An empty answer when the program is missing or fails.
    run program args = do
      r <- try (readProcessWithExitCode program args "")
      pure $ case r of
        Right (ExitSuccess, out, _) -> Text.strip (Text.pack out)
        Right _ -> ""
        Left (_ :: IOException) -> ""

-- ---------------------------------------------------------------------
-- Install method

-- | How this copy of Pantry was installed.
data InstallMethod
  = -- | Homebrew owns the binary.
    Homebrew
  | -- | Built with cabal, in a cabal store or a @dist-newstyle@ folder.
    FromSource
  | -- | A plain binary, such as one @install.sh@ put there. Holds its
    -- folder.
    Standalone FilePath
  deriving stock (Eq, Show)

-- | How the binary at this resolved path was installed, given the value of
-- @HOMEBREW_PREFIX@. 'Homebrew' when a part of the path is @Cellar@ or it
-- is under the prefix; 'FromSource' when a part is @dist-newstyle@, or a
-- @store@ folder inside a @.cabal@ or @cabal@ folder; otherwise
-- 'Standalone'.
installMethodFrom :: Maybe FilePath -> FilePath -> InstallMethod
installMethodFrom homebrewPrefix path
  | "Cellar" `elem` parts = Homebrew
  | Just prefix <- homebrewPrefix
  , let prefixParts = splitDirectories prefix
  , not (null prefix)
  , prefixParts `isPrefixOf` parts
  , length parts > length prefixParts =
      Homebrew
  | "dist-newstyle" `elem` parts = FromSource
  | inCabalStore parts = FromSource
  | otherwise = Standalone (takeDirectory path)
  where
    parts = splitDirectories path
    inCabalStore = \case
      [] -> False
      p : rest
        | p `elem` [".cabal", "cabal"] -> "store" `elem` rest || inCabalStore rest
        | otherwise -> inCabalStore rest

-- | How the binary at this path was installed, after following links,
-- with @HOMEBREW_PREFIX@ from the environment.
detectInstallMethod :: FilePath -> IO InstallMethod
detectInstallMethod path = do
  resolved <- either (\(_ :: IOException) -> path) id <$> try (canonicalizePath path)
  prefix <- lookupEnv "HOMEBREW_PREFIX"
  pure (installMethodFrom prefix resolved)

-- ---------------------------------------------------------------------
-- Keys and signatures

-- | A minisign Ed25519 public key.
data PublicKey = PublicKey ByteString Ed25519.PublicKey

instance Show PublicKey where
  show k = "PublicKey " <> Text.unpack (publicKeyId k)

-- | The key's ID as minisign prints it, such as @7E832E7BAE2AAE4F@.
publicKeyId :: PublicKey -> Text
publicKeyId (PublicKey keyId _) = renderKeyId keyId

-- minisign stores the ID little-endian and prints it as a number.
renderKeyId :: ByteString -> Text
renderKeyId = Text.toUpper . Text.decodeUtf8 . convertToBase Base16 . ByteString.reverse

-- | Reads a public key: either the base64 line minisign prints, or the
-- contents of a @.pub@ file with its comment line.
parsePublicKey :: Text -> Either Text PublicKey
parsePublicKey contents = do
  line <- case filter (\l -> not (Text.null l) && not ("untrusted comment:" `Text.isPrefixOf` l)) (map Text.strip (Text.lines contents)) of
    [l] -> Right l
    _ -> Left "expected one base64 line"
  raw <- either (const (Left "not valid base64")) Right (convertFromBase Base64 (Text.encodeUtf8 line))
  let (alg, rest) = ByteString.splitAt 2 raw
      (keyId, keyBytes) = ByteString.splitAt 8 rest
  if alg /= "Ed" || ByteString.length raw /= 42
    then Left "not a minisign Ed25519 public key"
    else case Ed25519.publicKey keyBytes of
      CryptoPassed k -> Right (PublicKey keyId k)
      CryptoFailed _ -> Left "not a valid Ed25519 public key"

-- | The keys that sign Pantry's releases, the same as @keys/minisign.pub@
-- in the repository.
builtInKeys :: [PublicKey]
builtInKeys =
  either (const []) pure . parsePublicKey
    =<< [ "RWRPriquey6DfsmyVdLKXoxPC+s4+b1hao57oWoU+PgTTEPClQnzD2hC" -- 7E832E7BAE2AAE4F
        ]

-- | Why a minisign signature was refused. Each check has its own
-- constructor.
data SignatureError
  = -- | The @.minisig@ file isn't laid out as minisign writes it. Says
    -- which part is wrong.
    MalformedSignature Text
  | -- | The signature uses an algorithm other than @ED@ or @Ed@.
    UnknownAlgorithm Text
  | -- | No trusted key has the signature's key ID. Holds the ID.
    UnknownKey Text
  | -- | The signature doesn't match the file: the file changed.
    FileSignatureInvalid
  | -- | The trusted comment's signature doesn't match: the comment changed.
    TrustedCommentSignatureInvalid
  | -- | The trusted comment is validly signed but names another release.
    -- Holds the expected and the found comment.
    TrustedCommentMismatch Text Text
  deriving stock (Eq, Show)

-- | The trusted comment every release file is signed with, such as
-- @pantry 0.9.0 pantry-0.9.0-x86_64-linux.tar.gz@.
trustedCommentFor :: Version -> Platform -> Text
trustedCommentFor v p = "pantry " <> renderVersion v <> " " <> releaseFileName v p

-- | Checks a minisign signature: it was made by one of the keys, over the
-- file's contents (prehashed @ED@ or legacy @Ed@), its trusted comment's
-- signature is valid, and the comment is exactly the expected one.
verifySignature :: [PublicKey] -> Text -> ByteString -> ByteString -> Either SignatureError ()
verifySignature keys expected content minisig = do
  (sigLine, trusted, globalLine) <- case filter (not . ByteString.null) (map stripCR (ByteString.split 10 minisig)) of
    untrusted : sigLine : trustedLine : globalLine : _
      | "untrusted comment:" `ByteString.isPrefixOf` untrusted
      , Just trusted <- ByteString.stripPrefix "trusted comment: " trustedLine ->
          Right (sigLine, trusted, globalLine)
    _ -> Left (MalformedSignature "expected an untrusted comment, a signature, a trusted comment, and its signature")
  raw <- base64 "signature" sigLine
  let (alg, rest) = ByteString.splitAt 2 raw
      (keyId, sigBytes) = ByteString.splitAt 8 rest
  check (ByteString.length raw == 74) (MalformedSignature "the signature has the wrong length")
  message <- case alg of
    "ED" -> Right (ByteArray.convert (hash content :: Digest Blake2b_512))
    "Ed" -> Right content
    other -> Left (UnknownAlgorithm (Text.decodeLatin1 other))
  key <- case [k | PublicKey i k <- keys, i == keyId] of
    k : _ -> Right k
    [] -> Left (UnknownKey (renderKeyId keyId))
  sig <- signature "signature" sigBytes
  check (Ed25519.verify key (message :: ByteString) sig) FileSignatureInvalid
  globalRaw <- base64 "trusted comment signature" globalLine
  globalSig <- signature "trusted comment signature" globalRaw
  check (Ed25519.verify key (sigBytes <> trusted) globalSig) TrustedCommentSignatureInvalid
  let found = Text.decodeUtf8Lenient trusted
  check (found == expected) (TrustedCommentMismatch expected found)
  where
    stripCR line = fromMaybe line (ByteString.stripSuffix "\r" line)
    check ok e = if ok then Right () else Left e
    base64 :: Text -> ByteString -> Either SignatureError ByteString
    base64 what line =
      either (const (Left (MalformedSignature ("the " <> what <> " isn't valid base64")))) Right (convertFromBase Base64 line)
    signature :: Text -> ByteString -> Either SignatureError Ed25519.Signature
    signature what bytes = case Ed25519.signature bytes of
      CryptoPassed s -> Right s
      CryptoFailed _ -> Left (MalformedSignature ("the " <> what <> " isn't an Ed25519 signature"))

-- | The SHA-256 of the bytes, in lowercase hex.
sha256Hex :: ByteString -> Text
sha256Hex = Text.decodeUtf8 . convertToBase Base16 . SHA256.hash

-- | Checks the bytes against the contents of a @.sha256@ file, whose
-- first word is the hex digest, as @shasum@ writes it. Returns the
-- expected and the actual digest when they differ.
checkSha256 :: ByteString -> ByteString -> Either (Text, Text) ()
checkSha256 content sumFile
  | expected == actual = Right ()
  | otherwise = Left (expected, actual)
  where
    expected = Text.toLower (Text.takeWhile (not . isSpace) (Text.strip (Text.decodeUtf8Lenient sumFile)))
    actual = sha256Hex content

-- ---------------------------------------------------------------------
-- Downloads

-- | The program that downloads files.
data Downloader = Curl FilePath | Wget FilePath
  deriving stock (Eq, Show)

-- | @curl@ when it is on the PATH, otherwise @wget@.
findDownloader :: IO (Maybe Downloader)
findDownloader = do
  curl <- findExecutable "curl"
  case curl of
    Just c -> pure (Just (Curl c))
    Nothing -> fmap Wget <$> findExecutable "wget"

-- | The program and arguments that download the URL to the file, with an
-- optional time limit in seconds. curl accepts only HTTPS and @file://@
-- URLs, and TLS 1.2 or later.
downloadCommand :: Downloader -> Maybe Int -> Text -> FilePath -> (FilePath, [String])
downloadCommand downloader limit url dest = case downloader of
  Curl c -> (c, ["--proto", "=https,file", "--tlsv1.2", "-fsSL"] <> maybe [] (\s -> ["--max-time", show s]) limit <> ["-o", dest, "--", Text.unpack url])
  Wget w -> (w, ["-nv"] <> maybe [] (\s -> ["--timeout=" <> show s, "--tries=1"]) limit <> ["-O", dest, "--", Text.unpack url])

-- | The URL of @release.json@, which names the latest complete release.
releaseJsonUrl :: Settings -> Text
releaseJsonUrl s = settingsReleasesUrl s <> "/latest/download/release.json"

-- | The release file's name, such as @pantry-0.9.0-x86_64-linux.tar.gz@.
releaseFileName :: Version -> Platform -> Text
releaseFileName v p = "pantry-" <> renderVersion v <> "-" <> platformName p <> ".tar.gz"

-- | The URL of the release file for this version and platform.
releaseFileUrl :: Settings -> Version -> Platform -> Text
releaseFileUrl s v p = settingsReleasesUrl s <> "/download/v" <> renderVersion v <> "/" <> releaseFileName v p

-- | Why finding, downloading, or checking a release failed.
data SelfUpdateError
  = -- | Neither @curl@ nor @wget@ is on the PATH.
    NoDownloader
  | -- | The download didn't finish within the time limit. Holds the URL.
    DownloadTimedOut Text
  | -- | The server has no such file. Holds the URL.
    DownloadNotFound Text
  | -- | The download failed for another reason. Holds the URL and what
    -- the downloader printed.
    DownloadFailed Text Text
  | -- | @release.json@ doesn't hold a version. Says what is wrong.
    BadReleaseJson Text
  | -- | The file's SHA-256 doesn't match its @.sha256@ file. Holds the
    -- file name, the expected and the actual digest.
    ChecksumMismatch Text Text Text
  | -- | The file's signature was refused. Holds the file name.
    BadSignature Text SignatureError
  | -- | @tar@ failed, or the archive lacks the binary. Says why.
    UnpackFailed Text
  deriving stock (Eq, Show)

-- | The latest complete release. 'Nothing' when @release.json@ is
-- missing, which means no release is complete yet.
latestVersion :: Settings -> IO (Either SelfUpdateError (Maybe Version))
latestVersion s = withTempFile $ \tmp -> do
  r <- download s (releaseJsonUrl s) tmp
  case r of
    Left (DownloadNotFound _) -> pure (Right Nothing)
    Left e -> pure (Left e)
    Right () -> do
      bytes <- ByteString.readFile tmp
      pure $ case Aeson.eitherDecodeStrict bytes of
        Left e -> Left (BadReleaseJson (Text.pack e))
        Right value -> case Aeson.parseEither versionField value of
          Left e -> Left (BadReleaseJson (Text.pack e))
          Right raw -> maybe (Left (BadReleaseJson ("not a version: " <> raw))) (Right . Just) (parseVersion raw)
  where
    versionField = Aeson.withObject "release.json" (.: "version")

-- | Downloads the release file for this version and platform, with its
-- @.sha256@ and @.minisig@, into the folder, and checks both. Returns the
-- path of the checked file.
downloadRelease :: Settings -> Version -> Platform -> FilePath -> IO (Either SelfUpdateError FilePath)
downloadRelease s v p dir = do
  createDirectoryIfMissing True dir
  let name = releaseFileName v p
      url = releaseFileUrl s v p
      file = dir </> Text.unpack name
  steps
    [ download s url file
    , download s (url <> ".sha256") (file <> ".sha256")
    , download s (url <> ".minisig") (file <> ".minisig")
    ]
    $ do
      content <- ByteString.readFile file
      sumFile <- ByteString.readFile (file <> ".sha256")
      minisig <- ByteString.readFile (file <> ".minisig")
      pure $ case checkSha256 content sumFile of
        Left (expected, actual) -> Left (ChecksumMismatch name expected actual)
        Right () -> case verifySignature (settingsKeys s) (trustedCommentFor v p) content minisig of
          Left e -> Left (BadSignature name e)
          Right () -> Right file
  where
    steps [] final = final
    steps (a : rest) final = a >>= either (pure . Left) (const (steps rest final))

-- | Unpacks a checked release file into the folder with @tar@. Returns
-- the path of @pantry-X.Y.Z-PLATFORM\/pantry@ inside it.
unpackRelease :: Version -> Platform -> FilePath -> FilePath -> IO (Either SelfUpdateError FilePath)
unpackRelease v p archive dir = do
  createDirectoryIfMissing True dir
  let inner = "pantry-" <> Text.unpack (renderVersion v) <> "-" <> Text.unpack (platformName p) </> "pantry"
  r <- try (readCreateProcessWithExitCode (proc "tar" ["-xzf", archive, "-C", dir, inner]) "")
  case r of
    Left (e :: IOException) -> pure (Left (UnpackFailed ("couldn't run tar: " <> Text.pack (show e))))
    Right (ExitFailure _, out, err) -> pure (Left (UnpackFailed (firstLine (if null err then out else err))))
    Right (ExitSuccess, _, _) -> do
      ok <- doesFileExist (dir </> inner)
      pure (if ok then Right (dir </> inner) else Left (UnpackFailed ("the archive has no " <> Text.pack inner)))

-- Downloads the URL to the file.
download :: Settings -> Text -> FilePath -> IO (Either SelfUpdateError ())
download s url dest =
  findDownloader >>= \case
    Nothing -> pure (Left NoDownloader)
    Just downloader -> do
      let (program, args) = downloadCommand downloader (settingsTimeLimit s) url dest
          -- The program's own limit should fire first; this one catches a
          -- program that ignores it.
          backstop = maybe (fmap Just) (\secs -> timeout ((secs + 2) * 1000000)) (settingsTimeLimit s)
      r <- try (backstop (readCreateProcessWithExitCode (proc program args) ""))
      pure $ case r of
        Left (e :: IOException) -> Left (DownloadFailed url (Text.pack (show e)))
        Right Nothing -> Left (DownloadTimedOut url)
        Right (Just (ExitSuccess, _, _)) -> Right ()
        Right (Just (ExitFailure code, _, err)) -> Left (classify downloader code (Text.pack err))
  where
    classify downloader code err = case downloader of
      -- 22: HTTP error with -f; 37: a file:// file can't be read; 28: timeout.
      Curl _
        | code == 37 || (code == 22 && "404" `Text.isInfixOf` err) -> DownloadNotFound url
        | code == 28 -> DownloadTimedOut url
      -- 8: the server answered with an error.
      Wget _
        | code == 8 && "404" `Text.isInfixOf` err -> DownloadNotFound url
      _ -> DownloadFailed url (firstLine (Text.unpack err))

firstLine :: String -> Text
firstLine = Text.strip . Text.takeWhile (/= '\n') . Text.pack

-- Runs the action with the path of a new empty file, and removes it after.
withTempFile :: (FilePath -> IO a) -> IO a
withTempFile = bracket make remove
  where
    make = do
      tmp <- getTemporaryDirectory
      (path, h) <- openBinaryTempFile tmp "pantry-release"
      hClose h
      pure path
    remove path = try (removeFile path) :: IO (Either IOException ())

