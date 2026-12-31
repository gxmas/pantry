-- | End-to-end tests for @pantry self update@ ("Pantry.SelfUpdate.Command"),
-- written from docs/cli.md ("pantry self update") and issue #22.
--
-- Each test builds releases in a scratch folder, laid out like GitHub's
-- and reached through @file://@ URLs, signed with a crypton test key. The
-- binary to replace is a shell script in its own folder, so no test uses
-- the network or touches the real binary.
module Pantry.SelfUpdateCliSpec (spec) where

import Control.Exception (IOException, bracket, try)
import Control.Monad (forM_)
import Crypto.Error (throwCryptoError)
import Crypto.Hash (Blake2b_512, Digest, hash)
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.ByteArray qualified as ByteArray
import Data.ByteArray.Encoding (Base (..), convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as BC
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Pantry.SelfUpdate
import Pantry.SelfUpdate.Command
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , executable
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  , setOwnerExecutable
  , setPermissions
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (callProcess, readProcess)
import Test.Hspec

-- ---------------------------------------------------------------------
-- Test keys and signatures

data TestKey = TestKey ByteString Ed25519.SecretKey

testKey :: TestKey
testKey = TestKey (ByteString.pack [1 .. 8]) (throwCryptoError (Ed25519.secretKey (ByteString.replicate 32 7)))

otherKey :: TestKey
otherKey = TestKey (ByteString.pack [9 .. 16]) (throwCryptoError (Ed25519.secretKey (ByteString.replicate 32 9)))

publicKeyOf :: TestKey -> PublicKey
publicKeyOf (TestKey keyId sk) =
  either (error . Text.unpack) id . parsePublicKey $
    Text.decodeUtf8 (convertToBase Base64 ("Ed" <> keyId <> ByteArray.convert (Ed25519.toPublic sk)))

-- A prehashed .minisig file as minisign writes it.
minisig :: TestKey -> Text -> ByteString -> ByteString
minisig (TestKey keyId sk) comment content =
  BC.unlines
    [ "untrusted comment: signature from a test key"
    , convertToBase Base64 ("ED" <> keyId <> sig)
    , "trusted comment: " <> trusted
    , convertToBase Base64 (ByteArray.convert (Ed25519.sign sk pk (sig <> trusted)) :: ByteString)
    ]
  where
    pk = Ed25519.toPublic sk
    trusted = Text.encodeUtf8 comment
    sig = ByteArray.convert (Ed25519.sign sk pk (ByteArray.convert (hash content :: Digest Blake2b_512) :: ByteString))

-- ---------------------------------------------------------------------
-- Scenes

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, h) <- openTempFile tmp "pantry-self-update-cli"
        hClose h
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    -- A test may leave the binary's folder read-only.
    (\dir -> callProcess "chmod" ["-R", "u+w", dir] >> removePathForcibly dir)

v121, v122, v123 :: Version
v121 = Version 1 2 1
v122 = Version 1 2 2
v123 = Version 1 2 3

-- A shell script that prints this for @--version@.
script :: Text -> String
script printed = "#!/bin/sh\necho " <> Text.unpack printed <> "\n"

-- Publishes a release for x86_64-linux under ROOT/releases, whose binary
-- prints PRINTED for @--version@, signed by the key.
publish :: FilePath -> TestKey -> Version -> Text -> IO ()
publish root key v printed = do
  let name = "pantry-" <> Text.unpack (renderVersion v) <> "-x86_64-linux"
      build = root </> "build" </> Text.unpack (renderVersion v)
      dir = root </> "releases" </> "download" </> ("v" <> Text.unpack (renderVersion v))
      file = dir </> name <> ".tar.gz"
  createDirectoryIfMissing True (build </> name)
  createDirectoryIfMissing True dir
  writeFile (build </> name </> "pantry") (script printed)
  callProcess "chmod" ["755", build </> name </> "pantry"]
  callProcess "tar" ["-czf", file, "-C", build, name]
  content <- ByteString.readFile file
  ByteString.writeFile (file <> ".sha256") (Text.encodeUtf8 (sha256Hex content) <> "  " <> BC.pack name <> ".tar.gz\n")
  ByteString.writeFile (file <> ".minisig") (minisig key (trustedCommentFor v X86_64Linux) content)

-- Names the latest complete release in release.json.
markLatest :: FilePath -> Version -> IO ()
markLatest root v = do
  let dir = root </> "releases" </> "latest" </> "download"
  createDirectoryIfMissing True dir
  writeFile (dir </> "release.json") ("{\"version\": \"" <> Text.unpack (renderVersion v) <> "\"}\n")

-- Releases 1.2.1 and 1.2.3, with 1.2.3 the latest, and a standalone
-- pantry 1.2.2 at ROOT/bin/pantry. Returns the environment.
scene :: FilePath -> IO UpdateEnv
scene root = do
  publish root testKey v121 "1.2.1"
  publish root testKey v123 "1.2.3"
  markLatest root v123
  let bin = root </> "bin"
  createDirectoryIfMissing True bin
  writeFile (bin </> "pantry") (script "1.2.2")
  callProcess "chmod" ["755", bin </> "pantry"]
  pure
    UpdateEnv
      { envSettings = Settings {settingsReleasesUrl = "file://" <> Text.pack (root </> "releases"), settingsKeys = [publicKeyOf testKey], settingsTimeLimit = Just 10}
      , envBinary = bin </> "pantry"
      , envCurrent = v122
      , envPlatform = Right X86_64Linux
      , envInstallMethod = Standalone bin
      }

-- What the binary prints for --version.
runs :: UpdateEnv -> IO String
runs env = readProcess (envBinary env) ["--version"] ""

-- The binary still prints 1.2.2, and nothing else is in its folder.
unchanged :: FilePath -> UpdateEnv -> Expectation
unchanged root env = do
  runs env `shouldReturn` "1.2.2\n"
  listDirectory (root </> "bin") `shouldReturn` ["pantry"]

-- ---------------------------------------------------------------------

spec :: Spec
spec = describe "pantry self update" $ do
  describe "output" $ do
    it "prints the contract's lines" $ do
      renderOutcome (Updated (Version 0 9 0) (Version 0 9 1)) `shouldBe` "updated pantry 0.9.0 to 0.9.1"
      renderOutcome (Available (Version 0 9 1) (Version 0 9 0)) `shouldBe` "pantry 0.9.1 is available (you have 0.9.0)"
      renderOutcome (LatestIs (Version 0 9 0)) `shouldBe` "pantry 0.9.0 is the latest version"
    it "points Homebrew copies to brew" $
      renderProblem InstalledWithHomebrew `shouldBe` "pantry was installed with Homebrew. Update it with: brew upgrade gxmas/pantry/pantry"
    it "points versions older than the first signed release to install.sh with PANTRY_VERSION" $ do
      let message = renderProblem (TooOld (Version 0 8 0))
      forM_ ["install.sh", "PANTRY_VERSION=0.8.0", "0.9.0"] $ \part ->
        message `shouldSatisfy` Text.isInfixOf part
    it "suggests trying again later when the release isn't complete" $ do
      renderProblem NoCompleteRelease `shouldSatisfy` Text.isInfixOf "try again later"
      renderProblem (NotInRelease v123 Arm64MacOS "u") `shouldSatisfy` Text.isInfixOf "try again later"

  it "replaces the binary with the latest release" $
    withScratch $ \root -> do
      env <- scene root
      selfUpdate env (UpdateTo Nothing) `shouldReturn` Right (Updated v122 v123)
      runs env `shouldReturn` "1.2.3\n"
      (executable <$> getPermissions (envBinary env)) `shouldReturn` True
      listDirectory (root </> "bin") `shouldReturn` ["pantry"]

  it "keeps the binary executable even when the archive's copy isn't" $
    withScratch $ \root -> do
      env <- scene root
      -- Republish 1.2.3 with a binary that isn't executable.
      let name = "pantry-1.2.3-x86_64-linux"
          build = root </> "build" </> "1.2.3"
      getPermissions (build </> name </> "pantry") >>= setPermissions (build </> name </> "pantry") . setOwnerExecutable False
      let file = root </> "releases" </> "download" </> "v1.2.3" </> name <> ".tar.gz"
      callProcess "tar" ["-czf", file, "-C", build, name]
      content <- ByteString.readFile file
      ByteString.writeFile (file <> ".sha256") (Text.encodeUtf8 (sha256Hex content) <> "\n")
      ByteString.writeFile (file <> ".minisig") (minisig testKey (trustedCommentFor v123 X86_64Linux) content)
      selfUpdate env (UpdateTo Nothing) `shouldReturn` Right (Updated v122 v123)
      runs env `shouldReturn` "1.2.3\n"

  it "says the binary is the latest version, and changes nothing" $
    withScratch $ \root -> do
      env <- scene root
      markLatest root v122
      selfUpdate env (UpdateTo Nothing) `shouldReturn` Right (LatestIs v122)
      unchanged root env

  it "doesn't go back to an older latest release without --version" $
    withScratch $ \root -> do
      env <- scene root
      markLatest root v121
      selfUpdate env (UpdateTo Nothing) `shouldReturn` Right (LatestIs v121)
      unchanged root env

  describe "--check" $ do
    it "says a newer release exists, and changes nothing" $
      withScratch $ \root -> do
        env <- scene root
        selfUpdate env CheckOnly `shouldReturn` Right (Available v123 v122)
        unchanged root env
    it "says the binary is the latest version" $
      withScratch $ \root -> do
        env <- scene root
        markLatest root v122
        selfUpdate env CheckOnly `shouldReturn` Right (LatestIs v122)
        unchanged root env

  describe "--version" $ do
    it "installs an older version" $
      withScratch $ \root -> do
        env <- scene root
        selfUpdate env (UpdateTo (Just v121)) `shouldReturn` Right (Updated v122 v121)
        runs env `shouldReturn` "1.2.1\n"
        listDirectory (root </> "bin") `shouldReturn` ["pantry"]
    it "installs a version newer than release.json names" $
      withScratch $ \root -> do
        env <- scene root
        markLatest root v121
        selfUpdate env (UpdateTo (Just v123)) `shouldReturn` Right (Updated v122 v123)
        runs env `shouldReturn` "1.2.3\n"
    it "says the version is already installed, and changes nothing" $
      withScratch $ \root -> do
        env <- scene root
        selfUpdate env (UpdateTo (Just v122)) `shouldReturn` Right (AlreadyInstalled v122)
        unchanged root env
    it "refuses a version older than the first signed release, without contacting anything" $
      withScratch $ \root -> do
        env <- scene root
        let nowhere = env {envSettings = (envSettings env) {settingsReleasesUrl = "file:///nonexistent"}}
        selfUpdate nowhere (UpdateTo (Just (Version 0 8 0))) `shouldReturn` Left (TooOld (Version 0 8 0))
        unchanged root env
    it "says when the release doesn't exist" $
      withScratch $ \root -> do
        env <- scene root
        r <- selfUpdate env (UpdateTo (Just (Version 1 2 4)))
        r `shouldSatisfy` \case Left (NotInRelease v X86_64Linux _) -> v == Version 1 2 4; _ -> False
        unchanged root env

  describe "refuses copies it doesn't own, without contacting anything" $ do
    forM_ [(Homebrew, InstalledWithHomebrew), (FromSource, BuiltFromSource)] $ \(method, problem) ->
      forM_ [CheckOnly, UpdateTo Nothing, UpdateTo (Just v123)] $ \request ->
        it (show method <> ", " <> show request) $
          withScratch $ \root -> do
            env <- scene root
            let owned = env {envInstallMethod = method, envSettings = (envSettings env) {settingsReleasesUrl = "file:///nonexistent"}}
            selfUpdate owned request `shouldReturn` Left problem
            unchanged root env

  describe "leaves the old binary unchanged and removes its temporary folder" $ do
    it "when the folder isn't writable, naming it" $
      withScratch $ \root -> do
        env <- scene root
        callProcess "chmod" ["555", root </> "bin"]
        -- Root can write anyway.
        writable <- (writeFile (root </> "bin" </> "probe") "" >> removeFile (root </> "bin" </> "probe") >> pure True) `orElse` False
        if writable
          then pendingWith "the folder stays writable for this user"
          else do
            selfUpdate env (UpdateTo Nothing) `shouldReturn` Left (FolderNotWritable (root </> "bin"))
            unchanged root env

    it "when the signature is by an unknown key" $
      withScratch $ \root -> do
        env <- scene root
        publish root otherKey v123 "1.2.3"
        r <- selfUpdate env (UpdateTo Nothing)
        r `shouldSatisfy` \case Left (ReleaseFailed (BadSignature _ (UnknownKey _))) -> True; _ -> False
        unchanged root env

    it "when the file doesn't match its SHA-256" $
      withScratch $ \root -> do
        env <- scene root
        let file = root </> "releases" </> "download" </> "v1.2.3" </> "pantry-1.2.3-x86_64-linux.tar.gz"
        ByteString.writeFile (file <> ".sha256") (Text.encodeUtf8 (sha256Hex "other") <> "\n")
        r <- selfUpdate env (UpdateTo Nothing)
        r `shouldSatisfy` \case Left (ReleaseFailed (ChecksumMismatch {})) -> True; _ -> False
        unchanged root env

    it "when the new binary prints another version" $
      withScratch $ \root -> do
        env <- scene root
        publish root testKey v123 "9.9.9"
        selfUpdate env (UpdateTo Nothing) `shouldReturn` Left (WrongVersion v123 "9.9.9")
        unchanged root env

    it "when no release is complete" $
      withScratch $ \root -> do
        env <- scene root
        removeFile (root </> "releases" </> "latest" </> "download" </> "release.json")
        selfUpdate env (UpdateTo Nothing) `shouldReturn` Left NoCompleteRelease
        selfUpdate env CheckOnly `shouldReturn` Left NoCompleteRelease
        unchanged root env

    it "when the release has no file for this platform" $
      withScratch $ \root -> do
        env <- scene root
        r <- selfUpdate env {envPlatform = Right Arm64MacOS} (UpdateTo Nothing)
        r `shouldSatisfy` \case Left (NotInRelease v Arm64MacOS _) -> v == v123; _ -> False
        unchanged root env

    it "when the release has no signature yet" $
      withScratch $ \root -> do
        env <- scene root
        removeFile (root </> "releases" </> "download" </> "v1.2.3" </> "pantry-1.2.3-x86_64-linux.tar.gz.minisig")
        r <- selfUpdate env (UpdateTo Nothing)
        r `shouldSatisfy` \case Left (NotInRelease {}) -> True; _ -> False
        unchanged root env

    it "when Pantry has no binary for the system" $
      withScratch $ \root -> do
        env <- scene root
        selfUpdate env {envPlatform = Left (NoBinary "FreeBSD" "amd64")} (UpdateTo Nothing)
          `shouldReturn` Left (UnsupportedPlatform (NoBinary "FreeBSD" "amd64"))
        unchanged root env
  where
    orElse action fallback = either (\(_ :: IOException) -> fallback) id <$> try action
