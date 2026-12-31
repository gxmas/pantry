-- | Tests for "Pantry.SelfUpdate".
--
-- The golden signature in @test/fixtures/self-update@ was made by the real
-- minisign program (2.0.1, @minisign -G -E -W@) with a throwaway key whose
-- secret half was deleted. Every other signature is made here with
-- crypton, from fixed test keys. Releases are folders laid out like
-- GitHub's, reached through @file://@ URLs, so no test uses the network.
module Pantry.SelfUpdateSpec (spec) where

import Control.Exception (bracket)
import Crypto.Error (throwCryptoError)
import Crypto.Hash (Blake2b_512, Digest, hash)
import Crypto.PubKey.Ed25519 qualified as Ed25519
import Data.ByteArray qualified as ByteArray
import Data.ByteArray.Encoding (Base (..), convertFromBase, convertToBase)
import Data.ByteString (ByteString)
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as BC
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Pantry.SelfUpdate
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (callProcess)
import Test.Hspec

-- ---------------------------------------------------------------------
-- Test keys and signatures

data TestKey = TestKey ByteString Ed25519.SecretKey

testKey :: TestKey
testKey = TestKey (ByteString.pack [1 .. 8]) (throwCryptoError (Ed25519.secretKey (ByteString.replicate 32 7)))

otherKey :: TestKey
otherKey = TestKey (ByteString.pack [9 .. 16]) (throwCryptoError (Ed25519.secretKey (ByteString.replicate 32 9)))

-- The key as minisign prints it.
publicLine :: TestKey -> Text
publicLine (TestKey keyId sk) =
  Text.decodeUtf8 (convertToBase Base64 ("Ed" <> keyId <> ByteArray.convert (Ed25519.toPublic sk)))

publicKeyOf :: TestKey -> PublicKey
publicKeyOf k = either (error . Text.unpack) id (parsePublicKey (publicLine k))

-- A .minisig file as minisign writes it, prehashed or legacy.
minisig :: TestKey -> Bool -> Text -> ByteString -> ByteString
minisig (TestKey keyId sk) prehashed comment content =
  BC.unlines
    [ "untrusted comment: signature from a test key"
    , b64 (alg <> keyId <> sig)
    , "trusted comment: " <> trusted
    , b64 (ByteArray.convert (Ed25519.sign sk pk (sig <> trusted)))
    ]
  where
    pk = Ed25519.toPublic sk
    trusted = Text.encodeUtf8 comment
    (alg, message)
      | prehashed = ("ED", ByteArray.convert (hash content :: Digest Blake2b_512))
      | otherwise = ("Ed", content)
    sig = ByteArray.convert (Ed25519.sign sk pk (message :: ByteString))
    b64 = convertToBase Base64

-- ---------------------------------------------------------------------
-- Scratch folders and releases

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, h) <- openTempFile tmp "pantry-self-update"
        hClose h
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly

v123 :: Version
v123 = Version 1 2 3

-- Lays out a complete release 1.2.3 for x86_64-linux under ROOT/releases,
-- signed by the test key. Returns settings that point at it.
makeRelease :: FilePath -> IO Settings
makeRelease root = do
  let base = root </> "releases"
      name = "pantry-1.2.3-x86_64-linux"
      build = root </> "build"
      dir = base </> "download" </> "v1.2.3"
      file = dir </> name <> ".tar.gz"
  createDirectoryIfMissing True (build </> name)
  createDirectoryIfMissing True dir
  createDirectoryIfMissing True (base </> "latest" </> "download")
  writeFile (build </> name </> "pantry") "#!/bin/sh\necho 1.2.3\n"
  callProcess "tar" ["-czf", file, "-C", build, name]
  content <- ByteString.readFile file
  ByteString.writeFile (file <> ".sha256") (Text.encodeUtf8 (sha256Hex content) <> "  " <> BC.pack name <> ".tar.gz\n")
  ByteString.writeFile (file <> ".minisig") (minisig testKey True (trustedCommentFor v123 X86_64Linux) content)
  writeFile (base </> "latest" </> "download" </> "release.json") "{\"version\": \"1.2.3\"}\n"
  pure Settings {settingsReleasesUrl = "file://" <> Text.pack base, settingsKeys = [publicKeyOf testKey], settingsTimeLimit = Just 10}

releaseFile :: FilePath -> FilePath
releaseFile root = root </> "releases" </> "download" </> "v1.2.3" </> "pantry-1.2.3-x86_64-linux.tar.gz"

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
  describe "versions" $ do
    it "reads X.Y.Z with or without a v" $ do
      parseVersion "0.9.0" `shouldBe` Just (Version 0 9 0)
      parseVersion "v1.10.2" `shouldBe` Just (Version 1 10 2)
    it "refuses anything else" $
      mapM_ (\t -> parseVersion t `shouldBe` Nothing) ["", "1.2", "1.2.3.4", "1.x.3", "1..3", "-1.2.3", "1.2.3-rc1"]
    it "compares numerically" $ do
      Version 0 10 0 > Version 0 9 0 `shouldBe` True
      Version 1 0 0 > Version 0 99 99 `shouldBe` True
    it "renders as X.Y.Z" $
      renderVersion (Version 0 10 2) `shouldBe` "0.10.2"
    it "sets the first signed version to 0.9.0" $
      firstSignedVersion `shouldBe` Version 0 9 0

  describe "releasesUrlFrom" $ do
    it "is GitHub's releases page when PANTRY_RELEASES_URL is unset or empty" $ do
      releasesUrlFrom Nothing `shouldBe` "https://github.com/gxmas/pantry/releases"
      releasesUrlFrom (Just "") `shouldBe` defaultReleasesUrl
    it "uses PANTRY_RELEASES_URL without trailing slashes" $
      releasesUrlFrom (Just "file:///tmp/r//") `shouldBe` "file:///tmp/r"

  describe "platformFrom" $ do
    let facts os arch macos arm64 = PlatformFacts {factsOs = os, factsArch = arch, factsMacOSVersion = macos, factsArm64Hardware = arm64}
    it "finds x86_64 Linux" $ do
      platformFrom (facts "Linux" "x86_64" Nothing False) `shouldBe` Right X86_64Linux
      platformFrom (facts "Linux" "amd64" Nothing False) `shouldBe` Right X86_64Linux
    it "refuses Linux on other processors" $
      platformFrom (facts "Linux" "aarch64" Nothing False) `shouldBe` Left (NoBinary "Linux" "aarch64")
    it "finds Apple silicon" $
      platformFrom (facts "Darwin" "arm64" (Just "15.1") True) `shouldBe` Right Arm64MacOS
    it "finds Apple silicon under Rosetta" $
      platformFrom (facts "Darwin" "x86_64" (Just "26.0") True) `shouldBe` Right Arm64MacOS
    it "finds Intel Macs" $
      platformFrom (facts "Darwin" "x86_64" (Just "15.0") False) `shouldBe` Right X86_64MacOS
    it "refuses macOS older than 15, naming it" $
      platformFrom (facts "Darwin" "arm64" (Just "14.6.1") True) `shouldBe` Left (MacOSTooOld "14.6.1")
    it "refuses other systems, naming them" $
      platformFrom (facts "FreeBSD" "amd64" Nothing False) `shouldBe` Left (NoBinary "FreeBSD" "amd64")
    it "names platforms as release files do" $
      map platformName [minBound .. maxBound] `shouldBe` ["x86_64-linux", "arm64-macos", "x86_64-macos"]

  describe "installMethodFrom" $ do
    it "finds Homebrew from a Cellar folder" $ do
      installMethodFrom Nothing "/opt/homebrew/Cellar/pantry/0.9.0/bin/pantry" `shouldBe` Homebrew
      installMethodFrom Nothing "/home/linuxbrew/.linuxbrew/Cellar/pantry/0.9.0/bin/pantry" `shouldBe` Homebrew
    it "finds Homebrew under HOMEBREW_PREFIX" $
      installMethodFrom (Just "/opt/homebrew") "/opt/homebrew/opt/pantry/bin/pantry" `shouldBe` Homebrew
    it "ignores a path that only starts with the same letters as HOMEBREW_PREFIX" $
      installMethodFrom (Just "/opt/home") "/opt/homebrew2/bin/pantry" `shouldBe` Standalone "/opt/homebrew2/bin"
    it "ignores an empty HOMEBREW_PREFIX" $
      installMethodFrom (Just "") "/usr/local/bin/pantry" `shouldBe` Standalone "/usr/local/bin"
    it "finds a cabal store" $ do
      installMethodFrom Nothing "/Users/me/.cabal/store/ghc-9.10.3/pantry-0.9.0-abc/bin/pantry" `shouldBe` FromSource
      installMethodFrom Nothing "/home/me/.local/state/cabal/store/ghc-9.10.3/pantry-0.9.0-abc/bin/pantry" `shouldBe` FromSource
    it "finds dist-newstyle" $
      installMethodFrom Nothing "/src/pantry/dist-newstyle/build/x86_64-linux/ghc-9.10.3/pantry-0.9.0/x/pantry/build/pantry/pantry" `shouldBe` FromSource
    it "calls anything else standalone, with its folder" $
      installMethodFrom (Just "/opt/homebrew") "/home/me/.local/bin/pantry" `shouldBe` Standalone "/home/me/.local/bin"
    it "doesn't take a store folder outside cabal for a cabal store" $
      installMethodFrom Nothing "/srv/store/bin/pantry" `shouldBe` Standalone "/srv/store/bin"

  describe "public keys" $ do
    it "builds in the release key" $
      map publicKeyId builtInKeys `shouldBe` ["7E832E7BAE2AAE4F"]
    it "reads a .pub file minisign wrote" $ do
      pub <- readFile "test/fixtures/self-update/test.pub"
      publicKeyId <$> parsePublicKey (Text.pack pub) `shouldBe` Right "FA779E154FFDABC7"
    it "refuses a line that isn't a minisign Ed25519 key" $ do
      parsePublicKey "not base64!" `shouldSatisfy` either (const True) (const False)
      parsePublicKey (Text.decodeUtf8 (convertToBase Base64 ("Ed" <> ByteString.replicate 10 0 :: ByteString))) `shouldSatisfy` either (const True) (const False)

  describe "verifySignature" $ do
    let golden = "test/fixtures/self-update/pantry-9.9.9-x86_64-linux.tar.gz"
        goldenComment = trustedCommentFor (Version 9 9 9) X86_64Linux
        goldenFiles = do
          pub <- readFile "test/fixtures/self-update/test.pub"
          content <- ByteString.readFile golden
          sig <- ByteString.readFile (golden <> ".minisig")
          key <- either (fail . Text.unpack) pure (parsePublicKey (Text.pack pub))
          pure (key, content, sig)

    it "accepts a signature made by the real minisign program" $ do
      (key, content, sig) <- goldenFiles
      goldenComment `shouldBe` "pantry 9.9.9 pantry-9.9.9-x86_64-linux.tar.gz"
      verifySignature [publicKeyOf testKey, key] goldenComment content sig `shouldBe` Right ()

    it "refuses a changed file" $ do
      (key, content, sig) <- goldenFiles
      verifySignature [key] goldenComment (content <> "x") sig `shouldBe` Left FileSignatureInvalid

    it "refuses a changed trusted comment" $ do
      (key, content, sig) <- goldenFiles
      let changed = BC.unlines [if "trusted comment: " `ByteString.isPrefixOf` l then "trusted comment: pantry 9.9.9 pantry-9.9.9-arm64-macos.tar.gz" else l | l <- BC.lines sig]
      verifySignature [key] "pantry 9.9.9 pantry-9.9.9-arm64-macos.tar.gz" content changed `shouldBe` Left TrustedCommentSignatureInvalid

    it "refuses an unknown key" $ do
      (_, content, sig) <- goldenFiles
      verifySignature [publicKeyOf testKey] goldenComment content sig `shouldBe` Left (UnknownKey "FA779E154FFDABC7")
      verifySignature [] goldenComment content sig `shouldBe` Left (UnknownKey "FA779E154FFDABC7")

    it "accepts prehashed and legacy signatures made with crypton" $ do
      let comment = trustedCommentFor v123 Arm64MacOS
      verifySignature [publicKeyOf testKey] comment "data" (minisig testKey True comment "data") `shouldBe` Right ()
      verifySignature [publicKeyOf testKey] comment "data" (minisig testKey False comment "data") `shouldBe` Right ()

    it "picks the signing key from several" $ do
      let comment = trustedCommentFor v123 Arm64MacOS
      verifySignature [publicKeyOf otherKey, publicKeyOf testKey] comment "data" (minisig testKey True comment "data") `shouldBe` Right ()

    it "refuses a signed trusted comment for another file" $ do
      let signed = trustedCommentFor v123 Arm64MacOS
          expected = trustedCommentFor v123 X86_64Linux
      verifySignature [publicKeyOf testKey] expected "data" (minisig testKey True signed "data")
        `shouldBe` Left (TrustedCommentMismatch expected signed)

    it "refuses a signed trusted comment for another version" $ do
      let signed = trustedCommentFor (Version 1 2 2) X86_64Linux
          expected = trustedCommentFor v123 X86_64Linux
      verifySignature [publicKeyOf testKey] expected "data" (minisig testKey True signed "data")
        `shouldBe` Left (TrustedCommentMismatch expected signed)

    it "refuses a signature by a key with a trusted key's ID" $ do
      let TestKey _ sk = otherKey
          TestKey keyId _ = testKey
          comment = trustedCommentFor v123 X86_64Linux
      verifySignature [publicKeyOf testKey] comment "data" (minisig (TestKey keyId sk) True comment "data") `shouldBe` Left FileSignatureInvalid

    it "refuses an unknown algorithm" $ do
      let comment = trustedCommentFor v123 X86_64Linux
          sigLines = BC.lines (minisig testKey True comment "data")
          retag l = convertToBase Base64 ("Xx" <> ByteString.drop 2 (either (const "") id (decode l)))
          decode :: ByteString -> Either String ByteString
          decode = convertFromBase Base64
      case sigLines of
        [u, s, t, g] -> verifySignature [publicKeyOf testKey] comment "data" (BC.unlines [u, retag s, t, g]) `shouldBe` Left (UnknownAlgorithm "Xx")
        _ -> expectationFailure "expected four lines"

    it "refuses a file that isn't a minisign signature" $ do
      let comment = trustedCommentFor v123 X86_64Linux
      verifySignature [publicKeyOf testKey] comment "data" "" `shouldSatisfy` isMalformed
      verifySignature [publicKeyOf testKey] comment "data" "untrusted comment: x\n!!!\ntrusted comment: y\nzz\n" `shouldSatisfy` isMalformed
      verifySignature [publicKeyOf testKey] comment "data" "untrusted comment: x\nRWQ=\ntrusted comment: y\nzz\n" `shouldSatisfy` isMalformed

    it "accepts Windows line endings" $ do
      let comment = trustedCommentFor v123 X86_64Linux
          crlf = BC.concat [l <> "\r\n" | l <- BC.lines (minisig testKey True comment "data")]
      verifySignature [publicKeyOf testKey] comment "data" crlf `shouldBe` Right ()

  describe "checkSha256" $ do
    it "accepts a matching .sha256 file as shasum writes it" $
      checkSha256 "abc" (Text.encodeUtf8 (Text.toUpper (sha256Hex "abc")) <> "  file.tar.gz\n") `shouldBe` Right ()
    it "returns both digests when they differ" $
      checkSha256 "abc" "0000  file\n" `shouldBe` Left ("0000", sha256Hex "abc")

  describe "downloadCommand" $ do
    it "runs curl with HTTPS or file URLs only, TLS 1.2, and the time limit" $
      downloadCommand (Curl "/usr/bin/curl") (Just 5) "https://x/y" "/tmp/y"
        `shouldBe` ("/usr/bin/curl", ["--proto", "=https,file", "--tlsv1.2", "-fsSL", "--max-time", "5", "-o", "/tmp/y", "--", "https://x/y"])
    it "runs curl without a limit when there is none" $
      snd (downloadCommand (Curl "curl") Nothing "https://x/y" "/tmp/y") `shouldNotContain` ["--max-time"]
    it "falls back to wget" $
      downloadCommand (Wget "/usr/bin/wget") (Just 5) "https://x/y" "/tmp/y"
        `shouldBe` ("/usr/bin/wget", ["-nv", "--timeout=5", "--tries=1", "-O", "/tmp/y", "--", "https://x/y"])

  describe "release URLs" $ do
    let s = Settings {settingsReleasesUrl = defaultReleasesUrl, settingsKeys = [], settingsTimeLimit = Nothing}
    it "finds release.json under latest/download" $
      releaseJsonUrl s `shouldBe` "https://github.com/gxmas/pantry/releases/latest/download/release.json"
    it "finds the file for a version and platform" $
      releaseFileUrl s (Version 0 9 0) Arm64MacOS `shouldBe` "https://github.com/gxmas/pantry/releases/download/v0.9.0/pantry-0.9.0-arm64-macos.tar.gz"

  describe "against file:// releases" $ do
    it "finds the latest complete version" $
      withScratch $ \root -> do
        s <- makeRelease root
        latestVersion s `shouldReturn` Right (Just v123)

    it "says there is no complete release when release.json is missing" $
      withScratch $ \root -> do
        s <- makeRelease root
        removeFile (root </> "releases" </> "latest" </> "download" </> "release.json")
        latestVersion s `shouldReturn` Right Nothing

    it "refuses a release.json without a version" $
      withScratch $ \root -> do
        s <- makeRelease root
        writeFile (root </> "releases" </> "latest" </> "download" </> "release.json") "{\"version\": \"soon\"}"
        r <- latestVersion s
        r `shouldSatisfy` \case Left (BadReleaseJson _) -> True; _ -> False

    it "downloads, checks, and unpacks the file for this platform" $
      withScratch $ \root -> do
        s <- makeRelease root
        r <- downloadRelease s v123 X86_64Linux (root </> "work")
        r `shouldBe` Right (root </> "work" </> "pantry-1.2.3-x86_64-linux.tar.gz")
        case r of
          Left _ -> pure ()
          Right archive -> do
            u <- unpackRelease v123 X86_64Linux archive (root </> "unpacked")
            u `shouldBe` Right (root </> "unpacked" </> "pantry-1.2.3-x86_64-linux" </> "pantry")
            doesFileExist (root </> "unpacked" </> "pantry-1.2.3-x86_64-linux" </> "pantry") `shouldReturn` True

    it "says when the platform's file is missing" $
      withScratch $ \root -> do
        s <- makeRelease root
        r <- downloadRelease s v123 Arm64MacOS (root </> "work")
        r `shouldBe` Left (DownloadNotFound (releaseFileUrl s v123 Arm64MacOS))

    it "refuses a file whose SHA-256 doesn't match" $
      withScratch $ \root -> do
        s <- makeRelease root
        ByteString.writeFile (releaseFile root <> ".sha256") (Text.encodeUtf8 (sha256Hex "other") <> "  x\n")
        actual <- sha256Hex <$> ByteString.readFile (releaseFile root)
        r <- downloadRelease s v123 X86_64Linux (root </> "work")
        r `shouldBe` Left (ChecksumMismatch "pantry-1.2.3-x86_64-linux.tar.gz" (sha256Hex "other") actual)

    it "refuses a file signed by an unknown key" $
      withScratch $ \root -> do
        s <- makeRelease root
        r <- downloadRelease s {settingsKeys = [publicKeyOf otherKey]} v123 X86_64Linux (root </> "work")
        r `shouldSatisfy` \case Left (BadSignature _ (UnknownKey _)) -> True; _ -> False

    it "refuses a release without a signature" $
      withScratch $ \root -> do
        s <- makeRelease root
        removeFile (releaseFile root <> ".minisig")
        r <- downloadRelease s v123 X86_64Linux (root </> "work")
        r `shouldSatisfy` \case Left (DownloadNotFound _) -> True; _ -> False

    it "says when the archive lacks the binary" $
      withScratch $ \root -> do
        _ <- makeRelease root
        u <- unpackRelease (Version 1 2 4) X86_64Linux (releaseFile root) (root </> "unpacked")
        u `shouldSatisfy` \case Left (UnpackFailed _) -> True; _ -> False
  where
    isMalformed = \case Left (MalformedSignature _) -> True; _ -> False
