-- | Tests for "Pantry.UpdateNotice".
--
-- Releases are folders laid out like GitHub's, reached through @file://@
-- URLs, so no test uses the network or a terminal.
module Pantry.UpdateNoticeSpec (spec) where

import Control.Concurrent (threadDelay)
import Control.Exception (bracket, try)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Time (UTCTime (..), addUTCTime, fromGregorian, getCurrentTime)
import Pantry.SelfUpdate (InstallMethod (..), Settings (..), Version (..))
import Pantry.UpdateNotice
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.Exit (ExitCode (..), exitWith)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, h) <- openTempFile tmp "pantry-update-notice"
        hClose h
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly

noon :: UTCTime
noon = UTCTime (fromGregorian 2026 12 30) 43200

v090, v091 :: Version
v090 = Version 0 9 0
v091 = Version 0 9 1

-- Facts under which the notice shows: a fresh cache holding 0.9.1.
showing :: Facts
showing =
  Facts
    { factsCommandAllowed = True
    , factsInstallMethod = Standalone "/usr/local/bin"
    , factsCi = Nothing
    , factsNoNotifier = Nothing
    , factsStderrTerminal = True
    , factsNow = noon
    , factsCache = Just Cache {cacheCheckedAt = addUTCTime (-3600) noon, cacheVersion = Just v091}
    }

-- A release folder whose release.json names the version. Returns its
-- file:// URL.
writeRelease :: FilePath -> Text -> IO Text
writeRelease root v = do
  let base = root </> "releases"
  createDirectoryIfMissing True (base </> "latest" </> "download")
  writeFile (base </> "latest" </> "download" </> "release.json") ("{\"version\": \"" <> Text.unpack v <> "\"}\n")
  pure ("file://" <> Text.pack base)

inputsFor :: FilePath -> Text -> Inputs
inputsFor root url =
  Inputs
    { inputsCommandAllowed = True
    , inputsInstallMethod = Standalone "/usr/local/bin"
    , inputsCi = Nothing
    , inputsNoNotifier = Nothing
    , inputsStderrTerminal = True
    , inputsCachePath = root </> "cache" </> "pantry" </> "update-check.json"
    , inputsSettings = Settings {settingsReleasesUrl = url, settingsKeys = [], settingsTimeLimit = Just 5}
    , inputsCurrentVersion = v090
    , inputsWait = 5000000
    }

-- Runs the command with the notice and returns its result and the
-- notices printed.
runCapturing :: Inputs -> IO a -> IO (a, [Text])
runCapturing inputs command = do
  printed <- newIORef []
  a <- runWithNotice inputs (\t -> modifyIORef' printed (<> [t])) command
  (,) a <$> readIORef printed

spec :: Spec
spec = do
  describe "decide" $ do
    it "uses a cache under 24 hours old" $
      decide showing `shouldBe` UseCached (Just v091)

    it "uses a fresh cache that found no complete release" $
      decide showing {factsCache = Just Cache {cacheCheckedAt = noon, cacheVersion = Nothing}} `shouldBe` UseCached Nothing

    it "checks when the cache is 24 hours old or more" $
      decide showing {factsCache = Just Cache {cacheCheckedAt = addUTCTime (-86400) noon, cacheVersion = Just v091}} `shouldBe` Check

    it "checks when there is no cache" $
      decide showing {factsCache = Nothing} `shouldBe` Check

    it "checks when the cache is dated in the future" $
      decide showing {factsCache = Just Cache {cacheCheckedAt = addUTCTime 60 noon, cacheVersion = Just v091}} `shouldBe` Check

    it "skips for a command that doesn't allow the notice" $
      decide showing {factsCommandAllowed = False} `shouldBe` Skip

    it "skips for a copy built from source" $
      decide showing {factsInstallMethod = FromSource, factsCache = Nothing} `shouldBe` Skip

    it "doesn't skip for a Homebrew copy" $
      decide showing {factsInstallMethod = Homebrew} `shouldBe` UseCached (Just v091)

    it "skips when CI is set, even to nothing" $ do
      decide showing {factsCi = Just "true"} `shouldBe` Skip
      decide showing {factsCi = Just ""} `shouldBe` Skip

    it "skips when PANTRY_NO_UPDATE_NOTIFIER is set and not empty" $
      decide showing {factsNoNotifier = Just "1"} `shouldBe` Skip

    it "doesn't skip when PANTRY_NO_UPDATE_NOTIFIER is empty" $
      decide showing {factsNoNotifier = Just ""} `shouldBe` UseCached (Just v091)

    it "skips when standard error isn't a terminal" $
      decide showing {factsStderrTerminal = False, factsCache = Nothing} `shouldBe` Skip

  describe "noticeText" $ do
    it "points a standalone copy to pantry self update" $
      noticeText (Standalone "/usr/local/bin") v090 v091
        `shouldBe` Just "notice: pantry 0.9.1 is available (you have 0.9.0). Update with: pantry self update"

    it "points a Homebrew copy to brew upgrade" $
      noticeText Homebrew v090 v091
        `shouldBe` Just "notice: pantry 0.9.1 is available (you have 0.9.0). Update with: brew upgrade gxmas/pantry/pantry"

    it "says nothing to a copy built from source" $
      noticeText FromSource v090 v091 `shouldBe` Nothing

    it "says nothing when the latest release isn't newer" $ do
      noticeText Homebrew v091 v091 `shouldBe` Nothing
      noticeText Homebrew (Version 0 10 0) v091 `shouldBe` Nothing

  describe "the cache" $ do
    it "reads back what it wrote" $ withScratch $ \root -> do
      let path = root </> "a" </> "b" </> "update-check.json"
          c = Cache {cacheCheckedAt = noon, cacheVersion = Just v091}
      writeCache path c
      readCache path `shouldReturn` Just c
      writeCache path c {cacheVersion = Nothing}
      readCache path `shouldReturn` Just c {cacheVersion = Nothing}

    it "reads a missing or broken file as no cache" $ withScratch $ \root -> do
      readCache (root </> "missing.json") `shouldReturn` Nothing
      writeFile (root </> "broken.json") "{\"checked_at\": 3}"
      readCache (root </> "broken.json") `shouldReturn` Nothing

  describe "runWithNotice" $ do
    it "checks, writes the cache, and doesn't fetch again within 24 hours" $ withScratch $ \root -> do
      url <- writeRelease root "0.9.1"
      let inputs = inputsFor root url
      started <- getCurrentTime
      (a, printed) <- runCapturing inputs (pure (7 :: Int))
      a `shouldBe` 7
      printed `shouldBe` ["notice: pantry 0.9.1 is available (you have 0.9.0). Update with: pantry self update"]
      Just c <- readCache (inputsCachePath inputs)
      cacheVersion c `shouldBe` Just v091
      cacheCheckedAt c `shouldSatisfy` (>= started)
      -- A newer release now, but the cache is fresh: still 0.9.1.
      _ <- writeRelease root "0.9.2"
      (_, again) <- runCapturing inputs (pure ())
      again `shouldBe` printed
      readCache (inputsCachePath inputs) `shouldReturn` Just c

    it "prints the notice and rethrows the command's exit code" $ withScratch $ \root -> do
      url <- writeRelease root "0.9.1"
      printed <- newIORef []
      r <- try (runWithNotice (inputsFor root url) (\t -> modifyIORef' printed (<> [t])) (exitWith (ExitFailure 3) :: IO ()))
      r `shouldBe` Left (ExitFailure 3)
      readIORef printed `shouldReturn` ["notice: pantry 0.9.1 is available (you have 0.9.0). Update with: pantry self update"]

    it "prints nothing but caches the check when no release is complete" $ withScratch $ \root -> do
      let inputs = inputsFor root ("file://" <> Text.pack (root </> "nowhere"))
      (_, printed) <- runCapturing inputs (pure ())
      printed `shouldBe` []
      fmap cacheVersion <$> readCache (inputsCachePath inputs) `shouldReturn` Just Nothing

    it "prints nothing and writes no cache when release.json is broken" $ withScratch $ \root -> do
      url <- writeRelease root "soon"
      let inputs = inputsFor root url
      (_, printed) <- runCapturing inputs (pure ())
      printed `shouldBe` []
      doesFileExist (inputsCachePath inputs) `shouldReturn` False

    it "drops a check that doesn't finish in time" $ withScratch $ \root -> do
      url <- writeRelease root "0.9.1"
      let inputs = (inputsFor root url) {inputsWait = 0}
      -- A wait of 0 gives up at once, before the check finishes.
      (_, printed) <- runCapturing inputs (threadDelay 0)
      printed `shouldBe` []
      doesFileExist (inputsCachePath inputs) `shouldReturn` False

    it "does nothing when a skip condition holds" $ withScratch $ \root -> do
      url <- writeRelease root "0.9.1"
      let inputs = (inputsFor root url) {inputsStderrTerminal = False}
      (_, printed) <- runCapturing inputs (pure ())
      printed `shouldBe` []
      doesFileExist (inputsCachePath inputs) `shouldReturn` False
