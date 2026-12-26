-- | Tests for @scripts/install.sh@, written from docs/install-script.md
-- before the script existed.
--
-- Each test builds a sandbox in a fresh scratch directory: a fake @HOME@, a
-- directory of fake @uname@, @sw_vers@ and @sysctl@ programs, a directory of
-- symlinks to the real tools the script may use, and a release laid out as
-- @release/vVERSION/FILE@ that @PANTRY_DOWNLOAD_URL@ points at with a
-- @file://@ URL. The script runs with exactly that environment, so the real
-- @HOME@, @~/.local/bin@ and shell startup files are never touched.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.InstallScriptSpec (spec) where

import Control.Exception (bracket, finally)
import Control.Monad (forM_, unless, void)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as ByteString
import Data.ByteString.Char8 qualified as BC
import Data.List (isInfixOf, isPrefixOf, isSuffixOf)
import Data.Maybe (fromMaybe, isJust)
import Numeric (showHex)
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , createFileLink
  , doesDirectoryExist
  , doesFileExist
  , emptyPermissions
  , findExecutable
  , getCurrentDirectory
  , getPermissions
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  , setOwnerExecutable
  , setPermissions
  , readable
  , searchable
  , writable
  , executable
  )
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (proc, readCreateProcessWithExitCode, readProcess, CreateProcess (..))
import Test.Hspec

-- ---------------------------------------------------------------------
-- Sandbox

data Sandbox = Sandbox
  { sbRoot :: FilePath
  , sbScript :: FilePath
  -- ^ The repository copy of the script, absolute.
  }

withSandbox :: (Sandbox -> IO a) -> IO a
withSandbox action = do
  cwd <- getCurrentDirectory
  bracket
    ( do
        scratch <- getTemporaryDirectory
        (file, h) <- openTempFile scratch "pantry-install"
        hClose h
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly
    ( \root -> do
        forM_ ["home", "work", "tmp", "release", "other"] $ \d ->
          createDirectoryIfMissing True (root </> d)
        action Sandbox {sbRoot = root, sbScript = cwd </> "scripts" </> "install.sh"}
    )

home, releaseDir, otherDir :: Sandbox -> FilePath
home sb = sbRoot sb </> "home"
releaseDir sb = sbRoot sb </> "release"
otherDir sb = sbRoot sb </> "other"

downloadUrl :: Sandbox -> String
downloadUrl sb = "file://" ++ releaseDir sb

-- | The install folder when @PANTRY_INSTALL_DIR@ isn't set.
defaultDir :: Sandbox -> FilePath
defaultDir sb = home sb </> ".local" </> "bin"

-- ---------------------------------------------------------------------
-- Configuration of a run

data Cfg = Cfg
  { cOs :: String
  , cArch :: String
  , cMacVersion :: String
  , cSysctl :: Maybe String
  -- ^ What @sysctl -n hw.optional.arm64@ prints; 'Nothing' makes it fail.
  , cShell :: String
  , cVersion :: Maybe String
  , cInstallDir :: Maybe FilePath
  , cPathBefore :: [FilePath]
  , cPathAfter :: [FilePath]
  , cExclude :: [String]
  , cInclude :: [String]
  , cScript :: Maybe FilePath
  }

linuxCfg :: Cfg
linuxCfg =
  Cfg
    { cOs = "Linux"
    , cArch = "x86_64"
    , cMacVersion = "15.1"
    , cSysctl = Nothing
    , cShell = "/bin/zsh"
    , cVersion = Just "0.5.0"
    , cInstallDir = Nothing
    , cPathBefore = []
    , cPathAfter = []
    , cExclude = []
    , cInclude = []
    , cScript = Nothing
    }

macCfg :: String -> String -> Maybe String -> Cfg
macCfg arch ver sysctl = linuxCfg {cOs = "Darwin", cArch = arch, cMacVersion = ver, cSysctl = sysctl}

data Res = Res {rOut :: String, rErr :: String, rCode :: Int}

outLines, errLines :: Res -> [String]
outLines = lines . rOut
errLines = lines . rErr

-- | Real tools the script may use. @curl@, @git@, @sha256sum@ and
-- @shasum@ are in the list so tests can leave them out; @wget@ is opt-in.
baseTools :: [String]
baseTools =
  [ "sh", "mkdir", "mv", "cp", "chmod", "cat", "tar", "gzip", "gunzip", "rm", "mktemp"
  , "dirname", "basename", "sed", "tr", "cut", "head", "tail", "awk", "grep", "egrep"
  , "ls", "printf", "echo", "test", "[", "ln", "touch", "id", "expr", "sort", "wc"
  , "readlink", "pwd", "date", "uniq", "find", "xargs", "od", "stat", "install", "rmdir"
  , "sleep", "env", "true", "false", "cmp", "diff", "realpath", "git", "curl"
  , "sha256sum", "shasum"
  ]

-- | A directory of symlinks to the real tools the run may use.
makeTools :: Sandbox -> Cfg -> IO FilePath
makeTools sb cfg = do
  let dir = sbRoot sb </> "tools"
  createDirectoryIfMissing True dir
  let wanted = [t | t <- baseTools ++ cInclude cfg, t `notElem` cExclude cfg]
  forM_ wanted $ \t -> do
    found <- findExecutable t
    forM_ found $ \p -> createFileLink p (dir </> t)
  pure dir

-- | The fake @uname@, @sw_vers@ and @sysctl@.
makeFakes :: Sandbox -> Cfg -> IO FilePath
makeFakes sb cfg = do
  let dir = sbRoot sb </> "fakebin"
  createDirectoryIfMissing True dir
  let stub name body = do
        writeFile (dir </> name) ("#!/bin/sh\n" ++ body)
        setExec (dir </> name)
  stub "uname" $
    "case \"$1\" in\n  -s) echo '" ++ cOs cfg ++ "';;\n  -m) echo '" ++ cArch cfg
      ++ "';;\n  *) echo '" ++ cOs cfg ++ "';;\nesac\n"
  stub "sw_vers" $ "echo '" ++ cMacVersion cfg ++ "'\n"
  stub "sysctl" $ case cSysctl cfg of
    Just v -> "echo '" ++ v ++ "'\n"
    Nothing -> "exit 1\n"
  pure dir

setExec :: FilePath -> IO ()
setExec p = do
  perms <- getPermissions p
  setPermissions p (setOwnerExecutable True perms)

-- | Runs the script (the repository copy unless 'cScript' says otherwise).
runInstall :: Sandbox -> Cfg -> IO Res
runInstall sb cfg = do
  fakes <- makeFakes sb cfg
  tools <- makeTools sb cfg
  sh <- fromMaybe "/bin/sh" <$> findExecutable "sh"
  let path = concatMap (++ ":") (cPathBefore cfg ++ [fakes, tools]) ++ concatMap (++ ":") (cPathAfter cfg)
      env =
        [ ("HOME", home sb)
        , ("SHELL", cShell cfg)
        , ("PATH", path)
        , ("TMPDIR", sbRoot sb </> "tmp")
        , ("PANTRY_DOWNLOAD_URL", downloadUrl sb)
        ]
          ++ [("PANTRY_VERSION", v) | Just v <- [cVersion cfg]]
          ++ [("PANTRY_INSTALL_DIR", d) | Just d <- [cInstallDir cfg]]
      script = fromMaybe (sbScript sb) (cScript cfg)
  (code, out, err) <-
    readCreateProcessWithExitCode
      (proc sh [script]) {env = Just env, cwd = Just (sbRoot sb </> "work")}
      ""
  pure Res {rOut = out, rErr = err, rCode = case code of ExitSuccess -> 0; ExitFailure n -> n}

-- ---------------------------------------------------------------------
-- Releases

hex :: ByteString.ByteString -> String
hex = concatMap (\w -> let s = showHex w "" in if length s < 2 then '0' : s else s) . ByteString.unpack

tarName :: String -> String -> String
tarName ver plat = "pantry-" ++ ver ++ "-" ++ plat ++ ".tar.gz"

-- | The folder at the top of a release tarball, as release.yml packs it:
-- @pantry-VERSION-PLATFORM/@ with @pantry@, @LICENSE@, and @README.md@.
topFolder :: String -> String -> FilePath
topFolder ver plat = "pantry-" ++ ver ++ "-" ++ plat

-- | Packs a tarball the way release.yml does, around this @pantry@ script.
packRelease :: FilePath -> FilePath -> String -> String -> String -> IO ()
packRelease build out ver plat script = do
  let top = build </> topFolder ver plat
  createDirectoryIfMissing True top
  writeFile (top </> "pantry") script
  setExec (top </> "pantry")
  writeFile (top </> "LICENSE") "MIT\n"
  writeFile (top </> "README.md") "# Pantry\n"
  void $ readProcess "tar" ["-czf", out, "-C", build, topFolder ver plat] ""

-- | Publishes the tarball and a matching checksum of a release.
publish :: Sandbox -> String -> String -> IO ()
publish sb ver plat = publishWith sb ver plat Nothing

-- | Publishes a release whose checksum file holds this hash instead.
publishBadSum :: Sandbox -> String -> String -> IO ()
publishBadSum sb ver plat = publishWith sb ver plat (Just (replicate 64 '0'))

publishWith :: Sandbox -> String -> String -> Maybe String -> IO ()
publishWith sb ver plat sumOverride = do
  let build = sbRoot sb </> ("build-" ++ ver ++ "-" ++ plat)
      rel = releaseDir sb </> ("v" ++ ver)
      file = tarName ver plat
  createDirectoryIfMissing True rel
  packRelease build (rel </> file) ver plat ("#!/bin/sh\necho " ++ ver ++ "\n")
  bytes <- ByteString.readFile (rel </> file)
  let checksum = fromMaybe (hex (SHA256.hash bytes)) sumOverride
  BC.writeFile (rel </> (file ++ ".sha256")) (BC.pack (checksum ++ "  " ++ file ++ "\n"))

-- | A fake @pantry@ that prints this version, in the folder.
fakePantry :: FilePath -> String -> IO ()
fakePantry dir ver = do
  createDirectoryIfMissing True dir
  writeFile (dir </> "pantry") ("#!/bin/sh\necho " ++ ver ++ "\n")
  setExec (dir </> "pantry")

installedAt :: FilePath -> IO String
installedAt dir = readProcess (dir </> "pantry") ["--version"] ""

-- ---------------------------------------------------------------------
-- Assertions

succeeds :: Res -> Expectation
succeeds result = (rCode result, rErr result `seq` ()) `shouldBe` (0, ())

-- | The run failed with exit 1 and exactly this one line on stderr.
failsWith :: String -> Res -> Expectation
failsWith msg result = do
  errLines result `shouldBe` [msg]
  rCode result `shouldBe` 1

-- | A fully clean install: nothing on stderr when the folder is on PATH and
-- git is there.
cleanCfg :: Sandbox -> Cfg
cleanCfg sb = linuxCfg {cPathAfter = [defaultDir sb]}

skipIfRoot :: IO () -> IO ()
skipIfRoot act = do
  uid <- readProcess "id" ["-u"] ""
  if takeWhile (/= '\n') uid == "0" then pendingWith "running as root; permissions aren't enforced" else act

spec :: Spec
spec = around withSandbox $ do
  describe "platforms" $ do
    let table =
          [ ("Linux x86_64", linuxCfg, "x86_64-linux")
          , ("macOS 15.1 on Apple silicon", macCfg "arm64" "15.1" (Just "1"), "arm64-macos")
          , ("macOS 15.1 on Intel, sysctl fails", macCfg "x86_64" "15.1" Nothing, "x86_64-macos")
          , ("macOS 15.1 on Intel, sysctl prints 0", macCfg "x86_64" "15.1" (Just "0"), "x86_64-macos")
          , ("macOS 15.0 (lowest allowed)", macCfg "arm64" "15.0" (Just "1"), "arm64-macos")
          , ("macOS 26.0 (two digits sort above 15)", macCfg "arm64" "26.0" (Just "1"), "arm64-macos")
          , ("macOS 15.1 Rosetta (uname -m x86_64, sysctl 1)", macCfg "x86_64" "15.1" (Just "1"), "arm64-macos")
          ]
    forM_ table $ \(name, cfg, plat) ->
      it ("picks " ++ plat ++ " on " ++ name) $ \sb -> do
        -- Only the right file exists, so a wrong pick fails to download.
        publish sb "0.5.0" plat
        result <- runInstall sb cfg
        succeeds result
        take 1 (outLines result) `shouldBe` ["downloading pantry 0.5.0 for " ++ plat]
        doesFileExist (defaultDir sb </> "pantry") `shouldReturn` True

    it "installs the binary of the platform it picked, not another" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      publish sb "0.5.0" "arm64-macos"
      -- Distinguish the tarballs by replacing the macOS one's content.
      let rel = releaseDir sb </> "v0.5.0"
      packRelease (sbRoot sb </> "build-mac") (rel </> tarName "0.5.0" "arm64-macos") "0.5.0" "arm64-macos" "#!/bin/sh\necho mac\n"
      bytes <- ByteString.readFile (rel </> tarName "0.5.0" "arm64-macos")
      BC.writeFile (rel </> (tarName "0.5.0" "arm64-macos" ++ ".sha256"))
        (BC.pack (hex (SHA256.hash bytes) ++ "  " ++ tarName "0.5.0" "arm64-macos" ++ "\n"))
      result <- runInstall sb (macCfg "x86_64" "15.1" (Just "1"))
      succeeds result
      installedAt (defaultDir sb) `shouldReturn` "mac\n"

    it "has no binary for Linux on aarch64" $ \sb -> do
      result <- runInstall sb linuxCfg {cArch = "aarch64"}
      failsWith "error: no pantry binary for Linux on aarch64. Build it from source: https://github.com/gxmas/pantry#development" result
      doesDirectoryExist (defaultDir sb) `shouldReturn` False

    it "has no binary for FreeBSD" $ \sb -> do
      result <- runInstall sb linuxCfg {cOs = "FreeBSD", cArch = "amd64"}
      failsWith "error: no pantry binary for FreeBSD on amd64. Build it from source: https://github.com/gxmas/pantry#development" result

    forM_ [("14.6", "14.6"), ("14.0", "14.0"), ("10.15.7", "10.15.7"), ("9.9", "9.9")] $ \(v, shown) ->
      it ("rejects macOS " ++ v) $ \sb -> do
        publish sb "0.5.0" "arm64-macos"
        result <- runInstall sb (macCfg "arm64" v (Just "1"))
        failsWith ("error: pantry needs macOS 15 or later; this is macOS " ++ shown) result
        doesDirectoryExist (defaultDir sb) `shouldReturn` False

  describe "version" $ do
    it "defaults to the version written in the script" $ \sb -> do
      publish sb "0.7.1" "x86_64-linux"
      src <- readFile (sbScript sb)
      let rewritten = unlines [if l == "PANTRY_RELEASE_VERSION=\"\"" then "PANTRY_RELEASE_VERSION=\"0.7.1\"" else l | l <- lines src]
          copy = sbRoot sb </> "install-release.sh"
      length rewritten `seq` writeFile copy rewritten
      result <- runInstall sb linuxCfg {cVersion = Nothing, cScript = Just copy}
      succeeds result
      take 1 (outLines result) `shouldBe` ["downloading pantry 0.7.1 for x86_64-linux"]
      installedAt (defaultDir sb) `shouldReturn` "0.7.1\n"

    it "lets PANTRY_VERSION override the version in the script" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      src <- readFile (sbScript sb)
      let rewritten = unlines [if l == "PANTRY_RELEASE_VERSION=\"\"" then "PANTRY_RELEASE_VERSION=\"0.7.1\"" else l | l <- lines src]
          copy = sbRoot sb </> "install-release.sh"
      length rewritten `seq` writeFile copy rewritten
      result <- runInstall sb linuxCfg {cVersion = Just "0.5.0", cScript = Just copy}
      succeeds result
      installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

    it "installs PANTRY_VERSION without a leading v" $ \sb -> do
      publish sb "0.4.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cVersion = Just "0.4.0"}
      succeeds result
      take 1 (outLines result) `shouldBe` ["downloading pantry 0.4.0 for x86_64-linux"]

    it "accepts PANTRY_VERSION with a leading v and names the version without it" $ \sb -> do
      publish sb "0.4.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cVersion = Just "v0.4.0"}
      succeeds result
      take 1 (outLines result) `shouldBe` ["downloading pantry 0.4.0 for x86_64-linux"]
      outLines result `shouldContain` ["installed pantry 0.4.0 in " ++ defaultDir sb </> "pantry"]

    it "errors in the repository copy when PANTRY_VERSION is not set" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cVersion = Nothing}
      failsWith "error: set PANTRY_VERSION, such as PANTRY_VERSION=0.5.0; this copy of install.sh isn't from a release" result
      doesDirectoryExist (defaultDir sb) `shouldReturn` False

  describe "install folder" $ do
    it "uses PANTRY_INSTALL_DIR" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      let dir = sbRoot sb </> "custom"
      createDirectory dir
      result <- runInstall sb linuxCfg {cInstallDir = Just dir, cPathAfter = [dir]}
      succeeds result
      outLines result `shouldBe` ["downloading pantry 0.5.0 for x86_64-linux", "installed pantry 0.5.0 in " ++ dir </> "pantry"]
      installedAt dir `shouldReturn` "0.5.0\n"
      doesFileExist (defaultDir sb </> "pantry") `shouldReturn` False

    it "creates a missing PANTRY_INSTALL_DIR, parents included" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      let dir = sbRoot sb </> "a" </> "b" </> "c"
      result <- runInstall sb linuxCfg {cInstallDir = Just dir, cPathAfter = [dir]}
      succeeds result
      installedAt dir `shouldReturn` "0.5.0\n"

    it "defaults to $HOME/.local/bin, created when missing, with HOME expanded in the message" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb)
      succeeds result
      outLines result `shouldBe` ["downloading pantry 0.5.0 for x86_64-linux", "installed pantry 0.5.0 in " ++ home sb ++ "/.local/bin/pantry"]
      installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

    it "leaves an executable pantry that runs" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb)
      succeeds result
      perms <- getPermissions (defaultDir sb </> "pantry")
      executable perms `shouldBe` True
      installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

    it "installs only pantry, nothing else in the folder" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb)
      succeeds result
      ls <- readProcess "ls" ["-A", defaultDir sb] ""
      lines ls `shouldBe` ["pantry"]

  describe "result line" $ do
    it "prints a fresh install with exactly two stdout lines and nothing on stderr" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb)
      rCode result `shouldBe` 0
      outLines result `shouldBe` ["downloading pantry 0.5.0 for x86_64-linux", "installed pantry 0.5.0 in " ++ defaultDir sb </> "pantry"]
      rErr result `shouldBe` ""

    it "prints replaced OLD with NEW when pantry was already there" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      fakePantry (defaultDir sb) "0.4.0"
      result <- runInstall sb (cleanCfg sb)
      rCode result `shouldBe` 0
      outLines result `shouldBe` ["downloading pantry 0.5.0 for x86_64-linux", "replaced pantry 0.4.0 with 0.5.0 in " ++ defaultDir sb </> "pantry"]
      rErr result `shouldBe` ""
      installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

  describe "download and checksum" $ do
    it "errors with the URL when the release doesn't exist, and leaves the old pantry" $ \sb -> do
      fakePantry (defaultDir sb) "0.4.0"
      result <- runInstall sb linuxCfg
      let url = downloadUrl sb ++ "/v0.5.0/" ++ tarName "0.5.0" "x86_64-linux"
      failsWith ("error: couldn't download " ++ url ++ ". A new release's macOS files can take an hour to appear. See https://github.com/gxmas/pantry/releases for the versions") result
      installedAt (defaultDir sb) `shouldReturn` "0.4.0\n"
      rOut result `shouldSatisfy` (not . ("installed" `isInfixOf`))

    it "errors with the .sha256 URL when only the checksum file is missing" $ \sb -> do
      -- SPEC GAP: the order of the two downloads isn't specified; the
      -- missing file is the only one that can fail, so the URL is certain.
      publish sb "0.5.0" "x86_64-linux"
      removeFile (releaseDir sb </> "v0.5.0" </> (tarName "0.5.0" "x86_64-linux" ++ ".sha256"))
      result <- runInstall sb linuxCfg
      let url = downloadUrl sb ++ "/v0.5.0/" ++ tarName "0.5.0" "x86_64-linux" ++ ".sha256"
      failsWith ("error: couldn't download " ++ url ++ ". A new release's macOS files can take an hour to appear. See https://github.com/gxmas/pantry/releases for the versions") result
      doesFileExist (defaultDir sb </> "pantry") `shouldReturn` False

    it "errors on a checksum mismatch and leaves an existing pantry untouched" $ \sb -> do
      publishBadSum sb "0.5.0" "x86_64-linux"
      fakePantry (defaultDir sb) "0.4.0"
      old <- readFile (defaultDir sb </> "pantry")
      length old `seq` pure ()
      result <- runInstall sb linuxCfg
      rCode result `shouldBe` 1
      -- SPEC GAP: FILE could be a name or a path; accept either.
      case errLines result of
        [l] -> do
          l `shouldSatisfy` ("error: the SHA-256 of " `isPrefixOf`)
          l `shouldSatisfy` (tarName "0.5.0" "x86_64-linux" `isInfixOf`)
          l `shouldSatisfy` (("doesn't match " ) `isInfixOf`)
          l `shouldSatisfy` ((tarName "0.5.0" "x86_64-linux" ++ ".sha256") `isSuffixOf`)
        other -> expectationFailure ("expected one stderr line, got " ++ show other)
      new <- readFile (defaultDir sb </> "pantry")
      new `shouldBe` old
      rOut result `shouldSatisfy` (not . ("installed" `isInfixOf`))

    it "installs nothing on a checksum mismatch in a fresh folder" $ \sb -> do
      publishBadSum sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg
      rCode result `shouldBe` 1
      take 1 (errLines result) `shouldSatisfy` all ("error: the SHA-256 of " `isPrefixOf`)
      errLines result `shouldSatisfy` (not . null)
      take 1 (errLines result) `shouldNotBe` ["error: install.sh: not implemented"]
      doesFileExist (defaultDir sb </> "pantry") `shouldReturn` False

    it "detects a tarball changed after its checksum was published" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      let tarball = releaseDir sb </> "v0.5.0" </> tarName "0.5.0" "x86_64-linux"
      bytes <- ByteString.readFile tarball
      ByteString.writeFile tarball (bytes <> BC.pack "x")
      result <- runInstall sb linuxCfg
      rCode result `shouldBe` 1
      take 1 (errLines result) `shouldSatisfy` all ("error: the SHA-256 of " `isPrefixOf`)
      doesFileExist (defaultDir sb </> "pantry") `shouldReturn` False

  describe "PATH notes (stderr, after the result)" $ do
    let pathLine dir = "  export PATH=\"" ++ dir ++ ":$PATH\""
    it "tells zsh users to edit .zshrc" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cShell = "/bin/zsh"}
      succeeds result
      let d = defaultDir sb
      errLines result `shouldContain` ["note: " ++ d ++ " isn't on your PATH. Add this line to " ++ home sb ++ "/.zshrc:", pathLine d]
      outLines result `shouldSatisfy` (not . any ("note:" `isPrefixOf`))

    it "tells bash users to edit .bashrc" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cShell = "/usr/bin/bash"}
      succeeds result
      let d = defaultDir sb
      errLines result `shouldContain` ["note: " ++ d ++ " isn't on your PATH. Add this line to " ++ home sb ++ "/.bashrc:", pathLine d]

    it "tells fish users to run fish_add_path in config.fish" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cShell = "/usr/local/bin/fish"}
      succeeds result
      let d = defaultDir sb
      errLines result `shouldContain` ["note: " ++ d ++ " isn't on your PATH. Add this line to " ++ home sb ++ "/.config/fish/config.fish:", "  fish_add_path " ++ d]

    it "shows only the export line, naming no file, for an unknown shell" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cShell = "/bin/tcsh"}
      succeeds result
      let d = defaultDir sb
      -- SPEC GAP: the note's first line isn't given for this case; assume it
      -- starts as for the others and names no startup file.
      errLines result `shouldContain` [pathLine d]
      rErr result `shouldSatisfy` (("note: " ++ d ++ " isn't on your PATH.") `isInfixOf`)
      forM_ [".zshrc", ".bashrc", "config.fish", ".profile"] $ \f ->
        rErr result `shouldSatisfy` (not . (f `isInfixOf`))

    it "treats an unset-like empty SHELL as an unknown shell" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cShell = ""}
      succeeds result
      errLines result `shouldContain` [pathLine (defaultDir sb)]

    it "uses the install folder in the note when PANTRY_INSTALL_DIR is set" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      let dir = sbRoot sb </> "custom bin"
      result <- runInstall sb linuxCfg {cInstallDir = Just dir}
      succeeds result
      errLines result `shouldContain` [pathLine dir]

    it "prints no PATH note when the folder is on PATH" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb)
      succeeds result
      rErr result `shouldSatisfy` (not . ("isn't on your PATH" `isInfixOf`))

    it "prints the notes after the result" $ \sb -> do
      -- Streams are separate, so only check each is on the right one.
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg
      succeeds result
      rOut result `shouldSatisfy` ("installed pantry" `isInfixOf`)
      rOut result `shouldSatisfy` (not . ("note:" `isInfixOf`))
      rErr result `shouldSatisfy` ("note:" `isPrefixOf`)

  describe "other pantry on PATH" $ do
    it "warns when another pantry comes first" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      fakePantry (otherDir sb) "0.1.0"
      result <- runInstall sb linuxCfg {cPathBefore = [otherDir sb], cPathAfter = [defaultDir sb]}
      succeeds result
      errLines result `shouldBe` ["warning: your PATH runs " ++ otherDir sb </> "pantry" ++ ", not " ++ defaultDir sb </> "pantry"]
      rOut result `shouldSatisfy` ("installed pantry 0.5.0" `isInfixOf`)

    it "warns and also gives the PATH note when the folder isn't on PATH" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      fakePantry (otherDir sb) "0.1.0"
      result <- runInstall sb linuxCfg {cPathBefore = [otherDir sb]}
      succeeds result
      errLines result `shouldContain` ["warning: your PATH runs " ++ otherDir sb </> "pantry" ++ ", not " ++ defaultDir sb </> "pantry"]
      rErr result `shouldSatisfy` ("isn't on your PATH" `isInfixOf`)

    it "doesn't warn when the installed pantry comes first" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      fakePantry (otherDir sb) "0.1.0"
      result <- runInstall sb linuxCfg {cPathBefore = [defaultDir sb], cPathAfter = [otherDir sb]}
      succeeds result
      rErr result `shouldBe` ""

    it "doesn't warn when no other pantry exists" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb)
      succeeds result
      rErr result `shouldSatisfy` (not . ("warning:" `isInfixOf`))

  describe "git" $ do
    it "notes that pantry needs git when git isn't installed, and still succeeds" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb) {cExclude = ["git"]}
      succeeds result
      errLines result `shouldBe` ["note: pantry needs git to fetch catalogs"]
      installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

    it "doesn't mention git when it's installed" $ \sb -> do
      git <- findExecutable "git"
      unless (isJust git) $ pendingWith "git isn't installed on this machine"
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb)
      succeeds result
      rErr result `shouldSatisfy` (not . ("git" `isInfixOf`))

  describe "missing tools" $ do
    it "needs curl or wget" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cExclude = ["curl", "wget"]}
      failsWith "error: install.sh needs curl or wget" result
      doesDirectoryExist (defaultDir sb) `shouldReturn` False

    it "needs sha256sum or shasum" $ \sb -> do
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cExclude = ["sha256sum", "shasum"]}
      failsWith "error: install.sh needs sha256sum or shasum" result
      doesDirectoryExist (defaultDir sb) `shouldReturn` False

    it "falls back to shasum when sha256sum is missing" $ \sb -> do
      found <- findExecutable "shasum"
      unless (isJust found) $ pendingWith "shasum isn't installed on this machine"
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb) {cExclude = ["sha256sum"]}
      succeeds result
      installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

    it "uses sha256sum when shasum is missing" $ \sb -> do
      found <- findExecutable "sha256sum"
      unless (isJust found) $ pendingWith "sha256sum isn't installed on this machine"
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb) {cExclude = ["shasum"]}
      succeeds result
      installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

    it "catches a checksum mismatch with shasum alone" $ \sb -> do
      found <- findExecutable "shasum"
      unless (isJust found) $ pendingWith "shasum isn't installed on this machine"
      publishBadSum sb "0.5.0" "x86_64-linux"
      result <- runInstall sb linuxCfg {cExclude = ["sha256sum"]}
      rCode result `shouldBe` 1
      take 1 (errLines result) `shouldSatisfy` all ("error: the SHA-256 of " `isPrefixOf`)

    it "downloads with wget when curl is missing" $ \sb -> do
      found <- findExecutable "wget"
      unless (isJust found) $ pendingWith "wget isn't installed on this machine"
      publish sb "0.5.0" "x86_64-linux"
      result <- runInstall sb (cleanCfg sb) {cExclude = ["curl"], cInclude = ["wget"]}
      if "couldn't download" `isInfixOf` rErr result
        then pendingWith "this wget doesn't support file:// URLs"
        else do
          succeeds result
          installedAt (defaultDir sb) `shouldReturn` "0.5.0\n"

  describe "unwritable install folder" $ do
    it "errors when the folder isn't writable, and leaves the old pantry" $ \sb -> do
      skipIfRoot $ do
        publish sb "0.5.0" "x86_64-linux"
        let dir = sbRoot sb </> "ro"
        fakePantry dir "0.4.0"
        lock dir
        result <- runInstall sb linuxCfg {cInstallDir = Just dir} `finally` unlock dir
        failsWith ("error: can't write to " ++ dir) result
        installedAt dir `shouldReturn` "0.4.0\n"

    it "errors when the folder can't be created" $ \sb -> do
      skipIfRoot $ do
        publish sb "0.5.0" "x86_64-linux"
        let parent = sbRoot sb </> "ro-parent"
            dir = parent </> "bin"
        createDirectory parent
        lock parent
        result <- runInstall sb linuxCfg {cInstallDir = Just dir} `finally` unlock parent
        failsWith ("error: can't write to " ++ dir) result
        doesDirectoryExist dir `shouldReturn` False
  where
    lock d = setPermissions d emptyPermissions {readable = True, searchable = True}
    unlock d = setPermissions d emptyPermissions {readable = True, searchable = True, writable = True}
