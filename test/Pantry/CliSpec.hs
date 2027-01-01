module Pantry.CliSpec (spec) where

import Control.Exception (bracket, bracket_)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Options.Applicative
import Pantry.Catalog (Status (..))
import Pantry.Catalogs (Dirs (..), readState, updateCatalogs)
import Pantry.Cli (Command (..), SyncTerminal (..), noticeAllowed, parseArgs, parseInvocation, printable, syncCommand, versionString)
import Pantry.Color (ColorWhen (..), renderSpans, spansText)
import Pantry.SelfUpdate (Version (..))
import Pantry.Entries (Entry, Filter (..), ListFormat (..), Screen (..), loadEntries, matches, noFilter, renderListSpans)
import Pantry.HookFixtures (codexHooksJson, cmdGroup, editGroups, guardCatalog)
import Pantry.Install (Env, hexHash, installedCatalog, installedEntry, readInstalls)
import Pantry.InstallFixtures
import Pantry.ManifestState (Managed (..), readManaged)
import Pantry.Sync (SyncRequest (..))
import System.Directory (canonicalizePath, createDirectory, doesDirectoryExist, doesFileExist, doesPathExist, getModificationTime, getTemporaryDirectory, removeFile, removePathForcibly, renameDirectory)
import System.Environment (setEnv, unsetEnv)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

-- | What pantry prints and how it exits, when parsing stops early.
rendered :: [String] -> Maybe (String, ExitCode)
rendered args = case parseArgs args of
  Failure failure -> Just (renderFailure failure "pantry")
  _ -> Nothing

-- | Parses the arguments. Returns the command, or 'Nothing' when they
-- don't parse.
parsed :: [String] -> Maybe Command
parsed args = case parseArgs args of
  Success c -> Just c
  _ -> Nothing

-- | Parses the arguments with 'parseInvocation'. Returns the @--color@
-- choice and the command, or 'Nothing' when they don't parse.
invoked :: [String] -> Maybe (ColorWhen, Command)
invoked args = case parseInvocation args of
  Success r -> Just r
  _ -> Nothing

spec :: Spec
spec = do
  parseInvocationSpec
  listSpec
  syncArgsSpec
  syncSpec
  describe "--version" $
    it "prints the package version and exits successfully" $
      rendered ["--version"] `shouldBe` Just (versionString, ExitSuccess)

  describe "no arguments" $
    it "prints the help text" $
      fmap (("Usage: pantry" `isPrefixOf`) . fst) (rendered [])
        `shouldBe` Just True

  describe "status" $ do
    it "parses with no arguments" $
      parsed ["status"] `shouldBe` Just Status

    it "rejects an argument" $
      parsed ["status", "official/restate"] `shouldBe` Nothing

  describe "upgrade" $ do
    it "parses with no names as upgrade-everything, without force or yes" $
      parsed ["upgrade"] `shouldBe` Just (Upgrade [] False False)

    it "takes one name" $
      parsed ["upgrade", "official/restate"]
        `shouldBe` Just (Upgrade ["official/restate"] False False)

    it "takes several names in order, bare or qualified" $
      parsed ["upgrade", "restate", "mine/sharpen"]
        `shouldBe` Just (Upgrade ["restate", "mine/sharpen"] False False)

    it "takes --force" $
      parsed ["upgrade", "official/restate", "--force"]
        `shouldBe` Just (Upgrade ["official/restate"] True False)

    it "takes --yes" $
      parsed ["upgrade", "--yes"] `shouldBe` Just (Upgrade [] False True)

    it "takes --force and --yes together, before or after the names" $ do
      parsed ["upgrade", "--force", "--yes", "restate"]
        `shouldBe` Just (Upgrade ["restate"] True True)
      parsed ["upgrade", "restate", "--yes", "--force"]
        `shouldBe` Just (Upgrade ["restate"] True True)

    it "rejects an unknown option" $
      parsed ["upgrade", "--tool", "codex"] `shouldBe` Nothing

  describe "self update" $ do
    it "parses with no options as an update to the latest release" $
      parsed ["self", "update"] `shouldBe` Just (SelfUpdate False Nothing)

    it "takes --check" $
      parsed ["self", "update", "--check"] `shouldBe` Just (SelfUpdate True Nothing)

    it "takes --version X.Y.Z, with or without a v" $ do
      parsed ["self", "update", "--version", "0.9.1"] `shouldBe` Just (SelfUpdate False (Just (Version 0 9 1)))
      parsed ["self", "update", "--version", "v0.10.0"] `shouldBe` Just (SelfUpdate False (Just (Version 0 10 0)))

    it "parses --check and --version together, for run to refuse" $
      parsed ["self", "update", "--check", "--version", "0.9.1"] `shouldBe` Just (SelfUpdate True (Just (Version 0 9 1)))

    it "never gets the update notice, unlike other commands" $ do
      noticeAllowed <$> parsed ["self", "update", "--check"] `shouldBe` Just False
      noticeAllowed <$> parsed ["list"] `shouldBe` Just True

    it "rejects a --version that isn't X.Y.Z" $ do
      parsed ["self", "update", "--version", "0.9"] `shouldBe` Nothing
      fmap (("expected a version such as 0.9.1" `isInfixOf`) . fst) (rendered ["self", "update", "--version", "soon"]) `shouldBe` Just True

    it "rejects an argument" $
      parsed ["self", "update", "0.9.1"] `shouldBe` Nothing

    it "needs the update subcommand" $
      parsed ["self"] `shouldBe` Nothing

  describe "printable" $ do
    it "turns ESC into \\x1b" $
      printable "a\ESC[2Jb" `shouldBe` "a\\x1b[2Jb"

    it "keeps newline and tab" $
      printable "a\nb\tc" `shouldBe` "a\nb\tc"

    it "writes other C0 characters as lowercase hex" $ do
      printable "\NUL" `shouldBe` "\\x00"
      printable "\a" `shouldBe` "\\x07"
      printable "\BS" `shouldBe` "\\x08"
      printable "\r" `shouldBe` "\\x0d"
      printable "\US" `shouldBe` "\\x1f"

    it "writes DEL as \\x7f" $
      printable "\DEL" `shouldBe` "\\x7f"

    it "writes C1 characters (U+0080 to U+009F) as lowercase hex" $ do
      printable "\x80" `shouldBe` "\\x80"
      printable "\x9b" `shouldBe` "\\x9b"
      printable "\x9f" `shouldBe` "\\x9f"

    it "leaves the characters just outside the C1 range alone" $ do
      printable "\xa0" `shouldBe` "\xa0"
      printable " ~" `shouldBe` " ~"

    it "leaves other non-ASCII text unchanged" $ do
      printable "caf\xe9" `shouldBe` "caf\xe9"
      printable "\x1F600 \x65E5\x672C\x8A9E" `shouldBe` "\x1F600 \x65E5\x672C\x8A9E"

    it "handles empty text and text with nothing to change" $ do
      printable "" `shouldBe` ""
      printable "plain text" `shouldBe` "plain text"

    it "escapes every control character in a mixed string" $
      printable "\ESC]0;title\a\n\t\x85\&end" `shouldBe` "\\x1b]0;title\\x07\n\t\\x85end"

parseInvocationSpec :: Spec
parseInvocationSpec = describe "parseInvocation" $ do
  it "gives ColorAuto when --color is absent" $
    invoked ["status"] `shouldBe` Just (ColorAuto, Status)

  it "takes --color before the command name" $
    invoked ["--color", "never", "status"] `shouldBe` Just (ColorNever, Status)

  it "takes --color after the command name" $
    invoked ["status", "--color", "always"] `shouldBe` Just (ColorAlways, Status)

  it "takes every value, before and after" $ do
    mapM_
      (\(w, c) -> do
          invoked ["--color", w, "status"] `shouldBe` Just (c, Status)
          invoked ["status", "--color", w] `shouldBe` Just (c, Status))
      [("auto", ColorAuto), ("always", ColorAlways), ("never", ColorNever)]

  it "lets the one after the command name win when both are given" $ do
    invoked ["--color", "never", "status", "--color", "always"] `shouldBe` Just (ColorAlways, Status)
    invoked ["--color", "always", "status", "--color", "never"] `shouldBe` Just (ColorNever, Status)
    invoked ["--color", "never", "status", "--color", "auto"] `shouldBe` Just (ColorAuto, Status)

  it "rejects an invalid value, before and after" $ do
    invoked ["--color", "sometimes", "status"] `shouldBe` Nothing
    invoked ["status", "--color", "sometimes"] `shouldBe` Nothing

  it "rejects values in the wrong case or empty" $ do
    invoked ["--color", "Always", "status"] `shouldBe` Nothing
    invoked ["--color", "", "status"] `shouldBe` Nothing

  it "rejects --color with no value" $ do
    invoked ["status", "--color"] `shouldBe` Nothing
    invoked ["--color"] `shouldBe` Nothing

  it "still needs a command" $
    invoked ["--color", "never"] `shouldBe` Nothing

  it "accepts --color on several commands, before and after, keeping their arguments" $
    mapM_
      (\(args, cmd) -> do
          invoked ("--color" : "always" : args) `shouldBe` Just (ColorAlways, cmd)
          invoked (args <> ["--color", "never"]) `shouldBe` Just (ColorNever, cmd))
      [ (["status"], Status)
      , (["upgrade", "--yes", "restate"], Upgrade ["restate"] False True)
      , (["upgrade"], Upgrade [] False False)
      , (["show", "official/restate"], Show "official/restate")
      , (["catalog", "list"], CatalogList)
      , (["catalog", "remove", "official"], CatalogRemove "official")
      , (["catalog", "update"], CatalogUpdate [])
      ]

  it "accepts --color on nested catalog add, in any of the places" $ do
    invoked ["catalog", "add", "https://x/y.git", "--color", "always"]
      `shouldBe` Just (ColorAlways, CatalogAdd "https://x/y.git" Nothing Nothing)
    invoked ["--color", "never", "catalog", "add", "https://x/y.git", "--name", "n"]
      `shouldBe` Just (ColorNever, CatalogAdd "https://x/y.git" (Just "n") Nothing)
    invoked ["catalog", "add", "--color", "always", "https://x/y.git"]
      `shouldBe` Just (ColorAlways, CatalogAdd "https://x/y.git" Nothing Nothing)
    invoked ["catalog", "--color", "always", "add", "https://x/y.git"]
      `shouldBe` Just (ColorAlways, CatalogAdd "https://x/y.git" Nothing Nothing)

  it "parses the command like parseArgs does when no --color is given" $
    mapM_
      (\args -> fmap snd (invoked args) `shouldBe` parsed args)
      [ ["status"], ["upgrade", "--force", "a"], ["catalog", "list"], ["status", "extra"], ["bogus"] ]

  it "leaves parseArgs unchanged for commands without --color" $
    parsed ["status"] `shouldBe` Just Status

  it "shows the help text with no arguments" $
    case parseInvocation [] of
      Failure _ -> pure ()
      _ -> expectationFailure "expected the help text"

syncArgsSpec :: Spec
syncArgsSpec = describe "sync arguments" $ do
  it "parses with no options" $
    parsed ["sync"] `shouldBe` Just (Sync Nothing False False False)

  it "takes each option, and all together" $ do
    parsed ["sync", "--file", "team.yaml"] `shouldBe` Just (Sync (Just "team.yaml") False False False)
    parsed ["sync", "--yes"] `shouldBe` Just (Sync Nothing True False False)
    parsed ["sync", "--force"] `shouldBe` Just (Sync Nothing False True False)
    parsed ["sync", "--update"] `shouldBe` Just (Sync Nothing False False True)
    parsed ["sync", "--update", "--force", "--yes", "--file", "m.yaml"] `shouldBe` Just (Sync (Just "m.yaml") True True True)

  it "rejects an argument, and --file without a path" $ do
    parsed ["sync", "official/restate"] `shouldBe` Nothing
    parsed ["sync", "--file"] `shouldBe` Nothing

  it "may be followed by the update notice" $
    noticeAllowed <$> parsed ["sync"] `shouldBe` Just True

-- | What a run of @pantry sync@ returned and printed, and what it asked.
data Ran = Ran
  { ranCode :: ExitCode
  , ranOut :: Text
  , ranErr :: Text
  , ranAsked :: [Text]
  }
  deriving stock (Eq, Show)

-- | Runs @pantry sync@ with the scene's manifest, giving these answers in
-- turn. A question without an answer fails the test.
syncWith :: [Bool] -> Sc -> Env -> SyncRequest -> Bool -> IO Ran
syncWith answers sc env request update = do
  outs <- newIORef ""
  errs <- newIORef ""
  asked <- newIORef []
  let ask verb = do
        n <- length <$> readIORef asked
        modifyIORef' asked (<> [verb])
        case drop n answers of
          a : _ -> pure a
          [] -> fail ("asked too often: " <> Text.unpack verb)
      terminal = SyncTerminal (\t -> modifyIORef' outs (<> t)) (\t -> modifyIORef' errs (<> t)) ask
  code <- syncCommand terminal (scDirs sc) env (manifestPath sc) request update
  Ran code <$> readIORef outs <*> readIORef errs <*> readIORef asked

-- | Answers yes to everything, as @--yes@ does.
syncYesTo :: Sc -> Env -> IO Ran
syncYesTo sc env = syncWith (repeat True) sc env (SyncRequest False) False

manifestPath :: Sc -> FilePath
manifestPath sc = scRoot sc </> "config" </> "pantry" </> "manifest.yaml"

-- | Writes the manifest: the lines under @catalogs@, and under
-- @components@.
writeManifest :: Sc -> [Text] -> [Text] -> IO ()
writeManifest sc cats comps =
  writeUtf8 (manifestPath sc) . Text.unlines $
    ["format: 1", "catalogs:"] <> map ("  " <>) cats <> ["components:"] <> map ("  - " <>) comps

-- | Every file of the config, state, and home folders, with its hash and
-- modification time.
filesNow :: Sc -> IO [(FilePath, Text, String)]
filesNow sc = concat <$> mapM under ["config", "state", "home"]
  where
    under d = do
      let root = scRoot sc </> d
      exists <- doesDirectoryExist root
      files <- if exists then filesIn root else pure []
      mapM (\f -> (,,) (d </> f) <$> (hexHash <$> ByteString.readFile (root </> f)) <*> (show <$> getModificationTime (root </> f))) files

-- | The entries in the install record, and in @manifest-installs.yaml@.
recorded :: Sc -> IO ([Text], [Text])
recorded sc =
  (,)
    <$> (map (\i -> installedCatalog i <> "/" <> installedEntry i) <$> readInstalls (scDirs sc))
    <*> (map (\m -> managedCatalog m <> "/" <> managedEntry m) <$> readManaged (scDirs sc))

twice :: [a] -> [a]
twice = concatMap (\x -> [x, x])

-- | A repository that no one follows yet, with these entries.
unfollowed :: Sc -> FilePath -> [E] -> IO FilePath
unfollowed sc name es = fst <$> mkRepo sc name (("catalog.yaml", catalogYaml es) : concatMap defaultFiles es)

-- | The files of the config folder.
configFiles :: Sc -> IO [FilePath]
configFiles sc = filesIn (scRoot sc </> "config")

-- | Runs an action with one more git setting, for every git it starts.
withGitConfig :: String -> String -> IO a -> IO a
withGitConfig key val = bracket_ (mapM_ (uncurry setEnv) vars) (mapM_ (unsetEnv . fst) vars)
  where
    vars = [("GIT_CONFIG_COUNT", "1"), ("GIT_CONFIG_KEY_0", key), ("GIT_CONFIG_VALUE_0", val)]

syncSpec :: Spec
syncSpec = describe "sync" $ do
  it "says where it looked when there is no manifest, and exits 1" $
    withScene $ \sc -> do
      env <- withTools sc
      r <- syncYesTo sc env
      ranCode r `shouldBe` ExitFailure 1
      ranErr r `shouldSatisfy` Text.isInfixOf (Text.pack (manifestPath sc))
      ranAsked r `shouldBe` []

  it "prints every problem of the manifest, and exits 1" $
    withScene $ \sc -> do
      env <- withTools sc
      writeUtf8 (manifestPath sc) "format: 1\ncatalogs: {}\ncomponents:\n  - nope/a\n  - bad\n"
      r <- syncYesTo sc env
      ranCode r `shouldBe` ExitFailure 1
      length (Text.lines (ranErr r)) `shouldBe` 2
      ranErr r `shouldSatisfy` Text.isInfixOf "manifest.yaml:4:"

  it "installs the same entries in two roots that name the catalog differently" $
    withScene $ \a -> withScene $ \b -> do
      let es = [stored "restate", stored "recap"]
      (dir, _) <- addCat a "staples" es []
      addUrl b "gx" dir
      forM_ [(a, "staples"), (b, "gx")] $ \(sc, name) -> do
        env <- withTools sc
        writeManifest sc ["short: " <> urlOf dir] ["short/restate", "short/recap"]
        before' <- readUtf8 (dirsSubscriptions (scDirs sc))
        r <- syncYesTo sc env
        ranCode r `shouldBe` ExitSuccess
        readUtf8 (dirsSubscriptions (scDirs sc)) `shouldReturn` before'
        let names = twice [name <> "/recap", name <> "/restate"]
        (installs, managed) <- recorded sc
        installs `shouldBe` names
        managed `shouldMatchList` names
      tools <- mapM (\sc -> mapM filesIn [claudeSkills sc, codexSkills sc]) [a, b]
      take 1 tools `shouldBe` drop 1 tools

  it "shows the plan, asks, and changes nothing on a no" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap"] []
      void $ installOk sc env (req ["recap"])
      writeManifest sc ["official: " <> urlOf dir] ["official/restate", "official/recap"]
      before' <- filesNow sc
      r <- syncWith [False] sc env (SyncRequest False) False
      ranCode r `shouldBe` ExitFailure 1
      ranAsked r `shouldBe` ["sync"]
      ranOut r `shouldSatisfy` Text.isPrefixOf "install official/restate\n"
      ranOut r `shouldSatisfy` Text.isInfixOf "\nadopt official/recap\n"
      filesNow sc `shouldReturn` before'

  it "changes nothing on a no before the first catalog is followed, not even catalogs.yaml" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- unfollowed sc "team" [stored "standup"]
      removeFile (dirsSubscriptions (scDirs sc))
      writeManifest sc ["team: " <> urlOf dir] ["team/standup"]
      before' <- filesNow sc
      r <- syncWith [False] sc env (SyncRequest False) False
      ranCode r `shouldBe` ExitFailure 1
      ranAsked r `shouldBe` ["sync"]
      ranOut r `shouldSatisfy` Text.isPrefixOf ("follow team\n  from: " <> urlOf dir <> "\n  for: team/standup\n")
      filesNow sc `shouldReturn` before'
      doesFileExist (dirsSubscriptions (scDirs sc)) `shouldReturn` False

  it "doesn't create catalogs.yaml on a no with --update, when the manifest uses no followed catalog" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- unfollowed sc "team" [stored "standup"]
      removeFile (dirsSubscriptions (scDirs sc))
      writeManifest sc ["team: " <> urlOf dir] ["team/standup"]
      before' <- filesNow sc
      r <- syncWith [False] sc env (SyncRequest False) True
      ranCode r `shouldBe` ExitFailure 1
      ranAsked r `shouldBe` ["sync"]
      filesNow sc `shouldReturn` before'
      doesFileExist (dirsSubscriptions (scDirs sc)) `shouldReturn` False

  it "doesn't create catalogs.yaml on a no with --update, when the manifest uses the default catalog" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- unfollowed sc "staples" [stored "restate"]
      removeFile (dirsSubscriptions (scDirs sc))
      let url = "https://github.com/gxmas/pantry-catalog"
      writeManifest sc ["staples: " <> Text.pack url] ["staples/restate"]
      config <- configFiles sc
      -- Git reads the local repository in place of the default catalog's.
      withGitConfig ("url." <> Text.unpack (urlOf dir) <> ".insteadOf") url $ do
        r <- syncWith [False] sc env (SyncRequest False) True
        ranCode r `shouldBe` ExitFailure 1
        ranErr r `shouldBe` ""
        ranAsked r `shouldBe` ["sync"]
        ranOut r `shouldSatisfy` Text.isInfixOf "install staples/restate\n"
        configFiles sc `shouldReturn` config
        doesFileExist (dirsSubscriptions (scDirs sc)) `shouldReturn` False
        -- What --update fetched stays, and a yes then installs from it.
        Map.keys <$> readState (scDirs sc) `shouldReturn` ["staples"]
        again <- syncYesTo sc env
        ranCode again `shouldBe` ExitSuccess
        recorded sc `shouldReturn` (twice ["staples/restate"], twice ["staples/restate"])

  it "follows a new catalog, shows the new plan, and installs from it" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "team" [stored "restate"] []
      dir <- unfollowed sc "other-team" [stored "standup"]
      subs <- readUtf8 (dirsSubscriptions (scDirs sc))
      writeUtf8 (dirsSubscriptions (scDirs sc)) ("# mine\n" <> subs)
      writeManifest sc ["team: " <> urlOf dir] ["team/standup"]
      r <- syncWith [True] sc env (SyncRequest False) False
      ranCode r `shouldBe` ExitSuccess
      -- One question: a second no would come after catalogs.yaml changed.
      ranAsked r `shouldBe` ["sync"]
      ranErr r `shouldBe` ""
      -- The user's catalog has the name team already.
      ranOut r `shouldSatisfy` Text.isInfixOf "followed team-2\ninstall team-2/standup\n"
      after' <- readUtf8 (dirsSubscriptions (scDirs sc))
      after' `shouldSatisfy` Text.isPrefixOf ("# mine\n" <> subs)
      after' `shouldSatisfy` Text.isInfixOf (urlOf dir)
      recorded sc `shouldReturn` (twice ["team-2/standup"], twice ["team-2/standup"])

  it "changes nothing on a no to a plan that follows, installs, upgrades, and adopts" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap", stored "plain"] []
      writeManifest sc ["official: " <> urlOf dir] ["official/recap"]
      void $ syncYesTo sc env
      void $ installOk sc env (req ["plain"])
      void $ commitFiles dir [("components/recap/SKILL.md", skillMd "recap" <> "More.\n")]
      void $ updateCatalogs (scDirs sc) []
      new <- unfollowed sc "team" [stored "standup"]
      writeManifest
        sc
        ["official: " <> urlOf dir, "team: " <> urlOf new]
        ["official/restate", "official/recap", "official/plain", "team/standup"]
      before' <- filesNow sc
      r <- syncWith [False] sc env (SyncRequest False) False
      ranCode r `shouldBe` ExitFailure 1
      ranAsked r `shouldBe` ["sync"]
      forM_ ["follow team\n", "upgrade official/recap\n", "install official/restate\n", "adopt official/plain\n"] $ \block ->
        ranOut r `shouldSatisfy` Text.isInfixOf block
      ranOut r `shouldSatisfy` Text.isInfixOf "without asking again"
      filesNow sc `shouldReturn` before'

  it "installs the rest when a catalog can't be followed, and exits 2" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      writeManifest sc ["official: " <> urlOf dir, "gone: " <> urlOf (scRoot sc </> "nowhere")] ["gone/a", "official/restate"]
      r <- syncYesTo sc env
      ranCode r `shouldBe` ExitFailure 2
      ranErr r `shouldSatisfy` Text.isInfixOf "error: couldn't follow gone: git failed: "
      ranErr r `shouldSatisfy` Text.isInfixOf "error: gone/a: "
      ranAsked r `shouldBe` ["sync"]
      recorded sc `shouldReturn` (twice ["official/restate"], twice ["official/restate"])

  it "has nothing to do the second time, and writes no file" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- unfollowed sc "team" [stored "standup", (stored "needy") {eRequires = ["standup"]}]
      writeManifest sc ["team: " <> urlOf dir] ["team/needy", "team/standup"]
      ranCode <$> syncYesTo sc env `shouldReturn` ExitSuccess
      before' <- filesNow sc
      r <- syncYesTo sc env
      r `shouldBe` Ran ExitSuccess "nothing to sync\n" "" []
      filesNow sc `shouldReturn` before'

  it "installs three entries of four when one is broken, says why, and exits 2" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <-
        addCat sc "official" [stored "one", stored "two", (stored "bad") {eStatus = Just "broken", eCaveats = Just "Crashes."}, stored "three"] []
      writeManifest sc ["official: " <> urlOf dir] ["official/one", "official/two", "official/bad", "official/three"]
      r <- syncYesTo sc env
      ranCode r `shouldBe` ExitFailure 2
      ranErr r `shouldBe` "error: official/bad is broken: Crashes.; use --force to install it anyway\n"
      Text.lines (ranOut r)
        `shouldSatisfy` \ls -> drop (length ls - 3) ls == ["installed official/" <> n <> " for claude-code, codex" | n <- ["one", "two", "three"]]
      (installs, managed) <- recorded sc
      let good = twice ["official/one", "official/three", "official/two"]
      installs `shouldBe` good
      managed `shouldMatchList` good
      doesPathExist (claudeSkills sc </> "bad") `shouldReturn` False
      -- Now no entry changes, and one still fails.
      again <- syncYesTo sc env
      ranCode again `shouldBe` ExitFailure 1
      ranAsked again `shouldBe` []
      -- --force installs it.
      ranCode <$> syncWith (repeat True) sc env (SyncRequest True) False `shouldReturn` ExitSuccess

  it "skips an edited install with a note, and replaces it with --force" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      writeManifest sc ["official: " <> urlOf dir] ["official/restate"]
      void $ syncYesTo sc env
      let skill = claudeSkills sc </> "restate" </> "SKILL.md"
          newer = skillMd "restate" <> "More.\n"
      writeUtf8 skill "mine\n"
      void $ commitFiles dir [("components/restate/SKILL.md", newer)]
      r <- syncWith (repeat True) sc env (SyncRequest False) True
      ranCode r `shouldBe` ExitFailure 1
      ranErr r `shouldSatisfy` Text.isPrefixOf "note: skipped official/restate: "
      ranErr r `shouldSatisfy` Text.isInfixOf "  changed: SKILL.md\n"
      readUtf8 skill `shouldReturn` "mine\n"
      forcedRun <- syncWith (repeat True) sc env (SyncRequest True) False
      ranCode forcedRun `shouldBe` ExitSuccess
      ranOut forcedRun `shouldSatisfy` Text.isSuffixOf "upgraded official/restate for claude-code, codex\n"
      readUtf8 skill `shouldReturn` newer

  it "uninstalls an entry that left the manifest, after asking" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap"] []
      writeManifest sc ["official: " <> urlOf dir] ["official/restate", "official/recap"]
      void $ syncYesTo sc env
      writeManifest sc ["official: " <> urlOf dir] ["official/recap"]
      before' <- filesNow sc
      no <- syncWith [False] sc env (SyncRequest False) False
      ranOut no `shouldSatisfy` Text.isPrefixOf "uninstall official/restate\n"
      ranCode no `shouldBe` ExitFailure 1
      filesNow sc `shouldReturn` before'
      let skill = claudeSkills sc </> "restate" </> "SKILL.md"
      writeUtf8 skill "mine\n"
      r <- syncYesTo sc env
      ranCode r `shouldBe` ExitFailure 2
      ranErr r `shouldBe` "note: skipped official/restate: its files changed since Pantry installed it; use --force to replace or delete them\n  changed: SKILL.md\n"
      ranOut r `shouldSatisfy` Text.isSuffixOf "uninstalled official/restate from codex\n"
      forcedRun <- syncWith (repeat True) sc env (SyncRequest True) False
      ranCode forcedRun `shouldBe` ExitSuccess
      ranOut forcedRun `shouldSatisfy` Text.isSuffixOf "uninstalled official/restate from claude-code\n"
      recorded sc `shouldReturn` (twice ["official/recap"], twice ["official/recap"])

  it "reports a catalog followed at another ref, and leaves it alone" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      writeManifest sc ["official: {url: \"" <> urlOf dir <> "\", ref: dev}"] ["official/restate"]
      before' <- filesNow sc
      r <- syncYesTo sc env
      ranCode r `shouldBe` ExitFailure 1
      ranErr r `shouldBe` "error: official/restate: the manifest wants its catalog at \"dev\", and you follow it at its default branch\n"
      filesNow sc `shouldReturn` before'

  it "fetches the manifest's catalogs only with --update" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      (unused, _) <- addCat sc "unused" [stored "recap"] []
      writeManifest sc ["official: " <> urlOf dir, "unused: " <> urlOf unused] ["official/restate"]
      void $ syncYesTo sc env
      before' <- readState (scDirs sc)
      let newer = ("components/restate/SKILL.md", skillMd "restate" <> "More.\n")
      void $ commitFiles dir [newer]
      void $ commitFiles unused [("README.md", "new\n")]
      ranOut <$> syncYesTo sc env `shouldReturn` "nothing to sync\n"
      readState (scDirs sc) `shouldReturn` before'
      r <- syncWith (repeat True) sc env (SyncRequest False) True
      ranCode r `shouldBe` ExitSuccess
      readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` snd newer
      after' <- readState (scDirs sc)
      [n | n <- ["official", "unused"], Map.lookup n after' /= Map.lookup n before'] `shouldBe` ["official"]

  -- SPEC GAP: the exit code when only the fetch of --update fails. The
  -- exit codes are about entries, and these match the copy Pantry has.
  it "works without the catalog's repository, and reports the failed fetch with --update" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      writeManifest sc ["official: " <> urlOf dir] ["official/restate"]
      renameDirectory dir (dir <> "-moved")
      offline <- syncYesTo sc env
      ranCode offline `shouldBe` ExitSuccess
      ranErr offline `shouldBe` ""
      r <- syncWith (repeat True) sc env (SyncRequest False) True
      ranErr r `shouldSatisfy` Text.isPrefixOf "error: official: git failed: "
      ranOut r `shouldBe` "nothing to sync\n"
      ranCode r `shouldBe` ExitSuccess

  it "says to approve a Codex hook, and which other hooks moved" $
    withScene $ \sc -> do
      guardCatalog sc
      env <- withTools sc
      let dir = scRoot sc </> "repos" </> "official-catalog"
      writeManifest sc ["official: " <> urlOf dir] ["{name: official/guard-rm, tools: [codex]}"]
      first <- syncYesTo sc env
      ranCode first `shouldBe` ExitSuccess
      ranErr first `shouldSatisfy` Text.isInfixOf "note: Codex runs official/guard-rm only after you approve it"
      editGroups (codexHooksJson sc) "PreToolUse" (<> [cmdGroup "user-after"])
      void $ commitFiles dir [("components/guard-rm/scripts/guard.sh", "#!/bin/sh\nexit 1\n")]
      r <- syncWith (repeat True) sc env (SyncRequest False) True
      ranOut r `shouldSatisfy` Text.isSuffixOf "upgraded official/guard-rm for codex\n"
      ranErr r `shouldSatisfy` Text.isInfixOf "note: Codex will ask you to approve 1 PreToolUse hook again"

  it "warns about a path catalog and a missing tool once, and goes on" $
    withScene $ \sc -> do
      env <- withClaudeOnly sc
      local <- unfollowed sc "local" [stored "restate"]
      writeManifest sc ["mine: {path: " <> Text.pack local <> "}"] ["{name: mine/restate, tools: [claude-code, codex]}"]
      r <- syncYesTo sc env
      ranCode r `shouldBe` ExitSuccess
      let notes = Text.lines (ranErr r)
      length notes `shouldBe` 2
      notes `shouldSatisfy` all (Text.isPrefixOf "note: ")
      recorded sc `shouldReturn` (["mine/restate"], ["mine/restate"])

listSpec :: Spec
listSpec = describe "list" $ do
  it "parses with no options as the grouped format and no filter" $
    parsed ["list"] `shouldBe` Just (List noFilter Grouped)

  it "takes -l and --long, --names, and --plain" $ do
    parsed ["list", "-l"] `shouldBe` Just (List noFilter Long)
    parsed ["list", "--long"] `shouldBe` Just (List noFilter Long)
    parsed ["list", "--names"] `shouldBe` Just (List noFilter Names)
    parsed ["list", "--plain"] `shouldBe` Just (List noFilter Plain)

  it "takes a format with filters, before or after them" $ do
    parsed ["list", "--plain", "--ready", "--catalog", "mine"]
      `shouldBe` Just (List noFilter {filterCatalog = Just "mine", filterReady = True} Plain)
    parsed ["list", "--catalog", "mine", "-l"]
      `shouldBe` Just (List noFilter {filterCatalog = Just "mine"} Long)

  it "takes --status, repeated, and --all" $ do
    parsed ["list", "--status", "broken", "--status", "deprecated"]
      `shouldBe` Just (List noFilter {filterStatuses = [Just Broken, Just Deprecated]} Grouped)
    parsed ["list", "--status", "planned", "--all", "--names"]
      `shouldBe` Just (List noFilter {filterStatuses = [Nothing], filterAll = True} Names)
    forM_ ["experimental", "ready", "needs-work", "broken", "deprecated", "retired", "planned"] $ \st ->
      parsed ["list", "--status", st] `shouldNotBe` Nothing

  it "rejects an unknown --status with the accepted values" $
    fmap fst (rendered ["list", "--status", "gone"])
      `shouldSatisfy` maybe False (isInfixOf "expected one of: experimental ready needs-work broken deprecated retired planned")

  it "rejects two format flags" $
    forM_
      [ [a, b]
      | a <- formatFlags
      , b <- formatFlags
      ]
      $ \flags -> parsed ("list" : flags) `shouldBe` Nothing

  it "rejects two format flags with a filter between them" $
    parsed ["list", "--plain", "--ready", "--names"] `shouldBe` Nothing

  describe "output for the fixture catalogs" $ do
    -- These pin what pantry list printed before it had format flags.
    -- --plain must keep printing it, byte for byte. The fixtures have one
    -- hidden entry, eta, that only --all lists.
    it "prints the pinned table with --plain, with and without colors" $
      withListedEntries $ \entries ->
        forM_ screens $ \screen -> do
          let spans = renderListSpans (formatOf ["--plain"]) screen entries
          spansText spans `shouldBe` pinnedText
          renderSpans False spans `shouldBe` pinnedText
          renderSpans True spans `shouldBe` pinnedColored

    it "lists hidden entries with --plain and --all" $
      withFixtureEntries $ \entries -> do
        let spans = renderListSpans Plain (Screen False 80) (filter (matches noFilter {filterAll = True}) entries)
        renderSpans False spans `shouldBe` withEta pinnedText "full/eta      skill    deprecated  claude-code               Deprecated in favor of beta, and hidden."
        renderSpans True spans `shouldBe` withEta pinnedColored "full/eta      skill    \ESC[33mdeprecated\ESC[0m  claude-code               Deprecated in favor of beta, and hidden."

    it "prints one card per entry with -l and --long" $
      withListedEntries $ \entries ->
        forM_ [["-l"], ["--long"]] $ \flags -> do
          let out = renderSpans False (renderListSpans (formatOf flags) (Screen False 80) entries)
          take 3 (Text.lines out)
            `shouldBe` [ "empty/alpha" <> Text.replicate 54 " " <> "skill · planned"
                       , "    Does alpha things."
                       , ""
                       ]
          length (filter (Text.isPrefixOf "    ") (Text.lines out)) `shouldBe` length entries
          out `shouldNotSatisfy` Text.isInfixOf "NAME"

    it "keeps only the entries that match a filter with --long" $
      withFixtureEntries $ \entries ->
        renderSpans False (renderListSpans Long (Screen False 80) (filter (matches noFilter {filterReady = True}) entries))
          `shouldBe` Text.unlines
            [ "full/beta" <> Text.replicate 44 " " <> "agent · ready · claude-code"
            , "    Written in this catalog, no source."
            , ""
            , "full/gamma" <> Text.replicate 50 " " <> "hook · ready · codex"
            , "    Referenced from upstream at a pinned commit."
            ]

    it "prints one CATALOG/ENTRY per line with --names when piped, even with colors" $
      withListedEntries $ \entries -> do
        let spans = renderListSpans (formatOf ["--names"]) (Screen False 80) entries
            names = ["empty/alpha", "full/alpha", "full/beta", "full/delta", "full/epsilon", "full/gamma", "full/zeta"]
        renderSpans False spans `shouldBe` Text.unlines names
        renderSpans True spans `shouldBe` Text.unlines names

    it "lists hidden entries with --names and --all" $
      withFixtureEntries $ \entries ->
        renderSpans False (renderListSpans Names (Screen False 80) (filter (matches noFilter {filterAll = True}) entries))
          `shouldSatisfy` Text.isInfixOf "\nfull/eta\n"

    it "prints names in columns with --names in a terminal" $
      withListedEntries $ \entries ->
        renderSpans False (renderListSpans (formatOf ["--names"]) (Screen True 80) entries)
          `shouldBe` Text.unlines
            [ "empty"
            , "  alpha~"
            , ""
            , "full"
            , "  alpha!  beta  delta~  epsilon~  gamma  zeta~"
            , ""
            , "! needs work   ~ planned"
            , "Run `pantry list -l` for descriptions."
            ]

    it "marks a deprecated entry with --names and --all in a terminal" $
      withFixtureEntries $ \entries ->
        renderSpans False (renderListSpans Names (Screen True 80) (filter (matches noFilter {filterAll = True}) entries))
          `shouldBe` Text.unlines
            [ "empty"
            , "  alpha~"
            , ""
            , "full"
            , "  alpha!  beta  delta~  epsilon~  etav  gamma  zeta~"
            , ""
            , "! needs work   v deprecated   ~ planned"
            , "Run `pantry list -l` for descriptions."
            ]

    it "prints the grouped layout with no format flag, with and without colors" $
      withListedEntries $ \entries -> do
        let spans = renderListSpans (formatOf []) (Screen False 80) entries
        renderSpans False spans `shouldBe` groupedText
        renderSpans True spans `shouldBe` groupedColored

    it "marks and dims a hidden deprecated entry in the grouped layout with --all" $
      withFixtureEntries $ \entries -> do
        let spans = renderListSpans Grouped (Screen False 80) (filter (matches noFilter {filterAll = True}) entries)
            out = Text.lines (renderSpans True spans)
        take 1 out `shouldBe` ["8 entries, 1 needs work, 1 deprecated, 4 planned"]
        out `shouldContain` ["\ESC[33mv\ESC[0m \ESC[2meta\ESC[0m               claude-code                 Deprecated in favor of beta, and hidden."]
        drop (length out - 1) out `shouldBe` ["\ESC[33m!\ESC[0m needs work   \ESC[33mv\ESC[0m deprecated   \ESC[2m~\ESC[0m planned"]

    it "cuts the grouped layout to the width of a terminal" $
      withFixtureEntries $ \entries -> do
        let out = renderSpans False (renderListSpans (formatOf []) (Screen True 60) entries)
        Text.lines out `shouldSatisfy` all ((<= 60) . Text.length)
        out `shouldSatisfy` Text.isInfixOf "\8230"

    it "prints no escape codes without colors, in any format" $
      withFixtureEntries $ \entries ->
        forM_ [[], ["-l"], ["--names"], ["--plain"]] $ \flags ->
          forM_ screens $ \screen ->
            renderSpans False (renderListSpans (formatOf flags) screen entries)
              `shouldNotSatisfy` Text.isInfixOf "\ESC"

    it "prints nothing in any format when no entry matches" $
      forM_ [[], ["-l"], ["--names"], ["--plain"]] $ \flags ->
        forM_ screens $ \screen ->
          renderListSpans (formatOf flags) screen [] `shouldBe` []

    it "keeps only the entries that match a filter in the grouped layout" $
      withFixtureEntries $ \entries -> do
        let only f = renderSpans False (renderListSpans Grouped (Screen False 80) (filter (matches f) entries))
        only noFilter {filterCatalog = Just "empty"}
          `shouldBe` Text.unlines ["1 entry, 1 planned", "", "empty", "~ alpha  Does alpha things.", "", "~ planned"]
        only noFilter {filterReady = True}
          `shouldSatisfy` Text.isPrefixOf "2 entries\n\nfull\n"
  where
    formatFlags = ["-l", "--long", "--names", "--plain"]
    screens = [Screen True 40, Screen True 200, Screen False 80]
    formatOf flags = case parsed ("list" : flags) of
      Just (List _ format) -> format
      other -> error ("list " <> unwords flags <> " parsed as " <> show other)

-- | What @pantry list@ prints for the fixture catalogs, without colors.
pinnedText :: Text
pinnedText =
  Text.unlines
    [ "NAME          TYPE     STATUS      TOOLS                     DESCRIPTION"
    , "empty/alpha   skill    planned     -                         Does alpha things."
    , "full/alpha    skill    needs-work  claude-code,codex,cursor  Does alpha things, with \252n\239c\246d\233."
    , "full/beta     agent    ready       claude-code               Written in this catalog, no source."
    , "full/delta    script   planned     cursor                    Planned, upstream runs in Cursor."
    , "full/epsilon  library  planned     claude-code               Planned library with no source."
    , "full/gamma    hook     ready       codex                     Referenced from upstream at a pinned commit."
    , "full/zeta     cli      planned     claude-code               Planned CLI with no source."
    ]

-- | What @pantry list --color always@ prints for the fixture catalogs.
pinnedColored :: Text
pinnedColored =
  Text.unlines
    [ "\ESC[1mNAME\ESC[0m          \ESC[1mTYPE\ESC[0m     \ESC[1mSTATUS\ESC[0m      \ESC[1mTOOLS\ESC[0m                     \ESC[1mDESCRIPTION\ESC[0m"
    , "empty/alpha   skill    \ESC[2mplanned\ESC[0m     -                         Does alpha things."
    , "full/alpha    skill    \ESC[33mneeds-work\ESC[0m  claude-code,codex,cursor  Does alpha things, with \252n\239c\246d\233."
    , "full/beta     agent    \ESC[32mready\ESC[0m       claude-code               Written in this catalog, no source."
    , "full/delta    script   \ESC[2mplanned\ESC[0m     cursor                    Planned, upstream runs in Cursor."
    , "full/epsilon  library  \ESC[2mplanned\ESC[0m     claude-code               Planned library with no source."
    , "full/gamma    hook     \ESC[32mready\ESC[0m       codex                     Referenced from upstream at a pinned commit."
    , "full/zeta     cli      \ESC[2mplanned\ESC[0m     claude-code               Planned CLI with no source."
    ]

-- | What @pantry list@ prints by default for the fixture catalogs, when
-- standard output isn't a terminal.
groupedText :: Text
groupedText =
  Text.unlines
    [ "7 entries, 1 needs work, 4 planned"
    , ""
    , "empty"
    , "~ alpha  Does alpha things."
    , ""
    , "full"
    , "! alpha             claude-code, codex, cursor  Alpha, in short."
    , "  beta     agent    claude-code                 Written in this catalog, no source."
    , "~ delta    script   cursor                      Planned, upstream runs in Cursor."
    , "~ epsilon  library  claude-code                 Planned library with no source."
    , "  gamma    hook     codex                       Referenced from upstream at a pinned commit."
    , "~ zeta     cli      claude-code                 Planned CLI with no source."
    , ""
    , "! needs work   ~ planned"
    ]

-- | What @pantry list --color always@ prints by default for the fixture
-- catalogs, when standard output isn't a terminal.
groupedColored :: Text
groupedColored =
  Text.unlines
    [ "7 entries, 1 needs work, 4 planned"
    , ""
    , "\ESC[1mempty\ESC[0m"
    , "\ESC[2m~\ESC[0m alpha  Does alpha things."
    , ""
    , "\ESC[1mfull\ESC[0m"
    , "\ESC[33m!\ESC[0m alpha             claude-code, codex, cursor  Alpha, in short."
    , "  beta     agent    claude-code                 Written in this catalog, no source."
    , "\ESC[2m~\ESC[0m delta    script   cursor                      Planned, upstream runs in Cursor."
    , "\ESC[2m~\ESC[0m epsilon  library  claude-code                 Planned library with no source."
    , "  gamma    hook     codex                       Referenced from upstream at a pinned commit."
    , "\ESC[2m~\ESC[0m zeta     cli      claude-code                 Planned CLI with no source."
    , ""
    , "\ESC[33m!\ESC[0m needs work   \ESC[2m~\ESC[0m planned"
    ]

-- | The pinned table with the row of eta added after epsilon.
withEta :: Text -> Text -> Text
withEta table row = case break (Text.isPrefixOf "full/gamma") (Text.lines table) of
  (above, below) -> Text.unlines (above <> [row] <> below)

-- | Runs the action on the fixture entries that @pantry list@ shows with
-- no options: all but the hidden eta.
withListedEntries :: ([Entry] -> IO a) -> IO a
withListedEntries run = withFixtureEntries (run . filter (matches noFilter))

-- | Runs the action on the entries @pantry list@ reads when it follows
-- the fixture catalogs @test/fixtures/all-fields@ as @full@ and
-- @test/fixtures/planned-empty-works-with@ as @empty@.
withFixtureEntries :: ([Entry] -> IO a) -> IO a
withFixtureEntries run = do
  fullDir <- canonicalizePath "test/fixtures/all-fields"
  emptyDir <- canonicalizePath "test/fixtures/planned-empty-works-with"
  bracket scratch removePathForcibly $ \root -> do
    let dirs =
          Dirs
            { dirsSubscriptions = root </> "catalogs.yaml"
            , dirsState = root </> "state.yaml"
            , dirsCache = root </> "cache"
            }
    writeFile (dirsSubscriptions dirs) $
      unlines
        [ "format: 1"
        , "catalogs:"
        , "  full:"
        , "    path: " <> fullDir
        , "  empty:"
        , "    path: " <> emptyDir
        ]
    loadEntries dirs >>= \case
      Right (entries, []) -> run entries
      other -> error ("loading the fixture catalogs gave " <> show other)
  where
    scratch = do
      tmp <- getTemporaryDirectory
      (file, handle) <- openTempFile tmp "pantry-cli"
      hClose handle
      removeFile file
      createDirectory file
      canonicalizePath file
