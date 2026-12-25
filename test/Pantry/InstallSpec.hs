-- | Tests for installing and uninstalling skills, written from
-- docs/installs.md, docs/cli.md ("pantry install", "pantry uninstall"),
-- docs/catalog-format.md, and the haddocks of "Pantry.Install", not from any
-- implementation.
--
-- Everything lives in a fresh scratch directory: the 'Env' points home,
-- CLAUDE_CONFIG_DIR, CODEX_HOME, and XDG_CONFIG_HOME inside it, and the
-- 'Dirs' do too. Catalogs and upstream repositories are local git
-- repositories made with the @git@ program and referred to by
-- @file:///absolute/path@ URLs.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.InstallSpec (spec) where

import Control.Exception (SomeException, bracket, finally, try)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Catalog (ComponentType (..), Component (..), Tool (..))
import Pantry.Catalogs
import Pantry.Entries
import Pantry.Install
import Pantry.Yaml (Located (..))
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , createFileLink
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcess)
import System.Timeout (timeout)
import Test.Hspec

-- ---------------------------------------------------------------------
-- Scratch scene

data Sc = Sc
  { scRoot :: FilePath
  , scDirs :: Dirs
  }

withScene :: (Sc -> IO a) -> IO a
withScene action =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-install"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly
    ( \root -> do
        createDirectoryIfMissing True (root </> "home")
        createDirectoryIfMissing True (root </> "config" </> "pantry")
        let sc =
              Sc
                { scRoot = root
                , scDirs =
                    Dirs
                      { dirsSubscriptions = root </> "config" </> "pantry" </> "catalogs.yaml"
                      , dirsState = root </> "state" </> "pantry" </> "catalogs.yaml"
                      , dirsCache = root </> "cache" </> "pantry" </> "catalogs"
                      }
                }
        -- A missing subscriptions file stands for the default catalog,
        -- named official. Start without it, so tests can use that name.
        removeCatalog (scDirs sc) "official" >>= \case
          Right () -> pure ()
          Left err -> expectationFailure ("fixture could not drop the default catalog: " <> show err)
        action sc
    )

home :: Sc -> FilePath
home sc = scRoot sc </> "home"

-- | Nothing is set, and no tool folder exists yet.
bareEnv :: Sc -> Env
bareEnv sc = Env (home sc) Nothing Nothing Nothing

claudeSkills, codexSkills :: Sc -> FilePath
claudeSkills sc = home sc </> ".claude" </> "skills"
codexSkills sc = home sc </> ".agents" </> "skills"

-- | Make @~/.claude@ and @~/.codex@, so both tools are found.
withTools :: Sc -> IO Env
withTools sc = do
  createDirectoryIfMissing True (home sc </> ".claude")
  createDirectoryIfMissing True (home sc </> ".codex")
  pure (bareEnv sc)

-- | Only Claude Code is found.
withClaudeOnly :: Sc -> IO Env
withClaudeOnly sc = do
  createDirectoryIfMissing True (home sc </> ".claude")
  pure (bareEnv sc)

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

readUtf8 :: FilePath -> IO Text
readUtf8 = fmap Encoding.decodeUtf8 . ByteString.readFile

-- | Every file under a folder, as relative paths, sorted.
filesIn :: FilePath -> IO [FilePath]
filesIn root = sort <$> go ""
  where
    go rel = do
      names <- listDirectory (root </> rel)
      concat
        <$> mapM
          ( \n -> do
              let r = if null rel then n else rel </> n
              isDir <- doesDirectoryExist (root </> r)
              if isDir then go r else pure [r]
          )
          names

-- ---------------------------------------------------------------------
-- Git fixtures

git :: FilePath -> [String] -> IO String
git dir args = readProcess "git" (["-C", dir] <> args) ""

commitFiles :: FilePath -> [(FilePath, Text)] -> IO Text
commitFiles dir files = do
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (dir </> dirOf file)
    writeUtf8 (dir </> file) contents
  void (git dir ["add", "-A"])
  void (git dir ["commit", "-q", "-m", "change"])
  Text.strip . Text.pack <$> git dir ["rev-parse", "HEAD"]
  where
    dirOf = reverse . dropWhile (/= '/') . reverse

mkRepo :: Sc -> FilePath -> [(FilePath, Text)] -> IO (FilePath, Text)
mkRepo sc name files = do
  let dir = scRoot sc </> "repos" </> name
  createDirectoryIfMissing True dir
  void (git dir ["init", "-q", "-b", "main"])
  void (git dir ["config", "user.email", "test@example.com"])
  void (git dir ["config", "user.name", "Test"])
  void (git dir ["config", "commit.gpgsign", "false"])
  commit <- commitFiles dir files
  pure (dir, commit)

urlOf :: FilePath -> Text
urlOf dir = "file://" <> Text.pack dir

addUrl :: Sc -> Text -> FilePath -> IO ()
addUrl sc name dir =
  addCatalog (scDirs sc) (AddRequest (urlOf dir) (Just name) Nothing) >>= \case
    Right _ -> pure ()
    Left err -> do
      subs <- readFile (dirsSubscriptions (scDirs sc))
      expectationFailure ("fixture could not be added: " <> show err <> subs)

addPath :: Sc -> Text -> FilePath -> IO ()
addPath sc name dir =
  addCatalog (scDirs sc) (AddRequest (Text.pack dir) (Just name) Nothing) >>= \case
    Right _ -> pure ()
    Left err -> expectationFailure ("fixture could not be added: " <> show err)

-- ---------------------------------------------------------------------
-- Catalog documents

-- | One entry of a catalog document.
data E = E
  { eName :: Text
  , eType :: Text
  , eStatus :: Maybe Text
  , eTools :: [Text]
  , eRequires :: [Text]
  , eCaveats :: Maybe Text
  , ePath :: Maybe Text
  , eSource :: Maybe (Text, Text, Maybe Text)
  -- ^ Repo, path, commit.
  }

stored :: Text -> E
stored n =
  E n "skill" (Just "ready") ["claude-code", "codex"] [] Nothing (Just ("components/" <> n)) Nothing

-- | A referenced entry: no @path@, a @source.commit@.
referenced :: Text -> Text -> Text -> Text -> E
referenced n repo path commit =
  (stored n) {ePath = Nothing, eSource = Just (repo, path, Just commit)}

planned :: Text -> E
planned n =
  (stored n)
    { ePath = Nothing
    , eStatus = Nothing
    , eSource = Just ("https://example.com/up", "up/" <> n, Nothing)
    }

renderE :: E -> [Text]
renderE e =
  [ "  - name: " <> eName e
  , "    type: " <> eType e
  , "    category: workflow"
  ]
    <> maybe [] (\p -> ["    path: " <> p]) (ePath e)
    <> maybe [] (\s -> ["    status: " <> s]) (eStatus e)
    <> [ "    works_with: [" <> Text.intercalate ", " (eTools e) <> "]"
       , "    invocation: manual"
       , "    description: About " <> eName e <> "."
       ]
    <> [ "    requires: [" <> Text.intercalate ", " (eRequires e) <> "]"
       | not (null (eRequires e))
       ]
    <> maybe [] (\c -> ["    caveats: " <> c]) (eCaveats e)
    <> case eSource e of
      Nothing -> []
      Just (repo, path, commit) ->
        ["    source:", "      license: MIT", "      repo: " <> repo, "      path: " <> path]
          <> maybe [] (\c -> ["      commit: " <> c]) commit

catalogYaml :: [E] -> Text
catalogYaml es =
  Text.unlines $
    [ "format: 1"
    , "categories:"
    , "  workflow: Shape how work flows."
    , "components:"
    ]
      <> concatMap renderE es

skillMd :: Text -> Text
skillMd n = "---\nname: " <> n <> "\ndescription: About " <> n <> ".\n---\nBody of " <> n <> ".\n"

mit, guide :: Text
mit = "MIT License\n"
guide = "# Guide\nStep one.\n"

-- | The files a stored entry needs, unless overridden.
defaultFiles :: E -> [(FilePath, Text)]
defaultFiles e = case ePath e of
  Nothing -> []
  Just p ->
    let base = Text.unpack p
        n = eName e
     in [(base </> "LICENSE", mit)]
          <> if eType e == "skill" then [(base </> "SKILL.md", skillMd n)] else [(base </> "agent.md", "agent\n")]

-- | A catalog repo with these entries and extra files, added as a url
-- catalog. Returns the repo and its commit.
addCat :: Sc -> Text -> [E] -> [(FilePath, Text)] -> IO (FilePath, Text)
addCat sc name es extra = do
  let overridden = map fst extra
      files =
        ("catalog.yaml", catalogYaml es)
          : extra
          <> [f | e <- es, f@(p, _) <- defaultFiles e, p `notElem` overridden]
  (dir, commit) <- mkRepo sc (Text.unpack name <> "-catalog") files
  addUrl sc name dir
  pure (dir, commit)

-- | An upstream repo with a skill nested a few levels deep. The license is
-- only in a folder above the skill. Two commits; entries point at the first.
data Up = Up
  { upDir :: FilePath
  , upC1 :: Text
  }

tidyMd :: Text -> Text
tidyMd rev = "---\nname: tidy\ndescription: About tidy.\n---\nBody of tidy at " <> rev <> ".\n"

mkUpstream :: Sc -> IO Up
mkUpstream sc = do
  (dir, c1) <-
    mkRepo
      sc
      "upstream"
      [ ("README.md", "Upstream.\n")
      , ("vendor/pack/LICENSE", "Pack license\n")
      , ("vendor/pack/skills/tidy/SKILL.md", tidyMd "c1")
      , ("vendor/pack/skills/tidy/notes.md", "Tidy notes c1.\n")
      , ("vendor/pack/skills/tidy/sub/extra.md", "nested\n")
      , ("vendor/pack/skills/noskill/readme.txt", "no skill file\n")
      , ("vendor/pack/skills/mismatch/SKILL.md", "---\nname: other\n---\nBody\n")
      , ("vendor/pack/skills/nameless/SKILL.md", "---\ndescription: No name here.\n---\nBody\n")
      , ("vendor/lone/skills/nolic/SKILL.md", skillMd "nolic")
      , ("vendor/own/LICENSE", "Ancestor license\n")
      , ("vendor/own/skills/owned/SKILL.md", skillMd "owned")
      , ("vendor/own/skills/owned/LICENSE.md", "Own license\n")
      , ("vendor/near/LICENSE", "Far license\n")
      , ("vendor/near/a/LICENSE.md", "Near license\n")
      , ("vendor/near/a/b/near/SKILL.md", skillMd "near")
      ]
  -- The entries point at the first commit; this one is the latest.
  _ <-
    commitFiles
      dir
      [ ("vendor/pack/skills/tidy/SKILL.md", tidyMd "c2")
      , ("vendor/pack/skills/tidy/new.md", "added at c2\n")
      ]
  pure (Up dir c1)

-- | The URL of an upstream repo as written in @source.repo@. SPEC GAP: the
-- catalog format wants a scheme and a host there, and @pantry validate@
-- rejects @file:///path@, so the tests use @file://localhost/path@, which
-- git reads as the same local repository.
upstreamUrl :: FilePath -> Text
upstreamUrl dir = "file://localhost" <> Text.pack dir

-- | The referenced entries of the upstream repo.
upstreamEntries :: Up -> [E]
upstreamEntries up =
  [ ref "tidy" "vendor/pack/skills/tidy"
  , ref "noskill" "vendor/pack/skills/noskill"
  , ref "mismatch" "vendor/pack/skills/mismatch"
  , ref "nameless" "vendor/pack/skills/nameless"
  , ref "nolic" "vendor/lone/skills/nolic"
  , ref "owned" "vendor/own/skills/owned"
  , ref "near" "vendor/near/a/b/near"
  ]
  where
    ref n p = referenced n (upstreamUrl (upDir up)) p (upC1 up)

-- | The catalog @official@, with entries for every check, and its upstream.
data Std = Std
  { stUp :: Up
  , stCommit :: Text
  }

standard :: Sc -> IO Std
standard sc = do
  up <- mkUpstream sc
  let es =
        [ stored "restate"
        , (stored "claude-only") {eTools = ["claude-code"]}
        , (stored "agenty") {eType = "agent"}
        , planned "planned-thing"
        , (stored "cursory") {eTools = ["cursor", "claude-code"]}
        , (stored "cursor-only") {eTools = ["cursor"]}
        , (stored "slowish") {eStatus = Just "needs-work", eCaveats = Just "Slow on big repos."}
        , (stored "needy") {eRequires = ["restate"]}
        , (stored "needy2") {eRequires = ["restate", "claude-only"]}
        , stored "nameless-stored"
        ]
          <> upstreamEntries up
      extra =
        [ ("components/restate/refs/guide.md", guide)
        , ("components/nameless-stored/SKILL.md", "---\ndescription: No name here.\n---\nBody\n")
        ]
  (_, commit) <- addCat sc "official" es extra
  pure (Std up commit)

-- ---------------------------------------------------------------------
-- Driving the module

req :: [Text] -> InstallRequest
req names = InstallRequest names Nothing False

onTool :: Tool -> [Text] -> InstallRequest
onTool t names = InstallRequest names (Just t) False

forced :: [Text] -> InstallRequest
forced names = InstallRequest names Nothing True

planOk :: Sc -> Env -> InstallRequest -> IO ([Warning], [PlanItem])
planOk sc env r =
  planInstall (scDirs sc) env r >>= \case
    Right x -> pure x
    Left ps -> fail ("planInstall failed: " <> show ps)

planProblems :: Sc -> Env -> InstallRequest -> IO [InstallProblem]
planProblems sc env r =
  planInstall (scDirs sc) env r >>= \case
    Left ps -> pure ps
    Right (_, items) -> fail ("planInstall succeeded with " <> show (map itemName items))

itemName :: PlanItem -> Text
itemName = locValue . componentName . entryComponent . planEntry

-- | Plan and run an install, expecting both to succeed.
installOk :: Sc -> Env -> InstallRequest -> IO [Installed]
installOk sc env r = do
  (_, items) <- planOk sc env r
  runInstall (scDirs sc) items >>= \case
    Right xs -> pure xs
    Left ps -> fail ("runInstall failed: " <> show ps)

uninstallOk :: Sc -> UninstallRequest -> IO [Uninstalled]
uninstallOk sc r =
  uninstall (scDirs sc) r >>= \case
    Right xs -> pure xs
    Left ps -> fail ("uninstall failed: " <> show ps)

uninstallProblems :: Sc -> UninstallRequest -> IO [UninstallProblem]
uninstallProblems sc r =
  uninstall (scDirs sc) r >>= \case
    Left ps -> pure ps
    Right xs -> fail ("uninstall succeeded with " <> show xs)

ureq :: [Text] -> UninstallRequest
ureq names = UninstallRequest names Nothing False

isHex64 :: Text -> Bool
isHex64 h = Text.length h == 64 && Text.all (`elem` ("0123456789abcdef" :: String)) h

-- SHA-256 of the fixture files, computed with @shasum -a 256@.
shaRestateSkill, shaMit, shaGuide, shaTidySkillC1, shaPackLicense, shaTidyNotes, shaNested :: Text
shaRestateSkill = "59353579a66c3d732c2f0a73f83e09cb8a05308e376f96728876681976ec8e41"
shaMit = "267f7a2e19dfa9df99af774520985a0e521925293ea5b7e767ab06969d06bf91"
shaGuide = "b99e782b9f9d11077e3aa3dedf5f895ddbfab9f445dd0dc6f444f660d355fa89"
shaTidySkillC1 = "09afc6f2319b44cfd138473bf50423cf4337abb1b20b667b956ec1cceb45c266"
shaPackLicense = "a9a98d52011f0bd6821e1fb8da47995a4ad31ab33dc7800dbdc6c4434267baf0"
shaTidyNotes = "289f11e5937760d139b76fee69cf9dfe58d0b7f84259a2d1c475ee778b3493c4"
shaNested = "370a8c04b8a65bb4494275eec227f1b694db04c76da6b0b8ae88ed1ab19790a3"

-- | The entry's @Entry@ as @pantry show@ would find it.
entryOf :: Sc -> Text -> IO Entry
entryOf sc name =
  loadEntries (scDirs sc) >>= \case
    Left err -> fail (show err)
    Right (es, _) ->
      case findEntry (map (refName . entryCatalog) es) name es of
        Found e -> pure e
        other -> fail ("not found: " <> show other)

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
  toolFoldersSpec
  planSpec
  runSpec
  readInstallsSpec
  uninstallSpec
  hardeningSpec
  uninstallHardeningSpec
  renderSpec

-- ---------------------------------------------------------------------

toolFoldersSpec :: Spec
toolFoldersSpec = describe "toolFolders" $ do
  it "finds nothing when no tool folder exists" $
    withScene $ \sc ->
      toolFolders (bareEnv sc) `shouldReturn` ([], [])

  it "finds claude-code through CLAUDE_CONFIG_DIR, installing into its skills folder" $
    withScene $ \sc -> do
      let cfg = scRoot sc </> "claude-cfg"
      createDirectoryIfMissing True cfg
      toolFolders (bareEnv sc) {envClaudeConfigDir = Just cfg}
        `shouldReturn` ([ToolFolder ClaudeCode (cfg </> "skills")], [])

  it "prefers CLAUDE_CONFIG_DIR over ~/.claude when both exist" $
    withScene $ \sc -> do
      let cfg = scRoot sc </> "claude-cfg"
      createDirectoryIfMissing True cfg
      createDirectoryIfMissing True (home sc </> ".claude")
      toolFolders (bareEnv sc) {envClaudeConfigDir = Just cfg}
        `shouldReturn` ([ToolFolder ClaudeCode (cfg </> "skills")], [])

  it "finds claude-code through ~/.claude when CLAUDE_CONFIG_DIR isn't set" $
    withScene $ \sc -> do
      void (withClaudeOnly sc)
      toolFolders (bareEnv sc)
        `shouldReturn` ([ToolFolder ClaudeCode (home sc </> ".claude" </> "skills")], [])

  it "skips claude-code when CLAUDE_CONFIG_DIR is set but missing" $
    withScene $ \sc -> do
      -- SPEC GAP: when the variable is set, ~/.claude is not a fallback,
      -- since the table says the folder is CLAUDE_CONFIG_DIR/skills "or
      -- ~/.claude/skills when CLAUDE_CONFIG_DIR isn't set".
      void (withClaudeOnly sc)
      toolFolders (bareEnv sc) {envClaudeConfigDir = Just (scRoot sc </> "nope")}
        `shouldReturn` ([], [])

  it "warns with ClaudeXdgOnly and skips claude-code when only $XDG_CONFIG_HOME/claude exists" $
    withScene $ \sc -> do
      let xdg = scRoot sc </> "xdg"
      createDirectoryIfMissing True (xdg </> "claude")
      toolFolders (bareEnv sc) {envXdgConfigHome = Just xdg}
        `shouldReturn` ([], [ClaudeXdgOnly])

  it "still finds codex when it warns about claude-code" $
    withScene $ \sc -> do
      let xdg = scRoot sc </> "xdg"
      createDirectoryIfMissing True (xdg </> "claude")
      createDirectoryIfMissing True (home sc </> ".codex")
      toolFolders (bareEnv sc) {envXdgConfigHome = Just xdg}
        `shouldReturn` ([ToolFolder Codex (codexSkills sc)], [ClaudeXdgOnly])

  it "doesn't warn when ~/.claude exists too" $
    withScene $ \sc -> do
      let xdg = scRoot sc </> "xdg"
      createDirectoryIfMissing True (xdg </> "claude")
      void (withClaudeOnly sc)
      (_, warnings) <- toolFolders (bareEnv sc) {envXdgConfigHome = Just xdg}
      warnings `shouldBe` []

  it "doesn't warn when CLAUDE_CONFIG_DIR is set" $
    withScene $ \sc -> do
      let xdg = scRoot sc </> "xdg"
          cfg = scRoot sc </> "claude-cfg"
      createDirectoryIfMissing True (xdg </> "claude")
      createDirectoryIfMissing True cfg
      (folders, warnings) <-
        toolFolders (bareEnv sc) {envXdgConfigHome = Just xdg, envClaudeConfigDir = Just cfg}
      warnings `shouldBe` []
      folders `shouldBe` [ToolFolder ClaudeCode (cfg </> "skills")]

  it "doesn't warn when $XDG_CONFIG_HOME has no claude folder" $
    withScene $ \sc -> do
      let xdg = scRoot sc </> "xdg"
      createDirectoryIfMissing True xdg
      toolFolders (bareEnv sc) {envXdgConfigHome = Just xdg} `shouldReturn` ([], [])

  it "finds codex through ~/.codex, installing into ~/.agents/skills" $
    withScene $ \sc -> do
      createDirectoryIfMissing True (home sc </> ".codex")
      toolFolders (bareEnv sc)
        `shouldReturn` ([ToolFolder Codex (home sc </> ".agents" </> "skills")], [])

  it "finds codex through CODEX_HOME, still installing into ~/.agents/skills" $
    withScene $ \sc -> do
      let ch = scRoot sc </> "codex-home"
      createDirectoryIfMissing True ch
      toolFolders (bareEnv sc) {envCodexHome = Just ch}
        `shouldReturn` ([ToolFolder Codex (home sc </> ".agents" </> "skills")], [])

  it "never uses $CODEX_HOME/skills" $
    withScene $ \sc -> do
      let ch = scRoot sc </> "codex-home"
      createDirectoryIfMissing True (ch </> "skills")
      (folders, _) <- toolFolders (bareEnv sc) {envCodexHome = Just ch}
      map folderSkills folders `shouldBe` [codexSkills sc]

  it "lists claude-code before codex" $
    withScene $ \sc -> do
      void (withTools sc)
      toolFolders (bareEnv sc)
        `shouldReturn` ( [ ToolFolder ClaudeCode (claudeSkills sc)
                         , ToolFolder Codex (codexSkills sc)
                         ]
                       , []
                       )

  it "doesn't create any folder" $
    withScene $ \sc -> do
      void (withTools sc)
      void (toolFolders (bareEnv sc))
      doesPathExist (claudeSkills sc) `shouldReturn` False
      doesPathExist (codexSkills sc) `shouldReturn` False

-- ---------------------------------------------------------------------

planSpec :: Spec
planSpec = describe "planInstall" $ do
  describe "what it plans" $ do
    it "plans a stored entry from a url catalog into each tool found" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (warnings, items) <- planOk sc env (req ["official/restate"])
        warnings `shouldBe` []
        map itemName items `shouldBe` ["restate"]
        map planTools items `shouldBe` [[ClaudeCode, Codex]]
        map planFolders items
          `shouldBe` [[claudeSkills sc </> "restate", codexSkills sc </> "restate"]]

    it "takes a bare entry name" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, items) <- planOk sc env (req ["restate"])
        map itemName items `shouldBe` ["restate"]

    it "plans a stored entry from a path catalog" $
      withScene $ \sc -> do
        let dir = scRoot sc </> "plain" </> "local"
            e = stored "mine"
        createDirectoryIfMissing True dir
        forM_ (("catalog.yaml", catalogYaml [e]) : defaultFiles e) $ \(f, c) -> do
          createDirectoryIfMissing True (dir </> reverse (dropWhile (/= '/') (reverse f)))
          writeUtf8 (dir </> f) c
        addPath sc "local" dir
        env <- withTools sc
        (_, items) <- planOk sc env (req ["local/mine"])
        map itemName items `shouldBe` ["mine"]
        map planFolders items `shouldBe` [[claudeSkills sc </> "mine", codexSkills sc </> "mine"]]

    it "plans a referenced entry, fetching upstream" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, items) <- planOk sc env (req ["official/tidy"])
        map itemName items `shouldBe` ["tidy"]

    it "keeps fetched sources under sourcesCache" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- planOk sc env (req ["official/tidy"])
        listDirectory (sourcesCache (scDirs sc)) >>= (`shouldSatisfy` (not . null))

    it "plans a referenced entry again from the cache after upstream is gone" $
      withScene $ \sc -> do
        std <- standard sc
        env <- withTools sc
        _ <- planOk sc env (req ["official/tidy"])
        removePathForcibly (upDir (stUp std))
        (_, items) <- planOk sc env (req ["official/tidy"])
        map itemName items `shouldBe` ["tidy"]

    it "plans several names in one request" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, items) <- planOk sc env (req ["official/restate", "official/slowish"])
        sort (map itemName items) `shouldBe` ["restate", "slowish"]

    it "plans a needs-work entry" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, items) <- planOk sc env (req ["official/slowish"])
        map itemName items `shouldBe` ["slowish"]

    it "accepts a skill whose SKILL.md sets no name" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, stored') <- planOk sc env (req ["official/nameless-stored"])
        map itemName stored' `shouldBe` ["nameless-stored"]
        (_, referenced') <- planOk sc env (req ["official/nameless"])
        map itemName referenced' `shouldBe` ["nameless"]

    it "writes nothing into skills folders, the install record, or the home" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- planOk sc env (req ["official/restate", "official/tidy"])
        doesPathExist (claudeSkills sc) `shouldReturn` False
        doesPathExist (codexSkills sc) `shouldReturn` False
        doesFileExist (installRecordFile (scDirs sc)) `shouldReturn` False
        filesIn (home sc) `shouldReturn` []

  describe "tools" $ do
    it "--tool narrows to that tool" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, items) <- planOk sc env (onTool Codex ["official/restate"])
        map planTools items `shouldBe` [[Codex]]
        map planFolders items `shouldBe` [[codexSkills sc </> "restate"]]

    it "installs only into the tools in works_with" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, items) <- planOk sc env (req ["official/claude-only"])
        map planTools items `shouldBe` [[ClaudeCode]]

    it "installs only into the tools Pantry found" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["official/restate"])
        map planTools items `shouldBe` [[ClaudeCode]]

    it "passes the ClaudeXdgOnly warning through and plans codex" $
      withScene $ \sc -> do
        void (standard sc)
        let xdg = scRoot sc </> "xdg"
        createDirectoryIfMissing True (xdg </> "claude")
        createDirectoryIfMissing True (home sc </> ".codex")
        (warnings, items) <- planOk sc (bareEnv sc) {envXdgConfigHome = Just xdg} (req ["official/restate"])
        warnings `shouldBe` [ClaudeXdgOnly]
        map planTools items `shouldBe` [[Codex]]

    it "reports DoesntWorkWith when --tool isn't in works_with" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (onTool Codex ["official/claude-only"])
          `shouldReturn` [DoesntWorkWith "official/claude-only" Codex]

    it "reports CantInstallInto for --tool cursor" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (onTool Cursor ["official/cursory"])
          `shouldReturn` [CantInstallInto Cursor]

    it "reports NoTool when no tool is found" $
      withScene $ \sc -> do
        void (standard sc)
        planProblems sc (bareEnv sc) (req ["official/restate"])
          `shouldReturn` [NoTool "official/restate"]

    it "reports NoTool when none of the tools found is in works_with" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        createDirectoryIfMissing True (home sc </> ".codex")
        -- Both found, but the entry works only with cursor.
        planProblems sc env (req ["official/cursor-only"])
          `shouldReturn` [NoTool "official/cursor-only"]

    it "reports NoTool when --tool names a tool Pantry didn't find" $
      withScene $ \sc -> do
        -- SPEC GAP: "--tool TOOL installs into that tool only", so a tool
        -- Pantry doesn't find leaves no tool to install into.
        void (standard sc)
        env <- withClaudeOnly sc
        planProblems sc env (onTool Codex ["official/restate"])
          `shouldReturn` [NoTool "official/restate"]

  describe "problems with the entry" $ do
    it "reports IsPlanned" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["official/planned-thing"])
          `shouldReturn` [IsPlanned "official/planned-thing"]

    it "reports NotASkill with the type" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["official/agenty"])
          `shouldReturn` [NotASkill "official/agenty" Agent]

    it "reports NoSkillMd for a referenced folder without SKILL.md" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["official/noskill"])
          `shouldReturn` [NoSkillMd "official/noskill"]

    it "reports NameMismatch with the name in SKILL.md" $
      withScene $ \sc -> do
        -- SPEC GAP: the first field is CATALOG/ENTRY, like the other
        -- problems, although the haddock says "the entry's name".
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["official/mismatch"])
          `shouldReturn` [NameMismatch "official/mismatch" "other"]

    it "reports NoLicense with source.path when no folder up to the root has one" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["official/nolic"])
          `shouldReturn` [NoLicense "official/nolic" "vendor/lone/skills/nolic"]

  describe "requires" $ do
    it "reports MissingRequires for each tool" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        ps <- planProblems sc env (req ["official/needy"])
        ps
          `shouldMatchList` [ MissingRequires "official/needy" ClaudeCode ["restate"]
                            , MissingRequires "official/needy" Codex ["restate"]
                            ]

    it "lists every missing entry, bare" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (onTool ClaudeCode ["official/needy2"]) >>= \case
          [MissingRequires n t missing] -> do
            n `shouldBe` "official/needy2"
            t `shouldBe` ClaudeCode
            sort missing `shouldBe` ["claude-only", "restate"]
          other -> expectationFailure ("unexpected: " <> show other)

    it "accepts requires named in the same request" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        (_, items) <- planOk sc env (req ["official/needy", "official/restate"])
        sort (map itemName items) `shouldBe` ["needy", "restate"]

    it "accepts requires installed earlier for the same tools" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        (_, items) <- planOk sc env (req ["official/needy"])
        map itemName items `shouldBe` ["needy"]

    it "wants the requirement installed for the same tool, not another" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- installOk sc env (onTool ClaudeCode ["official/restate"])
        planProblems sc env (req ["official/needy"])
          `shouldReturn` [MissingRequires "official/needy" Codex ["restate"]]

  describe "existing folders" $ do
    it "reports FolderNotOurs when the folder exists and isn't in the record" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        let folder = claudeSkills sc </> "restate"
        createDirectoryIfMissing True folder
        writeUtf8 (folder </> "mine.txt") "mine\n"
        planProblems sc env (req ["official/restate"]) `shouldReturn` [FolderNotOurs folder]

    it "plans over a folder it doesn't own with --force" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        let folder = claudeSkills sc </> "restate"
        createDirectoryIfMissing True folder
        writeUtf8 (folder </> "mine.txt") "mine\n"
        (_, items) <- planOk sc env (forced ["official/restate"])
        map itemName items `shouldBe` ["restate"]

    it "reports FolderChanged when an installed file was edited" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        let folder = claudeSkills sc </> "restate"
        writeUtf8 (folder </> "SKILL.md") "edited\n"
        planProblems sc env (req ["official/restate"]) `shouldReturn` [FolderChanged folder]

    it "plans over a changed folder with --force" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        writeUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") "edited\n"
        (_, items) <- planOk sc env (forced ["official/restate"])
        map itemName items `shouldBe` ["restate"]

    it "plans a reinstall over an unchanged install" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        (_, items) <- planOk sc env (req ["official/restate"])
        map itemName items `shouldBe` ["restate"]

  describe "lookup and load failures" $ do
    it "reports LookupFailed NoEntry for an unknown entry" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["nope"]) `shouldReturn` [LookupFailed "nope" NoEntry]

    it "reports LookupFailed NoCatalog for an unknown catalog" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["ghost/restate"])
          `shouldReturn` [LookupFailed "ghost/restate" (NoCatalog "ghost")]

    it "reports LookupFailed Ambiguous for a bare name two catalogs have" $
      withScene $ \sc -> do
        void (standard sc)
        void (addCat sc "extra" [stored "restate"] [])
        env <- withTools sc
        planProblems sc env (req ["restate"]) >>= \case
          [LookupFailed "restate" (Ambiguous es)] ->
            map (refName . entryCatalog) es `shouldBe` ["extra", "official"]
          other -> expectationFailure ("unexpected: " <> show other)

    it "reports LoadFailed when the subscriptions file has problems" $
      withScene $ \sc -> do
        env <- withTools sc
        writeUtf8 (dirsSubscriptions (scDirs sc)) "format: 1\nbogus: true\ncatalogs: {}\n"
        planProblems sc env (req ["restate"]) >>= \case
          [LoadFailed (SubscriptionsProblems _)] -> pure ()
          other -> expectationFailure ("unexpected: " <> show other)

    it "reports every problem across several names" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        ps <-
          planProblems
            sc
            env
            (req ["official/planned-thing", "official/agenty", "nope", "official/mismatch", "official/restate"])
        ps
          `shouldMatchList` [ IsPlanned "official/planned-thing"
                            , NotASkill "official/agenty" Agent
                            , LookupFailed "nope" NoEntry
                            , NameMismatch "official/mismatch" "other"
                            ]

    it "reports several problems of one entry's folders" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        createDirectoryIfMissing True (claudeSkills sc </> "restate")
        createDirectoryIfMissing True (codexSkills sc </> "restate")
        ps <- planProblems sc env (req ["official/restate"])
        ps
          `shouldMatchList` [ FolderNotOurs (claudeSkills sc </> "restate")
                            , FolderNotOurs (codexSkills sc </> "restate")
                            ]

  describe "fetching" $ do
    it "reports FetchFailed when the upstream repo doesn't exist" $
      withScene $ \sc -> do
        let missing = upstreamUrl (scRoot sc </> "repos" </> "gone")
        void (addCat sc "official" [referenced "broken" missing "x/y" "37a77f767cd0a409a746e00bff005f6a9166d218"] [])
        env <- withTools sc
        planProblems sc env (req ["official/broken"]) >>= \case
          [FetchFailed "official/broken" (GitFailed _)] -> pure ()
          other -> expectationFailure ("unexpected: " <> show other)

    it "reports FetchFailed when the commit isn't in the upstream repo" $
      withScene $ \sc -> do
        up <- mkUpstream sc
        void (addCat sc "official" [referenced "lost" (upstreamUrl (upDir up)) "vendor/pack/skills/tidy" "37a77f767cd0a409a746e00bff005f6a9166d218"] [])
        env <- withTools sc
        planProblems sc env (req ["official/lost"]) >>= \case
          [FetchFailed "official/lost" _] -> pure ()
          other -> expectationFailure ("unexpected: " <> show other)

-- ---------------------------------------------------------------------

runSpec :: Spec
runSpec = describe "runInstall" $ do
  it "copies a stored entry's files into each tool's folder" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      forM_ [claudeSkills sc, codexSkills sc] $ \skills -> do
        let folder = skills </> "restate"
        filesIn folder `shouldReturn` ["LICENSE", "SKILL.md", "refs/guide.md"]
        readUtf8 (folder </> "SKILL.md") `shouldReturn` skillMd "restate"
        readUtf8 (folder </> "refs" </> "guide.md") `shouldReturn` guide

  it "creates the skills folder when it's missing" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      doesPathExist (claudeSkills sc) `shouldReturn` False
      _ <- installOk sc env (req ["official/restate"])
      doesDirectoryExist (claudeSkills sc </> "restate") `shouldReturn` True

  it "leaves nothing but the installed folder in the skills folder" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      -- The copy happens beside the target, so no leftovers.
      listDirectory (claudeSkills sc) `shouldReturn` ["restate"]

  it "copies the entry's own LICENSE for a stored entry" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      readUtf8 (claudeSkills sc </> "restate" </> "LICENSE") `shouldReturn` mit

  it "copies a stored entry from a path catalog as the directory is now" $
    withScene $ \sc -> do
      let dir = scRoot sc </> "plain" </> "local"
          e = stored "mine"
      createDirectoryIfMissing True (dir </> "components" </> "mine")
      writeUtf8 (dir </> "catalog.yaml") (catalogYaml [e])
      writeUtf8 (dir </> "components" </> "mine" </> "LICENSE") mit
      writeUtf8 (dir </> "components" </> "mine" </> "SKILL.md") (skillMd "mine")
      addPath sc "local" dir
      env <- withClaudeOnly sc
      -- An edit after adding the catalog is picked up: path catalogs are
      -- read as they are now.
      writeUtf8 (dir </> "components" </> "mine" </> "extra.md") "late\n"
      _ <- installOk sc env (req ["local/mine"])
      readUtf8 (claudeSkills sc </> "mine" </> "extra.md") `shouldReturn` "late\n"

  it "installs a referenced entry at its commit, not the latest, with the ancestor's license as LICENSE" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/tidy"])
      let folder = claudeSkills sc </> "tidy"
      filesIn folder `shouldReturn` ["LICENSE", "SKILL.md", "notes.md", "sub/extra.md"]
      readUtf8 (folder </> "SKILL.md") `shouldReturn` tidyMd "c1"
      readUtf8 (folder </> "LICENSE") `shouldReturn` "Pack license\n"

  it "copies nothing else when the folder holds a license file" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/owned"])
      filesIn (claudeSkills sc </> "owned") `shouldReturn` ["LICENSE.md", "SKILL.md"]

  it "copies the nearest license file above the folder, as LICENSE" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/near"])
      let folder = claudeSkills sc </> "near"
      filesIn folder `shouldReturn` ["LICENSE", "SKILL.md"]
      readUtf8 (folder </> "LICENSE") `shouldReturn` "Near license\n"

  it "returns one Installed per entry and tool, with sha256 hashes of every file" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withTools sc
      installed <- installOk sc env (req ["official/restate"])
      let files =
            Map.fromList
              [("LICENSE", shaMit), ("SKILL.md", shaRestateSkill), ("refs/guide.md", shaGuide)]
      installed
        `shouldMatchList` [ Installed "restate" "official" (Just (stCommit std)) ClaudeCode (claudeSkills sc </> "restate") files
                          , Installed "restate" "official" (Just (stCommit std)) Codex (codexSkills sc </> "restate") files
                          ]

  it "hashes the referenced entry's files as installed, with the copied license" $
    withScene $ \sc -> do
      std <- standard sc
      env <- withClaudeOnly sc
      installed <- installOk sc env (req ["official/tidy"])
      installed
        `shouldBe` [ Installed
                       "tidy"
                       "official"
                       (Just (stCommit std))
                       ClaudeCode
                       (claudeSkills sc </> "tidy")
                       ( Map.fromList
                           [ ("LICENSE", shaPackLicense)
                           , ("SKILL.md", shaTidySkillC1)
                           , ("notes.md", shaTidyNotes)
                           , ("sub/extra.md", shaNested)
                           ]
                       )
                   ]

  it "records every hash as 64 lowercase hex digits" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      installed <- installOk sc env (req ["official/restate", "official/tidy"])
      forM_ installed $ \i ->
        forM_ (Map.elems (installedFiles i)) (`shouldSatisfy` isHex64)

  it "records no catalog commit for a path catalog" $
    withScene $ \sc -> do
      let dir = scRoot sc </> "plain" </> "local"
          e = stored "mine"
      createDirectoryIfMissing True (dir </> "components" </> "mine")
      writeUtf8 (dir </> "catalog.yaml") (catalogYaml [e])
      writeUtf8 (dir </> "components" </> "mine" </> "LICENSE") mit
      writeUtf8 (dir </> "components" </> "mine" </> "SKILL.md") (skillMd "mine")
      addPath sc "local" dir
      env <- withClaudeOnly sc
      installed <- installOk sc env (req ["local/mine"])
      map installedCatalogCommit installed `shouldBe` [Nothing]
      map installedCatalog installed `shouldBe` ["local"]

  it "writes the install record" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      doesFileExist (installRecordFile (scDirs sc)) `shouldReturn` True

  it "keeps the records of earlier installs" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      _ <- installOk sc env (req ["official/slowish"])
      installs <- readInstalls (scDirs sc)
      sort (map installedEntry installs) `shouldBe` ["restate", "restate", "slowish", "slowish"]

  it "reinstalls over an unchanged earlier install without duplicating the record" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      first <- installOk sc env (req ["official/restate"])
      second <- installOk sc env (req ["official/restate"])
      second `shouldMatchList` first
      readInstalls (scDirs sc) >>= (`shouldMatchList` first)

  it "installs only the new tool when another tool already has it" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (onTool ClaudeCode ["official/restate"])
      _ <- installOk sc env (req ["official/restate"])
      installs <- readInstalls (scDirs sc)
      sort (map (show . installedTool) installs) `shouldBe` sort [show ClaudeCode, show Codex]

  it "replaces a folder it doesn't own with --force, dropping the old files" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      let folder = claudeSkills sc </> "restate"
      createDirectoryIfMissing True folder
      writeUtf8 (folder </> "mine.txt") "mine\n"
      _ <- installOk sc env (forced ["official/restate"])
      filesIn folder `shouldReturn` ["LICENSE", "SKILL.md", "refs/guide.md"]

  it "replaces a changed install with --force" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      let folder = claudeSkills sc </> "restate"
      writeUtf8 (folder </> "SKILL.md") "edited\n"
      writeUtf8 (folder </> "added.txt") "added\n"
      installed <- installOk sc env (forced ["official/restate"])
      readUtf8 (folder </> "SKILL.md") `shouldReturn` skillMd "restate"
      filesIn folder `shouldReturn` ["LICENSE", "SKILL.md", "refs/guide.md"]
      map (Map.lookup "SKILL.md" . installedFiles) installed `shouldBe` [Just shaRestateSkill]

-- ---------------------------------------------------------------------

readInstallsSpec :: Spec
readInstallsSpec = describe "readInstalls" $ do
  it "is empty when there is no install record" $
    withScene $ \sc ->
      readInstalls (scDirs sc) `shouldReturn` []

  it "round-trips what runInstall returned" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      installed <- installOk sc env (req ["official/restate", "official/tidy"])
      readInstalls (scDirs sc) >>= (`shouldMatchList` installed)

  it "reads a record written by hand, in the format of docs/installs.md" $
    withScene $ \sc -> do
      let file = installRecordFile (scDirs sc)
          hash = Text.replicate 64 "a"
      createDirectoryIfMissing True (scRoot sc </> "state" </> "pantry")
      writeUtf8 file $
        Text.unlines
          [ "format: 1"
          , "installs:"
          , "  - entry: restate"
          , "    catalog: official"
          , "    catalog_commit: cec90769d138b1fedc12e12530c281c6477fe295"
          , "    tool: claude-code"
          , "    folder: /home/you/.claude/skills/restate"
          , "    files:"
          , "      LICENSE: " <> hash
          , "      SKILL.md: " <> hash
          , "  - entry: mine"
          , "    catalog: local"
          , "    tool: codex"
          , "    folder: /home/you/.agents/skills/mine"
          , "    files:"
          , "      SKILL.md: " <> hash
          ]
      readInstalls (scDirs sc)
        `shouldReturn` [ Installed "restate" "official" (Just "cec90769d138b1fedc12e12530c281c6477fe295") ClaudeCode "/home/you/.claude/skills/restate" (Map.fromList [("LICENSE", hash), ("SKILL.md", hash)])
                       , Installed "mine" "local" Nothing Codex "/home/you/.agents/skills/mine" (Map.fromList [("SKILL.md", hash)])
                       ]

-- ---------------------------------------------------------------------

uninstallSpec :: Spec
uninstallSpec = describe "uninstall" $ do
  it "removes the folder and the record entry" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      r <- uninstallOk sc (ureq ["official/restate"])
      r `shouldBe` [Uninstalled "official/restate" [ClaudeCode]]
      doesPathExist (claudeSkills sc </> "restate") `shouldReturn` False
      readInstalls (scDirs sc) `shouldReturn` []

  it "removes from every tool and accepts a bare name" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      uninstallOk sc (ureq ["restate"]) >>= \case
        [Uninstalled n tools] -> do
          n `shouldBe` "official/restate"
          tools `shouldMatchList` [ClaudeCode, Codex]
        other -> expectationFailure ("unexpected: " <> show other)
      doesPathExist (claudeSkills sc </> "restate") `shouldReturn` False
      doesPathExist (codexSkills sc </> "restate") `shouldReturn` False

  it "removes only what it installed" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      let other = claudeSkills sc </> "other-skill"
      createDirectoryIfMissing True other
      writeUtf8 (other </> "SKILL.md") "x\n"
      _ <- uninstallOk sc (ureq ["restate"])
      doesFileExist (other </> "SKILL.md") `shouldReturn` True

  it "works after the catalog was removed" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      removeCatalog (scDirs sc) "official" `shouldReturn` Right ()
      r <- uninstallOk sc (ureq ["official/restate"])
      r `shouldBe` [Uninstalled "official/restate" [ClaudeCode]]
      doesPathExist (claudeSkills sc </> "restate") `shouldReturn` False

  it "--tool narrows to that tool, keeping the other's folder and record" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      r <- uninstallOk sc (ureq ["restate"]) {uninstallTool = Just Codex}
      r `shouldBe` [Uninstalled "official/restate" [Codex]]
      doesPathExist (codexSkills sc </> "restate") `shouldReturn` False
      doesDirectoryExist (claudeSkills sc </> "restate") `shouldReturn` True
      map installedTool <$> readInstalls (scDirs sc) `shouldReturn` [ClaudeCode]

  it "reports NotInstalled for a name that was never installed" $
    withScene $ \sc -> do
      void (standard sc)
      uninstallProblems sc (ureq ["official/restate"])
        `shouldReturn` [NotInstalled "official/restate" Nothing]

  it "reports NotInstalled with the tool when only another tool has it" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (onTool ClaudeCode ["official/restate"])
      uninstallProblems sc (ureq ["restate"]) {uninstallTool = Just Codex}
        `shouldReturn` [NotInstalled "restate" (Just Codex)]
      doesDirectoryExist (claudeSkills sc </> "restate") `shouldReturn` True

  it "reports AmbiguousInstall for a bare name installed from two catalogs, sorted" $
    withScene $ \sc -> do
      void (standard sc)
      void (addCat sc "extra" [stored "restate"] [])
      env <- withTools sc
      -- A folder holds one install, so the two go to different tools.
      _ <- installOk sc env (onTool ClaudeCode ["official/restate"])
      _ <- installOk sc env (onTool Codex ["extra/restate"])
      uninstallProblems sc (ureq ["restate"])
        `shouldReturn` [AmbiguousInstall "restate" ["extra/restate", "official/restate"]]

  it "removes the entry named with CATALOG/ENTRY when the bare name is ambiguous" $
    withScene $ \sc -> do
      void (standard sc)
      void (addCat sc "extra" [stored "restate"] [])
      env <- withTools sc
      _ <- installOk sc env (onTool ClaudeCode ["official/restate"])
      _ <- installOk sc env (onTool Codex ["extra/restate"])
      r <- uninstallOk sc (ureq ["official/restate"])
      r `shouldBe` [Uninstalled "official/restate" [ClaudeCode]]
      map installedCatalog <$> readInstalls (scDirs sc) `shouldReturn` ["extra"]

  describe "when the folder differs from the record" $ do
    it "lists changed, added, and deleted files sorted by path, and removes nothing" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        let folder = claudeSkills sc </> "restate"
        writeUtf8 (folder </> "SKILL.md") "edited\n"
        writeUtf8 (folder </> "extra.txt") "added\n"
        removeFile (folder </> "refs" </> "guide.md")
        uninstallProblems sc (ureq ["official/restate"])
          `shouldReturn` [ FolderDiffers
                             folder
                             [FileChanged "SKILL.md", FileAdded "extra.txt", FileDeleted "refs/guide.md"]
                         ]
        doesFileExist (folder </> "SKILL.md") `shouldReturn` True
        doesFileExist (folder </> "extra.txt") `shouldReturn` True
        length <$> readInstalls (scDirs sc) `shouldReturn` 1

    it "reports a file added in a new subfolder with its relative path" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        let folder = claudeSkills sc </> "restate"
        createDirectoryIfMissing True (folder </> "new")
        writeUtf8 (folder </> "new" </> "f.txt") "x\n"
        uninstallProblems sc (ureq ["restate"])
          `shouldReturn` [FolderDiffers folder [FileAdded "new/f.txt"]]

    it "removes the folder anyway with --force" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        let folder = claudeSkills sc </> "restate"
        writeUtf8 (folder </> "SKILL.md") "edited\n"
        r <- uninstallOk sc (ureq ["restate"]) {uninstallForce = True}
        r `shouldBe` [Uninstalled "official/restate" [ClaudeCode]]
        doesPathExist folder `shouldReturn` False
        readInstalls (scDirs sc) `shouldReturn` []

    it "removes nothing from the other tool either" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        writeUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") "edited\n"
        ps <- uninstallProblems sc (ureq ["restate"])
        length ps `shouldBe` 1
        doesDirectoryExist (codexSkills sc </> "restate") `shouldReturn` True
        length <$> readInstalls (scDirs sc) `shouldReturn` 2

  describe "when the folder is already gone" $ do
    it "just drops the record entry" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        removePathForcibly (claudeSkills sc </> "restate")
        r <- uninstallOk sc (ureq ["official/restate"])
        -- SPEC GAP: the usual line, so the tool is listed.
        r `shouldBe` [Uninstalled "official/restate" [ClaudeCode]]
        readInstalls (scDirs sc) `shouldReturn` []

  describe "across several names" $ do
    it "removes nothing when one name has a problem" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate", "official/tidy"])
        writeUtf8 (claudeSkills sc </> "tidy" </> "SKILL.md") "edited\n"
        ps <- uninstallProblems sc (ureq ["restate", "tidy"])
        ps `shouldBe` [FolderDiffers (claudeSkills sc </> "tidy") [FileChanged "SKILL.md"]]
        doesDirectoryExist (claudeSkills sc </> "restate") `shouldReturn` True
        length <$> readInstalls (scDirs sc) `shouldReturn` 2

    it "removes nothing when one name isn't installed" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        uninstallProblems sc (ureq ["restate", "nope"])
          `shouldReturn` [NotInstalled "nope" Nothing]
        doesDirectoryExist (claudeSkills sc </> "restate") `shouldReturn` True
        length <$> readInstalls (scDirs sc) `shouldReturn` 1

    it "reports every problem" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate", "official/tidy"])
        writeUtf8 (claudeSkills sc </> "tidy" </> "SKILL.md") "edited\n"
        ps <- uninstallProblems sc (ureq ["nope", "tidy", "restate", "also-nope"])
        ps
          `shouldMatchList` [ NotInstalled "nope" Nothing
                            , NotInstalled "also-nope" Nothing
                            , FolderDiffers (claudeSkills sc </> "tidy") [FileChanged "SKILL.md"]
                            ]

    it "removes every name when all are fine" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate", "official/tidy"])
        r <- uninstallOk sc (ureq ["restate", "tidy"])
        map (\(Uninstalled n _) -> n) r `shouldMatchList` ["official/restate", "official/tidy"]
        readInstalls (scDirs sc) `shouldReturn` []

-- ---------------------------------------------------------------------

renderSpec :: Spec
renderSpec = describe "renderPlan" $ do
  it "renders a stored entry with two tools" $
    withScene $ \sc -> do
      std <- standard sc
      e <- entryOf sc "official/restate"
      let item = PlanItem e [claudeSkills sc </> "restate", codexSkills sc </> "restate"] [ClaudeCode, Codex]
      -- SPEC GAP: every line ends with a newline, and nothing else
      -- precedes or follows the block.
      renderPlan [item]
        `shouldBe` Text.unlines
          [ "install official/restate"
          , "  from: the catalog official at " <> Text.take 7 (stCommit std) <> ", components/restate"
          , "  into: " <> Text.pack (claudeSkills sc </> "restate") <> " (claude-code)"
          , "        " <> Text.pack (codexSkills sc </> "restate") <> " (codex)"
          ]

  it "renders a stored entry with one tool" $
    withScene $ \sc -> do
      std <- standard sc
      e <- entryOf sc "official/claude-only"
      let item = PlanItem e [claudeSkills sc </> "claude-only"] [ClaudeCode]
      renderPlan [item]
        `shouldBe` Text.unlines
          [ "install official/claude-only"
          , "  from: the catalog official at " <> Text.take 7 (stCommit std) <> ", components/claude-only"
          , "  into: " <> Text.pack (claudeSkills sc </> "claude-only") <> " (claude-code)"
          ]

  it "renders a referenced entry as REPO PATH at COMMIT7" $
    withScene $ \sc -> do
      std <- standard sc
      e <- entryOf sc "official/tidy"
      let item = PlanItem e [claudeSkills sc </> "tidy"] [ClaudeCode]
      renderPlan [item]
        `shouldBe` Text.unlines
          [ "install official/tidy"
          , "  from: " <> upstreamUrl (upDir (stUp std)) <> " vendor/pack/skills/tidy at " <> Text.take 7 (upC1 (stUp std))
          , "  into: " <> Text.pack (claudeSkills sc </> "tidy") <> " (claude-code)"
          ]

  it "renders a path catalog as the catalog NAME in DIR, PATH" $
    withScene $ \sc -> do
      let dir = scRoot sc </> "plain" </> "local"
          ent = stored "mine"
      createDirectoryIfMissing True (dir </> "components" </> "mine")
      writeUtf8 (dir </> "catalog.yaml") (catalogYaml [ent])
      writeUtf8 (dir </> "components" </> "mine" </> "LICENSE") mit
      writeUtf8 (dir </> "components" </> "mine" </> "SKILL.md") (skillMd "mine")
      addPath sc "local" dir
      e <- entryOf sc "local/mine"
      let item = PlanItem e [claudeSkills sc </> "mine"] [ClaudeCode]
      renderPlan [item]
        `shouldBe` Text.unlines
          [ "install local/mine"
          , "  from: the catalog local in " <> Text.pack dir <> ", components/mine"
          , "  into: " <> Text.pack (claudeSkills sc </> "mine") <> " (claude-code)"
          ]

  it "adds a caveats line for a needs-work entry" $
    withScene $ \sc -> do
      std <- standard sc
      e <- entryOf sc "official/slowish"
      let item = PlanItem e [claudeSkills sc </> "slowish"] [ClaudeCode]
      -- SPEC GAP: the line is indented like the others and reads
      -- "  caveats: TEXT".
      renderPlan [item]
        `shouldBe` Text.unlines
          [ "install official/slowish"
          , "  from: the catalog official at " <> Text.take 7 (stCommit std) <> ", components/slowish"
          , "  into: " <> Text.pack (claudeSkills sc </> "slowish") <> " (claude-code)"
          , "  caveats: Slow on big repos."
          ]

  it "has no caveats line for a ready entry" $
    withScene $ \sc -> do
      void (standard sc)
      e <- entryOf sc "official/restate"
      let item = PlanItem e [claudeSkills sc </> "restate"] [ClaudeCode]
      renderPlan [item] `shouldSatisfy` (not . Text.isInfixOf "caveats:")

  it "renders one block per entry" $
    withScene $ \sc -> do
      void (standard sc)
      a <- entryOf sc "official/restate"
      b <- entryOf sc "official/slowish"
      let ia = PlanItem a [claudeSkills sc </> "restate"] [ClaudeCode]
          ib = PlanItem b [claudeSkills sc </> "slowish"] [ClaudeCode]
          out = renderPlan [ia, ib]
      -- SPEC GAP: how blocks are separated isn't specified, so each
      -- block must appear whole, in order.
      out `shouldSatisfy` Text.isInfixOf (renderPlan [ia])
      out `shouldSatisfy` Text.isInfixOf (renderPlan [ib])
      fst (Text.breakOn "install official/slowish" out) `shouldSatisfy` Text.isInfixOf "install official/restate"

  it "renders nothing for an empty plan" $
    renderPlan [] `shouldBe` ""

-- ---------------------------------------------------------------------
-- Symlinks, duplicates, other catalogs' folders, failed copies

-- | A repo like 'mkRepo', then symlinks @(link, target)@ committed on top.
-- Returns the repo and the commit that holds the links.
mkLinkedRepo :: Sc -> FilePath -> [(FilePath, Text)] -> [(FilePath, FilePath)] -> IO (FilePath, Text)
mkLinkedRepo sc name files links = do
  (dir, _) <- mkRepo sc name files
  forM_ links $ \(link, target) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> link))
    createFileLink target (dir </> link)
  void (git dir ["add", "-A"])
  void (git dir ["commit", "-q", "-m", "links"])
  commit <- Text.strip . Text.pack <$> git dir ["rev-parse", "HEAD"]
  pure (dir, commit)

-- | The skill files an upstream folder needs.
skillFilesAt :: FilePath -> Text -> [(FilePath, Text)]
skillFilesAt base n = [(base </> "SKILL.md", skillMd n), (base </> "LICENSE", mit)]

-- | A catalog @official@ with one referenced entry @linky@ whose upstream
-- folder, @skills/linky@, holds the given links.
linkyScene :: Sc -> [(FilePath, FilePath)] -> IO ()
linkyScene sc links = do
  (dir, commit) <- mkLinkedRepo sc "linky-up" (skillFilesAt "skills/linky" "linky") [("skills/linky" </> l, t) | (l, t) <- links]
  void (addCat sc "official" [referenced "linky" (upstreamUrl dir) "skills/linky" commit] [])

canRead :: FilePath -> IO Bool
canRead file = do
  r <- try (ByteString.readFile file) :: IO (Either SomeException ByteString.ByteString)
  pure (either (const False) (const True) r)

noInstallsAnywhere :: Sc -> IO ()
noInstallsAnywhere sc = do
  doesPathExist (claudeSkills sc) `shouldReturn` False
  doesPathExist (codexSkills sc) `shouldReturn` False
  readInstalls (scDirs sc) `shouldReturn` []

hardeningSpec :: Spec
hardeningSpec = describe "hardening" $ do
  describe "symlinks" $ do
    it "reports HasSymlink for a referenced entry whose upstream folder holds a symlink, copying nothing" $
      withScene $ \sc -> do
        linkyScene sc [("notes.md", "SKILL.md")]
        env <- withTools sc
        planProblems sc env (req ["official/linky"])
          `shouldReturn` [HasSymlink "official/linky" "notes.md"]
        noInstallsAnywhere sc

    it "reports the link's path inside the folder when it is nested" $
      withScene $ \sc -> do
        linkyScene sc [("sub/deep/l.md", "../../../SKILL.md")]
        env <- withClaudeOnly sc
        planProblems sc env (req ["official/linky"])
          `shouldReturn` [HasSymlink "official/linky" "sub/deep/l.md"]

    it "reports a link that points outside the repository" $
      withScene $ \sc -> do
        linkyScene sc [("key", "/etc/hosts")]
        env <- withClaudeOnly sc
        planProblems sc env (req ["official/linky"])
          `shouldReturn` [HasSymlink "official/linky" "key"]

    it "reports a dangling link at plan time" $
      withScene $ \sc -> do
        linkyScene sc [("gone.md", "nowhere.md")]
        env <- withClaudeOnly sc
        planProblems sc env (req ["official/linky"])
          `shouldReturn` [HasSymlink "official/linky" "gone.md"]

    it "reports a link to a directory" $
      withScene $ \sc -> do
        linkyScene sc [("alias", ".")]
        env <- withClaudeOnly sc
        planProblems sc env (req ["official/linky"])
          `shouldReturn` [HasSymlink "official/linky" "alias"]

    it "still refuses with --force" $
      withScene $ \sc -> do
        linkyScene sc [("notes.md", "SKILL.md")]
        env <- withClaudeOnly sc
        planProblems sc env (forced ["official/linky"])
          `shouldReturn` [HasSymlink "official/linky" "notes.md"]

    it "reports source.path when a link is on the way to the folder" $
      withScene $ \sc -> do
        (dir, commit) <-
          mkLinkedRepo sc "way-up" (skillFilesAt "real/linky" "linky") [("skills", "real")]
        void (addCat sc "official" [referenced "linky" (upstreamUrl dir) "skills/linky" commit] [])
        env <- withClaudeOnly sc
        planProblems sc env (req ["official/linky"]) >>= \case
          [HasSymlink "official/linky" p] -> p `shouldBe` "skills/linky"
          other -> expectationFailure ("unexpected: " <> show other)
        noInstallsAnywhere sc

    it "skips a path catalog whose stored entry holds a symlink, and keeps installing from the others" $
      withScene $ \sc -> do
        void (standard sc)
        let dir = scRoot sc </> "plain" </> "local"
            e = stored "mine"
        forM_ (("catalog.yaml", catalogYaml [e]) : defaultFiles e) $ \(f, c) -> do
          createDirectoryIfMissing True (takeDirectory (dir </> f))
          writeUtf8 (dir </> f) c
        addPath sc "local" dir
        -- Added while clean; the link comes after, as an edit would.
        createFileLink "SKILL.md" (dir </> "components" </> "mine" </> "link.md")
        env <- withClaudeOnly sc
        planProblems sc env (req ["local/mine"]) >>= \case
          [LookupFailed "local/mine" _] -> pure ()
          other -> expectationFailure ("unexpected: " <> show other)
        (_, items) <- planOk sc env (req ["official/restate"])
        map itemName items `shouldBe` ["restate"]
        doesPathExist (claudeSkills sc </> "mine") `shouldReturn` False

    it "skips a path catalog whose stored entry holds a dangling symlink" $
      withScene $ \sc -> do
        let dir = scRoot sc </> "plain" </> "local"
            e = stored "mine"
        forM_ (("catalog.yaml", catalogYaml [e]) : defaultFiles e) $ \(f, c) -> do
          createDirectoryIfMissing True (takeDirectory (dir </> f))
          writeUtf8 (dir </> f) c
        addPath sc "local" dir
        createFileLink "nowhere" (dir </> "components" </> "mine" </> "dangling")
        env <- withClaudeOnly sc
        planProblems sc env (req ["local/mine"]) >>= \case
          [LookupFailed "local/mine" _] -> pure ()
          other -> expectationFailure ("unexpected: " <> show other)

  describe "source.path ." $ do
    it "installs the whole upstream repository without .git" $
      withScene $ \sc -> do
        (dir, commit) <-
          mkRepo
            sc
            "whole"
            [ ("SKILL.md", skillMd "dotty")
            , ("LICENSE", mit)
            , ("refs/a.md", "a\n")
            , ("scripts/run/b.sh", "b\n")
            ]
        void (addCat sc "official" [referenced "dotty" (upstreamUrl dir) "." commit] [])
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/dotty"])
        let folder = claudeSkills sc </> "dotty"
        filesIn folder `shouldReturn` ["LICENSE", "SKILL.md", "refs/a.md", "scripts/run/b.sh"]
        doesPathExist (folder </> ".git") `shouldReturn` False
        listDirectory (claudeSkills sc) `shouldReturn` ["dotty"]

    it "installs the commit named, not the latest" $
      withScene $ \sc -> do
        (dir, commit) <- mkRepo sc "whole" [("SKILL.md", skillMd "dotty"), ("LICENSE", mit)]
        _ <- commitFiles dir [("later.md", "later\n")]
        void (addCat sc "official" [referenced "dotty" (upstreamUrl dir) "." commit] [])
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/dotty"])
        filesIn (claudeSkills sc </> "dotty") `shouldReturn` ["LICENSE", "SKILL.md"]

    it "records the files without anything from .git" $
      withScene $ \sc -> do
        (dir, commit) <- mkRepo sc "whole" [("SKILL.md", skillMd "dotty"), ("LICENSE", mit)]
        void (addCat sc "official" [referenced "dotty" (upstreamUrl dir) "." commit] [])
        env <- withClaudeOnly sc
        installed <- installOk sc env (req ["official/dotty"])
        map (Map.keys . installedFiles) installed `shouldBe` [["LICENSE", "SKILL.md"]]

    it "reports HasSymlink for a link at the root of the upstream repository" $
      withScene $ \sc -> do
        (dir, commit) <- mkLinkedRepo sc "whole" (skillFilesAt "." "dotty") [("extra.md", "SKILL.md")]
        void (addCat sc "official" [referenced "dotty" (upstreamUrl dir) "." commit] [])
        env <- withClaudeOnly sc
        planProblems sc env (req ["official/dotty"])
          `shouldReturn` [HasSymlink "official/dotty" "extra.md"]

  describe "naming an entry twice" $ do
    it "plans it once for 'good' and 'tc/good'" $
      withScene $ \sc -> do
        void (addCat sc "tc" [stored "good"] [])
        env <- withTools sc
        (_, items) <- planOk sc env (req ["good", "tc/good"])
        map itemName items `shouldBe` ["good"]
        map planFolders items `shouldBe` [[claudeSkills sc </> "good", codexSkills sc </> "good"]]

    it "plans it once in either order" $
      withScene $ \sc -> do
        void (addCat sc "tc" [stored "good"] [])
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["tc/good", "good", "tc/good"])
        map itemName items `shouldBe` ["good"]

    it "installs and records it once per tool" $
      withScene $ \sc -> do
        void (addCat sc "tc" [stored "good"] [])
        env <- withTools sc
        installed <- installOk sc env (req ["good", "tc/good"])
        length installed `shouldBe` 2
        records <- readInstalls (scDirs sc)
        records `shouldMatchList` installed
        map installedFolder records
          `shouldMatchList` [claudeSkills sc </> "good", codexSkills sc </> "good"]

    it "still plans a different entry named beside it" $
      withScene $ \sc -> do
        void (addCat sc "tc" [stored "good", stored "other"] [])
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["good", "tc/good", "tc/other"])
        sort (map itemName items) `shouldBe` ["good", "other"]

  describe "a folder holding the same entry name from another catalog" $ do
    it "reports OtherCatalogFolder" $
      withScene $ \sc -> do
        void (standard sc)
        void (addCat sc "other" [stored "restate"] [])
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        planProblems sc env (req ["other/restate"])
          `shouldReturn` [OtherCatalogFolder (claudeSkills sc </> "restate") "official/restate"]

    it "reports it for each tool's folder" $
      withScene $ \sc -> do
        void (standard sc)
        void (addCat sc "other" [stored "restate"] [])
        env <- withTools sc
        _ <- installOk sc env (req ["official/restate"])
        ps <- planProblems sc env (req ["other/restate"])
        ps
          `shouldMatchList` [ OtherCatalogFolder (claudeSkills sc </> "restate") "official/restate"
                            , OtherCatalogFolder (codexSkills sc </> "restate") "official/restate"
                            ]

    it "plans over it with installForce, and the install then belongs to the other catalog" $
      withScene $ \sc -> do
        void (standard sc)
        void (addCat sc "other" [stored "restate"] [])
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        installed <- installOk sc env (forced ["other/restate"])
        map installedCatalog installed `shouldBe` ["other"]
        map installedCatalog <$> readInstalls (scDirs sc) `shouldReturn` ["other"]

    it "still allows reinstalling the same entry from the same catalog" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        (_, items) <- planOk sc env (req ["official/restate"])
        map itemName items `shouldBe` ["restate"]

  describe "requires" $ do
    let scene sc = do
          void (standard sc)
          void $
            addCat
              sc
              "rq"
              [ (stored "needs-planned") {eRequires = ["pl"]}
              , (stored "needs-agent") {eRequires = ["ag"]}
              , (stored "needs-both") {eRequires = ["pl", "ag"]}
              , (stored "needs-all") {eRequires = ["pl", "ag", "sk"]}
              , planned "pl"
              , (stored "ag") {eType = "agent"}
              , stored "sk"
              ]
              []
    it "doesn't block an install when the required entry is planned" $
      withScene $ \sc -> do
        scene sc
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["rq/needs-planned"])
        map itemName items `shouldBe` ["needs-planned"]

    it "doesn't block an install when the required entry isn't a skill" $
      withScene $ \sc -> do
        scene sc
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["rq/needs-agent"])
        map itemName items `shouldBe` ["needs-agent"]

    it "doesn't block when it requires only planned and non-skill entries" $
      withScene $ \sc -> do
        scene sc
        env <- withTools sc
        (_, items) <- planOk sc env (req ["rq/needs-both"])
        map itemName items `shouldBe` ["needs-both"]

    it "lists only the missing skills when it also requires planned and non-skill entries" $
      withScene $ \sc -> do
        scene sc
        env <- withClaudeOnly sc
        planProblems sc env (req ["rq/needs-all"])
          `shouldReturn` [MissingRequires "rq/needs-all" ClaudeCode ["sk"]]

    it "accepts the required skill named in the same request" $
      withScene $ \sc -> do
        scene sc
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["rq/needs-all", "rq/sk"])
        sort (map itemName items) `shouldBe` ["needs-all", "sk"]

  describe "a copy that fails partway" $ do
    let scene sc = do
          void (standard sc)
          let dir = scRoot sc </> "plain" </> "local"
              es = [stored "aa", stored "bb"]
          forM_ (("catalog.yaml", catalogYaml es) : concatMap defaultFiles es) $ \(f, c) -> do
            createDirectoryIfMissing True (takeDirectory (dir </> f))
            writeUtf8 (dir </> f) c
          writeUtf8 (dir </> "components" </> "bb" </> "secret.md") "secret\n"
          addPath sc "local" dir
          pure (dir </> "components" </> "bb" </> "secret.md")
        -- A file Pantry can plan around but can't read when it copies.
        unreadable file act = do
          void (readProcess "chmod" ["000", file] "")
          readable <- canRead file
          if readable
            then void (readProcess "chmod" ["644", file] "") >> pendingWith "files stay readable here (running as root?)"
            else act `finally` void (readProcess "chmod" ["644", file] "")

    it "installs nothing, leaves no .pantry-tmp-* folder, and keeps the install record" $
      withScene $ \sc -> do
        secret <- scene sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        recorded <- readInstalls (scDirs sc)
        (_, items) <- planOk sc env (req ["local/aa", "local/bb"])
        unreadable secret $ do
          runInstall (scDirs sc) items >>= \case
            Left [CopyFailed _ _] -> pure ()
            other -> expectationFailure ("unexpected: " <> show other)
          listDirectory (claudeSkills sc) `shouldReturn` ["restate"]
          readInstalls (scDirs sc) `shouldReturn` recorded

    it "leaves an existing install of the entry untouched" $
      withScene $ \sc -> do
        secret <- scene sc
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["local/bb"])
        recorded <- readInstalls (scDirs sc)
        (_, items) <- planOk sc env (forced ["local/aa", "local/bb"])
        unreadable secret $ do
          runInstall (scDirs sc) items >>= \case
            Left [CopyFailed _ _] -> pure ()
            other -> expectationFailure ("unexpected: " <> show other)
          listDirectory (claudeSkills sc) `shouldReturn` ["bb"]
          readInstalls (scDirs sc) `shouldReturn` recorded
          readUtf8 (claudeSkills sc </> "bb" </> "SKILL.md") `shouldReturn` skillMd "bb"

  describe "recording installs" $ do
    it "records every install after a successful run" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        installed <- installOk sc env (req ["official/restate", "official/tidy", "official/slowish"])
        length installed `shouldBe` 6
        readInstalls (scDirs sc) >>= (`shouldMatchList` installed)

    it "keeps earlier installs of other folders in the record" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        first <- installOk sc env (req ["official/restate"])
        second <- installOk sc env (req ["official/tidy"])
        readInstalls (scDirs sc) >>= (`shouldMatchList` (first <> second))

uninstallHardeningSpec :: Spec
uninstallHardeningSpec = describe "uninstall of folders with extra content" $ do
  let installed sc = do
        void (standard sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/restate"])
        pure (claudeSkills sc </> "restate")
      isAddedUnderGit = \case
        FileAdded p -> take 5 p == ".git/"
        _ -> False

  it "counts a .git folder created inside as added files, and removes nothing" $
    withScene $ \sc -> do
      folder <- installed sc
      void (git folder ["init", "-q"])
      uninstallProblems sc (ureq ["restate"]) >>= \case
        [FolderDiffers f changes] -> do
          f `shouldBe` folder
          changes `shouldSatisfy` (not . null)
          changes `shouldSatisfy` all isAddedUnderGit
        other -> expectationFailure ("unexpected: " <> show other)
      doesDirectoryExist (folder </> ".git") `shouldReturn` True
      length <$> readInstalls (scDirs sc) `shouldReturn` 1

  it "lists the files of a hand-made .git folder with their relative paths" $
    withScene $ \sc -> do
      folder <- installed sc
      createDirectoryIfMissing True (folder </> ".git" </> "objects")
      writeUtf8 (folder </> ".git" </> "HEAD") "ref: refs/heads/main\n"
      writeUtf8 (folder </> ".git" </> "objects" </> "x") "x\n"
      ps <- uninstallProblems sc (ureq ["restate"])
      ps
        `shouldBe` [ FolderDiffers
                       folder
                       [FileAdded ".git/HEAD", FileAdded ".git/objects/x"]
                   ]

  it "removes a folder with a .git inside with --force" $
    withScene $ \sc -> do
      folder <- installed sc
      void (git folder ["init", "-q"])
      _ <- uninstallOk sc (ureq ["restate"]) {uninstallForce = True}
      doesPathExist folder `shouldReturn` False

  it "counts a symlink added inside as an added file" $
    withScene $ \sc -> do
      folder <- installed sc
      writeUtf8 (scRoot sc </> "outside.txt") "outside\n"
      createFileLink (scRoot sc </> "outside.txt") (folder </> "link")
      uninstallProblems sc (ureq ["restate"])
        `shouldReturn` [FolderDiffers folder [FileAdded "link"]]

  it "counts a dangling symlink as an added file" $
    withScene $ \sc -> do
      folder <- installed sc
      createFileLink "nowhere" (folder </> "dangling")
      uninstallProblems sc (ureq ["restate"])
        `shouldReturn` [FolderDiffers folder [FileAdded "dangling"]]

  it "never follows a symlink to a directory, listing only the link" $
    withScene $ \sc -> do
      folder <- installed sc
      let outside = scRoot sc </> "outside"
      createDirectoryIfMissing True (outside </> "deep")
      writeUtf8 (outside </> "deep" </> "f.txt") "f\n"
      createFileLink outside (folder </> "dirlink")
      uninstallProblems sc (ureq ["restate"])
        `shouldReturn` [FolderDiffers folder [FileAdded "dirlink"]]

  it "removes only the link, not what it points to, with --force" $
    withScene $ \sc -> do
      folder <- installed sc
      let outside = scRoot sc </> "outside"
      createDirectoryIfMissing True outside
      writeUtf8 (outside </> "f.txt") "f\n"
      createFileLink outside (folder </> "dirlink")
      _ <- uninstallOk sc (ureq ["restate"]) {uninstallForce = True}
      doesPathExist folder `shouldReturn` False
      readUtf8 (outside </> "f.txt") `shouldReturn` "f\n"

  it "doesn't crash or hang on a symlink loop inside the folder" $
    withScene $ \sc -> do
      folder <- installed sc
      createFileLink "." (folder </> "loop")
      createFileLink "b" (folder </> "a")
      createFileLink "a" (folder </> "b")
      result <- timeout 20000000 (uninstall (scDirs sc) (ureq ["restate"]))
      result
        `shouldBe` Just
          (Left [FolderDiffers folder [FileAdded "a", FileAdded "b", FileAdded "loop"]])
      doesDirectoryExist folder `shouldReturn` True

  it "removes a folder holding a symlink loop with --force" $
    withScene $ \sc -> do
      folder <- installed sc
      createFileLink "." (folder </> "loop")
      result <- timeout 20000000 (uninstall (scDirs sc) (ureq ["restate"]) {uninstallForce = True})
      result `shouldBe` Just (Right [Uninstalled "official/restate" [ClaudeCode]])
      doesPathExist folder `shouldReturn` False
