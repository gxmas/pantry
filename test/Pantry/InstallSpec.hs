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


import Control.Exception (SomeException, finally, try)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog (ComponentType (..), Tool (..))
import Pantry.Catalogs
import Pantry.Cli (renderInstallProblem, renderWarning)
import Pantry.Entries
import Pantry.Install
import System.Directory
  ( createDirectoryIfMissing
  , createFileLink
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  , listDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath (takeDirectory, (</>))
import System.Process (readProcess)
import System.Timeout (timeout)
import Test.Hspec
import Pantry.InstallFixtures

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
  statusSpec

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
        `shouldReturn` ([ToolFolder ClaudeCode (cfg </> "skills") (cfg </> "agents") (cfg </> "skills") Nothing], [])

  it "prefers CLAUDE_CONFIG_DIR over ~/.claude when both exist" $
    withScene $ \sc -> do
      let cfg = scRoot sc </> "claude-cfg"
      createDirectoryIfMissing True cfg
      createDirectoryIfMissing True (home sc </> ".claude")
      toolFolders (bareEnv sc) {envClaudeConfigDir = Just cfg}
        `shouldReturn` ([ToolFolder ClaudeCode (cfg </> "skills") (cfg </> "agents") (cfg </> "skills") Nothing], [])

  it "finds claude-code through ~/.claude when CLAUDE_CONFIG_DIR isn't set" $
    withScene $ \sc -> do
      void (withClaudeOnly sc)
      toolFolders (bareEnv sc)
        `shouldReturn` ([ToolFolder ClaudeCode (home sc </> ".claude" </> "skills") (home sc </> ".claude" </> "agents") (home sc </> ".claude" </> "skills") Nothing], [])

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
        `shouldReturn` ([ToolFolder Codex (codexSkills sc) (home sc </> ".codex" </> "agents") (home sc </> ".codex" </> "pantry" </> "hooks") (Just (home sc </> ".codex" </> "hooks.json"))], [ClaudeXdgOnly])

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
      folders `shouldBe` [ToolFolder ClaudeCode (cfg </> "skills") (cfg </> "agents") (cfg </> "skills") Nothing]

  it "doesn't warn when $XDG_CONFIG_HOME has no claude folder" $
    withScene $ \sc -> do
      let xdg = scRoot sc </> "xdg"
      createDirectoryIfMissing True xdg
      toolFolders (bareEnv sc) {envXdgConfigHome = Just xdg} `shouldReturn` ([], [])

  it "finds codex through ~/.codex, installing into ~/.agents/skills" $
    withScene $ \sc -> do
      createDirectoryIfMissing True (home sc </> ".codex")
      toolFolders (bareEnv sc)
        `shouldReturn` ([ToolFolder Codex (home sc </> ".agents" </> "skills") (home sc </> ".codex" </> "agents") (home sc </> ".codex" </> "pantry" </> "hooks") (Just (home sc </> ".codex" </> "hooks.json"))], [])

  it "finds codex through CODEX_HOME, still installing into ~/.agents/skills" $
    withScene $ \sc -> do
      let ch = scRoot sc </> "codex-home"
      createDirectoryIfMissing True ch
      toolFolders (bareEnv sc) {envCodexHome = Just ch}
        `shouldReturn` ([ToolFolder Codex (home sc </> ".agents" </> "skills") (ch </> "agents") (ch </> "pantry" </> "hooks") (Just (ch </> "hooks.json"))], [])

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
        `shouldReturn` ( [ ToolFolder ClaudeCode (claudeSkills sc) (home sc </> ".claude" </> "agents") (claudeSkills sc) Nothing
                         , ToolFolder Codex (codexSkills sc) (home sc </> ".codex" </> "agents") (home sc </> ".codex" </> "pantry" </> "hooks") (Just (home sc </> ".codex" </> "hooks.json"))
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

    it "reports NotInstallable with the type" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (req ["official/scripty"])
          `shouldReturn` [NotInstallable "official/scripty" Script]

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
          `shouldMatchList` [ MissingRequires "official/needy" (Just ClaudeCode) ["restate"]
                            , MissingRequires "official/needy" (Just Codex) ["restate"]
                            ]

    it "lists every missing entry, bare" $
      withScene $ \sc -> do
        void (standard sc)
        env <- withTools sc
        planProblems sc env (onTool ClaudeCode ["official/needy2"]) >>= \case
          [MissingRequires n t missing] -> do
            n `shouldBe` "official/needy2"
            t `shouldBe` Just ClaudeCode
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
          `shouldReturn` [MissingRequires "official/needy" (Just Codex) ["restate"]]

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

    it "names the skipped catalog when CATALOG/ENTRY is in a catalog Pantry skipped" $
      withScene $ \sc -> do
        void (standard sc)
        removePathForcibly (dirsCache (scDirs sc) </> "official")
        env <- withTools sc
        planProblems sc env (req ["official/restate"])
          `shouldReturn` [LookupSkipped "official/restate" [CacheMissing "official"]]

    it "lists every skipped catalog when a bare name isn't found" $
      withScene $ \sc -> do
        void (standard sc)
        removePathForcibly (dirsCache (scDirs sc) </> "official")
        env <- withTools sc
        planProblems sc env (req ["restate"])
          `shouldReturn` [LookupSkipped "restate" [CacheMissing "official"]]

    it "doesn't mention a skipped catalog when another catalog has the entry" $
      withScene $ \sc -> do
        void (standard sc)
        (_, _) <- addCat sc "mine" [stored "tidy"] []
        removePathForcibly (dirsCache (scDirs sc) </> "official")
        env <- withTools sc
        fmap (map itemName . snd) (planOk sc env (req ["tidy"])) `shouldReturn` ["tidy"]

    it "keeps LookupFailed NoEntry for CATALOG/ENTRY when only another catalog was skipped" $
      withScene $ \sc -> do
        void (standard sc)
        (_, _) <- addCat sc "mine" [stored "tidy"] []
        removePathForcibly (dirsCache (scDirs sc) </> "official")
        env <- withTools sc
        planProblems sc env (req ["mine/nope"]) `shouldReturn` [LookupFailed "mine/nope" NoEntry]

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
            (req ["official/planned-thing", "official/scripty", "nope", "official/mismatch", "official/restate"])
        ps
          `shouldMatchList` [ IsPlanned "official/planned-thing"
                            , NotInstallable "official/scripty" Script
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
        `shouldMatchList` [ Installed "restate" "official" (Just (stCommit std)) (Just ClaudeCode) (claudeSkills sc </> "restate") files Nothing Skill Nothing Nothing Nothing
                          , Installed "restate" "official" (Just (stCommit std)) (Just Codex) (codexSkills sc </> "restate") files Nothing Skill Nothing Nothing Nothing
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
                       (Just ClaudeCode)
                       (claudeSkills sc </> "tidy")
                       ( Map.fromList
                           [ ("LICENSE", shaPackLicense)
                           , ("SKILL.md", shaTidySkillC1)
                           , ("notes.md", shaTidyNotes)
                           , ("sub/extra.md", shaNested)
                           ]
                       )
                       (Just (upC1 (stUp std)))
                       Skill
                       Nothing
                       Nothing
                       Nothing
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
      sort (map (show . installedTool) installs) `shouldBe` sort [show (Just ClaudeCode), show (Just Codex)]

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
        `shouldReturn` [ Installed "restate" "official" (Just "cec90769d138b1fedc12e12530c281c6477fe295") (Just ClaudeCode) "/home/you/.claude/skills/restate" (Map.fromList [("LICENSE", hash), ("SKILL.md", hash)]) Nothing Skill Nothing Nothing Nothing
                       , Installed "mine" "local" Nothing (Just Codex) "/home/you/.agents/skills/mine" (Map.fromList [("SKILL.md", hash)]) Nothing Skill Nothing Nothing Nothing
                       ]

  it "reads version from installed.yaml and installed-cli.yaml" $
    withScene $ \sc -> do
      let hash = Text.replicate 64 "a"
      createDirectoryIfMissing True (scRoot sc </> "state" </> "pantry")
      writeUtf8 (installRecordFile (scDirs sc)) $
        Text.unlines
          [ "format: 1"
          , "installs:"
          , "  - entry: \"restate\""
          , "    type: skill"
          , "    version: \"1.2.0\""
          , "    catalog: \"official\""
          , "    tool: claude-code"
          , "    folder: \"/home/you/.claude/skills/restate\""
          , "    files:"
          , "      \"SKILL.md\": " <> hash
          ]
      writeUtf8 (cliRecordFile (scDirs sc)) $
        Text.unlines
          [ "format: 1"
          , "installs:"
          , "  - entry: \"standup\""
          , "    version: \"0.3.0\""
          , "    catalog: \"official\""
          , "    folder: \"/home/you/.local/share/pantry/cli/standup\""
          , "    command: \"/home/you/.local/bin/standup\""
          , "    command_sha256: " <> hash
          , "    files:"
          , "      \"bin/standup\": " <> hash
          ]
      map (\i -> (installedEntry i, installedVersion i)) <$> readInstalls (scDirs sc)
        `shouldReturn` [("restate", Just "1.2.0"), ("standup", Just "0.3.0")]

-- ---------------------------------------------------------------------

uninstallSpec :: Spec
uninstallSpec = describe "uninstall" $ do
  it "removes the folder and the record entry" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      r <- uninstallOk sc (ureq ["official/restate"])
      r `shouldBe` [Uninstalled "official/restate" [ClaudeCode] Nothing]
      doesPathExist (claudeSkills sc </> "restate") `shouldReturn` False
      readInstalls (scDirs sc) `shouldReturn` []

  it "removes from every tool and accepts a bare name" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      uninstallOk sc (ureq ["restate"]) >>= \case
        [Uninstalled n tools _] -> do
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
      r `shouldBe` [Uninstalled "official/restate" [ClaudeCode] Nothing]
      doesPathExist (claudeSkills sc </> "restate") `shouldReturn` False

  it "--tool narrows to that tool, keeping the other's folder and record" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/restate"])
      r <- uninstallOk sc (ureq ["restate"]) {uninstallTool = Just Codex}
      r `shouldBe` [Uninstalled "official/restate" [Codex] Nothing]
      doesPathExist (codexSkills sc </> "restate") `shouldReturn` False
      doesDirectoryExist (claudeSkills sc </> "restate") `shouldReturn` True
      map installedTool <$> readInstalls (scDirs sc) `shouldReturn` [Just ClaudeCode]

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
      r `shouldBe` [Uninstalled "official/restate" [ClaudeCode] Nothing]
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
        r `shouldBe` [Uninstalled "official/restate" [ClaudeCode] Nothing]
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
        r `shouldBe` [Uninstalled "official/restate" [ClaudeCode] Nothing]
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
        map (\(Uninstalled n _ _) -> n) r `shouldMatchList` ["official/restate", "official/tidy"]
        readInstalls (scDirs sc) `shouldReturn` []

-- ---------------------------------------------------------------------

renderSpec :: Spec
renderSpec = describe "renderPlan" $ do
  it "renders a stored entry with two tools" $
    withScene $ \sc -> do
      std <- standard sc
      e <- entryOf sc "official/restate"
      let item = PlanItem e [claudeSkills sc </> "restate", codexSkills sc </> "restate"] [ClaudeCode, Codex] Nothing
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
      let item = PlanItem e [claudeSkills sc </> "claude-only"] [ClaudeCode] Nothing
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
      let item = PlanItem e [claudeSkills sc </> "tidy"] [ClaudeCode] Nothing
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
      let item = PlanItem e [claudeSkills sc </> "mine"] [ClaudeCode] Nothing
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
      let item = PlanItem e [claudeSkills sc </> "slowish"] [ClaudeCode] Nothing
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
      let item = PlanItem e [claudeSkills sc </> "restate"] [ClaudeCode] Nothing
      renderPlan [item] `shouldSatisfy` (not . Text.isInfixOf "caveats:")

  it "renders one block per entry" $
    withScene $ \sc -> do
      void (standard sc)
      a <- entryOf sc "official/restate"
      b <- entryOf sc "official/slowish"
      let ia = PlanItem a [claudeSkills sc </> "restate"] [ClaudeCode] Nothing
          ib = PlanItem b [claudeSkills sc </> "slowish"] [ClaudeCode] Nothing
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
          [LookupSkipped "local/mine" [HasProblems "local" _]] -> pure ()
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
          [LookupSkipped "local/mine" [HasProblems "local" _]] -> pure ()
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
              , (stored "needs-script") {eRequires = ["hk"]}
              , (stored "needs-both") {eRequires = ["pl", "hk"]}
              , (stored "needs-all") {eRequires = ["pl", "hk", "sk"]}
              , planned "pl"
              , (stored "hk") {eType = "script"}
              , stored "sk"
              ]
              []
    it "doesn't block an install when the required entry is planned" $
      withScene $ \sc -> do
        scene sc
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["rq/needs-planned"])
        map itemName items `shouldBe` ["needs-planned"]

    it "doesn't block an install when the required entry can't be installed, such as a script" $
      withScene $ \sc -> do
        scene sc
        env <- withClaudeOnly sc
        (_, items) <- planOk sc env (req ["rq/needs-script"])
        map itemName items `shouldBe` ["needs-script"]

    it "doesn't block when it requires only planned and uninstallable entries" $
      withScene $ \sc -> do
        scene sc
        env <- withTools sc
        (_, items) <- planOk sc env (req ["rq/needs-both"])
        map itemName items `shouldBe` ["needs-both"]

    it "lists only the missing skills when it also requires planned and uninstallable entries" $
      withScene $ \sc -> do
        scene sc
        env <- withClaudeOnly sc
        planProblems sc env (req ["rq/needs-all"])
          `shouldReturn` [MissingRequires "rq/needs-all" (Just ClaudeCode) ["sk"]]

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
      result `shouldBe` Just (Right ([Uninstalled "official/restate" [ClaudeCode] Nothing], []))
      doesPathExist folder `shouldReturn` False

-- ---------------------------------------------------------------------

-- | The catalog @states@: one entry for each status, with and without
-- caveats or replaced_by. Returns its commit.
statesCatalog :: Sc -> IO Text
statesCatalog sc =
  snd
    <$> addCat
      sc
      "states"
      [ stored "fine"
      , (stored "fine-noted") {eCaveats = Just "Nothing to worry about."}
      , (stored "rough") {eStatus = Just "needs-work", eCaveats = Just "Slow on big repos."}
      , (stored "wip") {eStatus = Just "experimental", eCaveats = Just "Flags may change."}
      , (stored "wip-plain") {eStatus = Just "experimental"}
      , (stored "shaky") {eStatus = Just "broken", eCaveats = Just "Crashes on start."}
      , (stored "old") {eStatus = Just "deprecated", eReplacedBy = Just "fine", eCaveats = Just "Use fine."}
      , (stored "old-why") {eStatus = Just "deprecated", eCaveats = Just "Nobody uses it."}
      , (stored "gone") {eStatus = Just "retired", eReplacedBy = Just "fine"}
      , (stored "gone-why") {eStatus = Just "retired", eCaveats = Just "No longer needed."}
      , (stored "needs-shaky") {eRequires = ["shaky"]}
      , (stored "needs-wip") {eRequires = ["wip"]}
      ]
      []

statusSpec :: Spec
statusSpec = describe "statuses" $ do
  describe "broken" $ do
    it "refuses a broken entry without --force" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        planProblems sc env (req ["states/shaky"]) `shouldReturn` [IsBroken "states/shaky" "Crashes on start."]

    it "installs a broken entry with --force, without a warning" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        (warnings, items) <- planOk sc env (forced ["states/shaky"])
        warnings `shouldBe` []
        map itemName items `shouldBe` ["shaky"]
        _ <- installOk sc env (forced ["states/shaky"])
        doesFileExist (claudeSkills sc </> "shaky" </> "SKILL.md") `shouldReturn` True

    it "with --force, also replaces a folder Pantry didn't install" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        let folder = claudeSkills sc </> "shaky"
        createDirectoryIfMissing True folder
        writeUtf8 (folder </> "mine.txt") "mine\n"
        _ <- installOk sc env (forced ["states/shaky"])
        filesIn folder `shouldReturn` ["LICENSE", "SKILL.md"]

    it "reports both the broken entry and a folder problem with the other entry" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        let folder = claudeSkills sc </> "fine"
        createDirectoryIfMissing True folder
        planProblems sc env (req ["states/shaky", "states/fine"])
          `shouldReturn` [IsBroken "states/shaky" "Crashes on start.", FolderNotOurs folder]

    it "refuses a broken entry named because another entry requires it" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        planProblems sc env (req ["states/needs-shaky", "states/shaky"])
          `shouldReturn` [IsBroken "states/shaky" "Crashes on start."]
        (_, items) <- planOk sc env (forced ["states/needs-shaky", "states/shaky"])
        sort (map itemName items) `shouldBe` ["needs-shaky", "shaky"]

  describe "retired" $ do
    it "refuses a retired entry and names its replacement, with and without --force" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        planProblems sc env (req ["states/gone"]) `shouldReturn` [IsRetired "states/gone" (Just "states/fine")]
        planProblems sc env (forced ["states/gone"]) `shouldReturn` [IsRetired "states/gone" (Just "states/fine")]

    it "refuses a retired entry without replaced_by" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        planProblems sc env (forced ["states/gone-why"]) `shouldReturn` [IsRetired "states/gone-why" Nothing]

  describe "experimental and deprecated" $ do
    it "plans an experimental entry with a warning" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        (warnings, items) <- planOk sc env (req ["states/wip"])
        warnings `shouldBe` [IsExperimental "states/wip"]
        map itemName items `shouldBe` ["wip"]

    it "plans a deprecated entry with a warning" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        (warnings, items) <- planOk sc env (req ["states/old", "states/old-why"])
        warnings
          `shouldBe` [ IsDeprecated "states/old" (Just "states/fine") (Just "Use fine.")
                     , IsDeprecated "states/old-why" Nothing (Just "Nobody uses it.")
                     ]
        sort (map itemName items) `shouldBe` ["old", "old-why"]

    it "installs experimental and deprecated entries" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        _ <- installOk sc env (req ["states/wip", "states/old"])
        doesFileExist (claudeSkills sc </> "wip" </> "SKILL.md") `shouldReturn` True
        doesFileExist (claudeSkills sc </> "old" </> "SKILL.md") `shouldReturn` True

    it "warns about an experimental entry named because another entry requires it" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        (warnings, _) <- planOk sc env (req ["states/needs-wip", "states/wip"])
        warnings `shouldBe` [IsExperimental "states/wip"]

    it "follows the ClaudeXdgOnly warning with status warnings" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        let xdg = scRoot sc </> "xdg"
        createDirectoryIfMissing True (xdg </> "claude")
        createDirectoryIfMissing True (home sc </> ".codex")
        (warnings, _) <- planOk sc (bareEnv sc) {envXdgConfigHome = Just xdg} (req ["states/wip"])
        warnings `shouldBe` [ClaudeXdgOnly, IsExperimental "states/wip"]

    it "gives no warning for ready and needs-work entries" $
      withScene $ \sc -> do
        void (statesCatalog sc)
        env <- withTools sc
        (warnings, _) <- planOk sc env (req ["states/fine", "states/fine-noted", "states/rough"])
        warnings `shouldBe` []

  describe "rendering" $ do
    let block sc commit name extra =
          Text.unlines $
            [ "install states/" <> name
            , "  from: the catalog states at " <> Text.take 7 commit <> ", components/" <> name
            , "  into: " <> Text.pack (claudeSkills sc </> Text.unpack name) <> " (claude-code)"
            ]
              <> extra
        rendered sc r = renderPlan . snd <$> planOk sc env' r
          where
            env' = bareEnv sc
    it "adds a caveats line for experimental, deprecated, and forced broken entries" $
      withScene $ \sc -> do
        commit <- statesCatalog sc
        _ <- withClaudeOnly sc
        rendered sc (forced ["states/wip"]) `shouldReturn` block sc commit "wip" ["  caveats: Flags may change."]
        rendered sc (req ["states/old"]) `shouldReturn` block sc commit "old" ["  caveats: Use fine."]
        rendered sc (forced ["states/shaky"]) `shouldReturn` block sc commit "shaky" ["  caveats: Crashes on start."]

    it "has no caveats line for an experimental entry without caveats" $
      withScene $ \sc -> do
        commit <- statesCatalog sc
        _ <- withClaudeOnly sc
        rendered sc (req ["states/wip-plain"]) `shouldReturn` block sc commit "wip-plain" []

    it "prints ready and needs-work entries as before" $
      withScene $ \sc -> do
        commit <- statesCatalog sc
        _ <- withClaudeOnly sc
        rendered sc (req ["states/fine"]) `shouldReturn` block sc commit "fine" []
        rendered sc (req ["states/fine-noted"]) `shouldReturn` block sc commit "fine-noted" []
        rendered sc (req ["states/rough"]) `shouldReturn` block sc commit "rough" ["  caveats: Slow on big repos."]

    it "renders the status errors" $ do
      renderInstallProblem (IsBroken "states/shaky" "Crashes on start.")
        `shouldBe` "error: states/shaky is broken: Crashes on start.; use --force to install it anyway\n"
      renderInstallProblem (IsBroken "states/shaky" "")
        `shouldBe` "error: states/shaky is broken; use --force to install it anyway\n"
      renderInstallProblem (IsRetired "states/gone" (Just "states/fine"))
        `shouldBe` "error: states/gone is retired; use states/fine instead\n"
      renderInstallProblem (IsRetired "states/gone-why" Nothing)
        `shouldBe` "error: states/gone-why is retired\n"

    it "renders the status warnings" $ do
      renderWarning (IsExperimental "states/wip")
        `shouldBe` "warning: states/wip is experimental and may change without notice"
      renderWarning (IsDeprecated "states/old" (Just "states/fine") (Just "Use fine."))
        `shouldBe` "warning: states/old is deprecated; use states/fine instead"
      renderWarning (IsDeprecated "states/old-why" Nothing (Just "Nobody uses it."))
        `shouldBe` "warning: states/old-why is deprecated: Nobody uses it."
      renderWarning (IsDeprecated "states/odd" Nothing Nothing)
        `shouldBe` "warning: states/odd is deprecated"
