-- | Tests for planning a sync and running it, written from docs/manifest-proposal.md and
-- the items' specs in backlog/manifest/items (pr05.md and pr06.md), not
-- from the implementation.
--
-- Where the spec is silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.SyncSpec (spec) where

import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as BL
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Catalog (ComponentType (..), Tool (..))
import Pantry.Catalogs
import Pantry.Entries (Lookup (..), Skipped (..))
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Manifest (Manifest, parseManifest)
import Pantry.ManifestState
import Pantry.Subscriptions (Location (..))
import Pantry.Sync
import Pantry.Upgrade
import System.Directory
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  followSpec
  installSpec
  isolationSpec
  requiresSpec
  toolsSpec
  adoptSpec
  upgradeSpec
  foreignSpec
  changedEntrySpec
  cliSpec
  otherSpec
  renderSpec
  runSpec
  exitSpec

-- ---------------------------------------------------------------------
-- Helpers

-- | A manifest from its text: the lines under @catalogs@, and the lines
-- under @components@.
manifestOf :: [Text] -> [Text] -> IO Manifest
manifestOf cats comps =
  either (fail . show) pure . parseManifest "manifest.yaml" "/home/you" . BL.fromStrict . Encoding.encodeUtf8 . Text.unlines $
    ["format: 1", "catalogs:"] <> map ("  " <>) cats <> ["components:"] <> map ("  - " <>) comps

-- | A manifest with one catalog, @official@, in this repository.
official :: FilePath -> [Text] -> IO Manifest
official dir = manifestOf ["official: " <> urlOf dir]

plan :: Sc -> Env -> Manifest -> IO SyncPlan
plan sc env = planSync (scDirs sc) env (SyncRequest False)

planForced :: Sc -> Env -> Manifest -> IO SyncPlan
planForced sc env = planSync (scDirs sc) env (SyncRequest True)

-- | Each install item's entry and tools.
installs :: SyncPlan -> [(Text, [Tool])]
installs p = [(itemName i, planTools i) | i <- syncInstall p]

upgrades :: SyncPlan -> [(Text, [Tool])]
upgrades p = [(itemName i, planTools i) | i <- map upgradePlan (syncUpgrade p)]

adopted :: SyncPlan -> [(FilePath, Text)]
adopted p = [(managedFolder m, managedCatalog m <> "/" <> managedEntry m) | m <- syncAdopt p]

-- | Does what the plan says: upgrades, installs, and records both the new
-- and the adopted installs.
apply :: Sc -> SyncPlan -> IO ()
apply sc p = do
  forM_ [map upgradePlan (syncUpgrade p), syncInstall p] $ \items ->
    runInstall (scDirs sc) items >>= \case
      Left ps -> expectationFailure (show ps)
      Right (is, _) -> addManaged (scDirs sc) [Managed (installedFolder i) (installedCatalog i) (installedEntry i) | i <- is]
  addManaged (scDirs sc) (syncAdopt p)

-- | Commits a change to a catalog's repository and fetches it.
change :: Sc -> Text -> FilePath -> [(FilePath, Text)] -> IO ()
change sc name dir files = do
  void (commitFiles dir files)
  void (updateCatalogs (scDirs sc) [name])

newRestate :: (FilePath, Text)
newRestate = ("components/restate/SKILL.md", skillMd "restate" <> "More.\n")

-- | An entry whose upstream @SKILL.md@ is named @other@. A stored entry
-- can't have this problem, because its catalog would fail its own checks.
misnamed :: Up -> Text -> E
misnamed up n = referenced n (upstreamUrl (upDir up)) "vendor/pack/skills/mismatch" (upC1 up)

shouldMention :: [Text] -> [Text] -> Expectation
shouldMention notes parts =
  notes `shouldSatisfy` any (\n -> all (`Text.isInfixOf` n) parts)

-- | The hash of every file in the scratch home, config, and state.
snapshotOf :: Sc -> IO [(FilePath, Text)]
snapshotOf sc =
  concat <$> mapM under ["home", "config", "state"]
  where
    under d = do
      let root = scRoot sc </> d
      exists <- doesDirectoryExist root
      files <- if exists then filesIn root else pure []
      mapM (\f -> (,) (d </> f) . hexHash <$> ByteString.readFile (root </> f)) files

both :: [Tool]
both = [ClaudeCode, Codex]

-- ---------------------------------------------------------------------

followSpec :: Spec
followSpec = describe "catalogs" $ do
  it "follows a catalog no one follows, and plans its entries later" $
    withScene $ \sc -> do
      env <- withTools sc
      m <- manifestOf ["team: https://git.example.com/team/catalog"] ["team/standup"]
      p <- plan sc env m
      syncFollow p `shouldBe` [("team", GitUrl "https://git.example.com/team/catalog" Nothing)]
      syncSkipped p `shouldBe` [("team/standup", SkipNotFollowedYet)]
      installs p `shouldBe` []
      syncPlanIsEmpty p `shouldBe` False

  it "gives the catalog a free name when its own is taken" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "team" [stored "restate"] []
      m <- manifestOf ["team: https://git.example.com/team/catalog"] ["team/standup"]
      p <- plan sc env m
      map fst (syncFollow p) `shouldBe` ["team-2"]
      syncSkipped p `shouldBe` [("team-2/standup", SkipNotFollowedYet)]

  it "plans followed catalogs while another has to be followed" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      m <- manifestOf ["official: " <> urlOf dir, "team: https://git.example.com/c"] ["team/a", "team/b", "official/restate"]
      p <- plan sc env m
      map fst (syncFollow p) `shouldBe` ["team"]
      map fst (syncSkipped p) `shouldBe` ["team/a", "team/b"]
      installs p `shouldBe` [("restate", both)]

  -- SPEC GAP: a catalog the manifest declares and no entry uses. The
  -- proposal says sync follows each catalog "the manifest needs", so this
  -- assumes it isn't followed.
  it "doesn't follow a catalog no entry uses" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      m <- manifestOf ["official: " <> urlOf dir, "team: https://git.example.com/c"] ["official/restate"]
      p <- plan sc env m
      syncFollow p `shouldBe` []

  it "matches a catalog the user named differently" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "gx" [stored "restate"] []
      m <- official dir ["official/restate"]
      p <- plan sc env m
      syncFollow p `shouldBe` []
      map (qualified . planEntry) (syncInstall p) `shouldBe` ["gx/restate"]

  it "changes nothing for a catalog followed at another ref" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      m <- manifestOf ["official: {url: \"" <> urlOf dir <> "\", ref: dev}"] ["official/restate"]
      p <- plan sc env m
      syncSkipped p `shouldBe` [("official/restate", SkipRefConflict (Just "dev") Nothing)]
      syncPlanIsEmpty p `shouldBe` True

  it "notes that a path catalog won't work on another machine" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- mkRepo sc "local" (("catalog.yaml", catalogYaml [stored "restate"]) : defaultFiles (stored "restate"))
      addPath sc "local" dir
      m <- manifestOf ["mine: {path: " <> Text.pack dir <> "}"] ["mine/restate"]
      p <- plan sc env m
      installs p `shouldBe` [("restate", both)]
      syncNotes p `shouldMention` ["mine", "another machine"]

installSpec :: Spec
installSpec = describe "installing" $ do
  it "installs a listed entry into every tool found, as one item" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "unlisted"] []
      m <- official dir ["official/restate"]
      p <- plan sc env m
      installs p `shouldBe` [("restate", both)]
      map planFolders (syncInstall p) `shouldBe` [[claudeSkills sc </> "restate", codexSkills sc </> "restate"]]
      syncSkipped p `shouldBe` []
      syncNotes p `shouldBe` []

  it "plans the same item as pantry install" $
    withScene $ \sc -> do
      env <- withTools sc
      std <- standard sc
      m <- official (scRoot sc </> "repos" </> "official-catalog") ["official/restate", "official/tidy"]
      p <- plan sc env m
      (_, items) <- planOk sc env (req ["official/restate", "official/tidy"])
      stCommit std `shouldNotBe` ""
      syncInstall p `shouldBe` items

  it "has an empty plan once the machine matches" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", (stored "needy") {eRequires = ["restate"]}] []
      m <- official dir ["official/restate", "official/needy"]
      plan sc env m >>= apply sc
      p <- plan sc env m
      syncPlanIsEmpty p `shouldBe` True
      syncSkipped p `shouldBe` []
      syncNotes p `shouldBe` []

  it "changes nothing on disk" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap"] []
      void $ installOk sc env (onTool ClaudeCode ["restate"])
      change sc "official" dir [newRestate]
      m <- official dir ["official/restate", "official/recap"]
      before' <- snapshotOf sc
      p <- plan sc env m
      syncPlanIsEmpty p `shouldBe` False
      snapshotOf sc `shouldReturn` before'

  -- SPEC GAP: a recorded install whose folder the user deleted. Assumed to
  -- count as missing, since the tool no longer has the entry.
  it "installs again when the folder is gone" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      m <- official dir ["official/restate"]
      plan sc env m >>= apply sc
      removePathForcibly (codexSkills sc </> "restate")
      p <- plan sc env m
      installs p `shouldBe` [("restate", [Codex])]
      syncSkipped p `shouldBe` []

isolationSpec :: Spec
isolationSpec = describe "one failing entry" $ do
  let entries = [stored "one", stored "two", (stored "bad") {eStatus = Just "broken", eCaveats = Just "Crashes."}, stored "three"]
      listed = ["official/one", "official/two", "official/bad", "official/three"]

  it "doesn't stop the others" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" entries []
      p <- official dir listed >>= plan sc env
      installs p `shouldBe` [("one", both), ("two", both), ("three", both)]
      syncSkipped p `shouldBe` [("official/bad", SkipInstall [IsBroken "official/bad" "Crashes."])]

  it "installs a broken entry with force" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" entries []
      p <- official dir listed >>= planForced sc env
      map fst (installs p) `shouldBe` ["one", "two", "bad", "three"]
      syncSkipped p `shouldBe` []

  it "drops an entry from every tool when its files fail a check" $
    withScene $ \sc -> do
      env <- withTools sc
      up <- mkUpstream sc
      (dir, _) <- addCat sc "official" [stored "one", misnamed up "two"] []
      p <- official dir ["official/two", "official/one"] >>= plan sc env
      installs p `shouldBe` [("one", both)]
      syncSkipped p `shouldBe` [("official/two", SkipInstall [NameMismatch "official/two" "other"])]

  it "drops an entry from every tool when one tool's folder is taken" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "one", stored "two"] []
      let mine = codexSkills sc </> "one"
      createDirectoryIfMissing True mine
      m <- official dir ["official/one", "official/two"]
      p <- plan sc env m
      installs p `shouldBe` [("two", both)]
      syncSkipped p `shouldBe` [("official/one", SkipInstall [FolderNotOurs mine])]
      installs <$> planForced sc env m `shouldReturn` [("one", both), ("two", both)]

  it "ignores a problem in a tool the manifest leaves out" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "one"] []
      createDirectoryIfMissing True (codexSkills sc </> "one")
      p <- official dir ["{name: official/one, tools: [claude-code]}"] >>= plan sc env
      installs p `shouldBe` [("one", [ClaudeCode])]
      syncSkipped p `shouldBe` []

  it "reports an entry the catalog doesn't have" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "one"] []
      p <- official dir ["official/nope", "official/one"] >>= plan sc env
      installs p `shouldBe` [("one", both)]
      syncSkipped p `shouldBe` [("official/nope", SkipInstall [LookupFailed "official/nope" NoEntry])]

  it "reports a type Pantry can't install" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [(stored "scripty") {eType = "script"}] []
      p <- official dir ["official/scripty"] >>= plan sc env
      syncSkipped p `shouldBe` [("official/scripty", SkipInstall [NotInstallable "official/scripty" Script])]

requiresSpec :: Spec
requiresSpec = describe "requires" $ do
  it "skips an entry that requires one that fails, and names it" $
    withScene $ \sc -> do
      env <- withTools sc
      up <- mkUpstream sc
      (dir, _) <-
        addCat
          sc
          "official"
          [misnamed up "base", (stored "needy") {eRequires = ["base"]}, (stored "top") {eRequires = ["needy"]}, stored "fine"]
          []
      p <- official dir ["official/top", "official/needy", "official/base", "official/fine"] >>= plan sc env
      installs p `shouldBe` [("fine", both)]
      syncSkipped p
        `shouldBe` [ ("official/top", SkipInstall [MissingRequires "official/top" (Just t) ["needy"] | t <- both])
                   , ("official/needy", SkipInstall [MissingRequires "official/needy" (Just t) ["base"] | t <- both])
                   , ("official/base", SkipInstall [NameMismatch "official/base" "other"])
                   ]

  it "skips an entry whose requirement isn't listed" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "base", (stored "needy") {eRequires = ["base"]}] []
      p <- official dir ["official/needy"] >>= plan sc env
      installs p `shouldBe` []
      syncSkipped p `shouldBe` [("official/needy", SkipInstall [MissingRequires "official/needy" (Just t) ["base"] | t <- both])]

  it "needs the requirement in the same tool" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "base", (stored "needy") {eRequires = ["base"]}] []
      p <- official dir ["{name: official/base, tools: [claude-code]}", "official/needy"] >>= plan sc env
      installs p `shouldBe` [("base", [ClaudeCode])]
      syncSkipped p `shouldBe` [("official/needy", SkipInstall [MissingRequires "official/needy" (Just Codex) ["base"]])]

  -- SPEC GAP: the spec drops "every entry that requires a dropped one".
  -- Assumed not to cover a requirement that is already installed, which
  -- pantry install accepts.
  it "accepts a requirement that is installed but can't be upgraded" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", (stored "needy") {eRequires = ["restate"]}] []
      void $ installOk sc env (req ["restate"])
      writeUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") "mine\n"
      change sc "official" dir [newRestate]
      p <- official dir ["official/restate", "official/needy"] >>= plan sc env
      installs p `shouldBe` [("needy", both)]
      syncSkipped p `shouldBe` [("official/restate", SkipEdited [FileChanged "SKILL.md"])]

  it "upgrades an entry that now requires one installed by the same sync" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "base"] []
      void $ installOk sc env (req ["restate"])
      change sc "official" dir [("catalog.yaml", catalogYaml [(stored "restate") {eRequires = ["base"]}, stored "base"]), newRestate]
      both' <- official dir ["official/restate", "official/base"] >>= plan sc env
      upgrades both' `shouldBe` [("restate", both)]
      installs both' `shouldBe` [("base", both)]
      alone <- official dir ["official/restate"] >>= plan sc env
      upgrades alone `shouldBe` []
      syncSkipped alone
        `shouldBe` [("official/restate", SkipUpgrade [UpgradeCheckFailed (MissingRequires "official/restate" (Just t) ["base"]) | t <- both])]

toolsSpec :: Spec
toolsSpec = describe "tools" $ do
  it "installs an entry into only the tools it's missing from" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (onTool ClaudeCode ["restate"])
      p <- official dir ["{name: official/restate, tools: [claude-code, codex]}"] >>= plan sc env
      installs p `shouldBe` [("restate", [Codex])]
      syncUpgrade p `shouldBe` []

  it "installs into a tool the catalog adds to works_with" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [(stored "restate") {eTools = ["claude-code"]}] []
      m <- official dir ["official/restate"]
      plan sc env m >>= apply sc
      change sc "official" dir [("catalog.yaml", catalogYaml [stored "restate"])]
      p <- plan sc env m
      installs p `shouldBe` [("restate", [Codex])]

  it "leaves an install alone when the catalog drops its tool" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      m <- official dir ["official/restate"]
      listing <- official dir ["{name: official/restate, tools: [claude-code, codex]}"]
      plan sc env m >>= apply sc
      change sc "official" dir [("catalog.yaml", catalogYaml [(stored "restate") {eTools = ["claude-code"]}])]
      forM_ [m, listing] $ \x -> do
        p <- plan sc env x
        syncPlanIsEmpty p `shouldBe` True
        syncSkipped p `shouldBe` []

  it "notes a listed tool that isn't on the machine" $
    withScene $ \sc -> do
      env <- withClaudeOnly sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      m <- official dir ["{name: official/restate, tools: [claude-code, codex]}"]
      p <- plan sc env m
      installs p `shouldBe` [("restate", [ClaudeCode])]
      syncSkipped p `shouldBe` []
      syncNotes p `shouldMention` ["official/restate", "codex"]

  -- SPEC GAP: an entry with no tools list, when none of its tools is
  -- found. Assumed to be a note, as for a listed tool.
  it "notes an entry none of whose tools is on the machine" $
    withScene $ \sc -> do
      env <- withClaudeOnly sc
      (dir, _) <- addCat sc "official" [(stored "restate") {eTools = ["codex"]}] []
      p <- official dir ["official/restate"] >>= plan sc env
      syncPlanIsEmpty p `shouldBe` True
      syncSkipped p `shouldBe` []
      syncNotes p `shouldMention` ["official/restate"]

  it "skips an entry listed for a tool it doesn't work with" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [(stored "restate") {eTools = ["claude-code"]}] []
      p <- official dir ["{name: official/restate, tools: [claude-code, codex]}"] >>= plan sc env
      installs p `shouldBe` []
      syncSkipped p `shouldBe` [("official/restate", SkipInstall [DoesntWorkWith "official/restate" Codex])]

adoptSpec :: Spec
adoptSpec = describe "adopting" $ do
  it "adopts a hand install without installing it again" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["restate"])
      m <- official dir ["official/restate"]
      p <- plan sc env m
      adopted p `shouldBe` [(claudeSkills sc </> "restate", "official/restate"), (codexSkills sc </> "restate", "official/restate")]
      installs p `shouldBe` []
      upgrades p `shouldBe` []
      syncPlanIsEmpty p `shouldBe` False
      apply sc p
      syncPlanIsEmpty <$> plan sc env m `shouldReturn` True

  it "adopts and upgrades a hand install with an update" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["restate"])
      change sc "official" dir [newRestate]
      p <- official dir ["official/restate"] >>= plan sc env
      length (syncAdopt p) `shouldBe` 2
      upgrades p `shouldBe` [("restate", both)]

  it "adopts only in the tools the manifest asks for" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["restate"])
      change sc "official" dir [newRestate]
      p <- official dir ["{name: official/restate, tools: [codex]}"] >>= plan sc env
      map fst (adopted p) `shouldBe` [codexSkills sc </> "restate"]
      upgrades p `shouldBe` [("restate", [Codex])]

  -- SPEC GAP: an edited hand install with an update. Assumed to be adopted
  -- and not upgraded, because adopting doesn't touch its files.
  it "adopts an edited install it can't upgrade" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (onTool ClaudeCode ["restate"])
      writeUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") "mine\n"
      change sc "official" dir [newRestate]
      p <- official dir ["{name: official/restate, tools: [claude-code]}"] >>= plan sc env
      length (syncAdopt p) `shouldBe` 1
      syncSkipped p `shouldBe` [("official/restate", SkipEdited [FileChanged "SKILL.md"])]

upgradeSpec :: Spec
upgradeSpec = describe "upgrading" $ do
  it "upgrades only the entry that changed, as pantry upgrade does" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap"] []
      m <- official dir ["official/restate", "official/recap"]
      plan sc env m >>= apply sc
      change sc "official" dir [newRestate]
      p <- plan sc env m
      upgrades p `shouldBe` [("restate", both)]
      installs p `shouldBe` []
      syncAdopt p `shouldBe` []
      planUpgrade (scDirs sc) (UpgradeRequest [] False) >>= \case
        Left ps -> expectationFailure (show ps)
        Right (_, items) -> syncUpgrade p `shouldBe` items
      apply sc p
      syncPlanIsEmpty <$> plan sc env m `shouldReturn` True

  it "upgrades in one tool and installs into another" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (onTool ClaudeCode ["restate"])
      change sc "official" dir [newRestate]
      p <- official dir ["official/restate"] >>= plan sc env
      upgrades p `shouldBe` [("restate", [ClaudeCode])]
      installs p `shouldBe` [("restate", [Codex])]

  it "skips an edited install with an update, unless forced" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      m <- official dir ["official/restate"]
      plan sc env m >>= apply sc
      writeUtf8 (codexSkills sc </> "restate" </> "SKILL.md") "mine\n"
      -- Without an update there is nothing to skip.
      quiet <- plan sc env m
      syncPlanIsEmpty quiet `shouldBe` True
      syncSkipped quiet `shouldBe` []
      change sc "official" dir [newRestate]
      p <- plan sc env m
      upgrades p `shouldBe` []
      syncSkipped p `shouldBe` [("official/restate", SkipEdited [FileChanged "SKILL.md"])]
      f <- planForced sc env m
      upgrades f `shouldBe` [("restate", both)]
      syncSkipped f `shouldBe` []

  it "skips an entry whose new version fails a check" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap"] []
      m <- official dir ["official/restate", "official/recap"]
      plan sc env m >>= apply sc
      up <- mkUpstream sc
      change sc "official" dir [("catalog.yaml", catalogYaml [misnamed up "restate", stored "recap"]), ("components/recap/SKILL.md", skillMd "recap" <> "More.\n")]
      p <- plan sc env m
      upgrades p `shouldBe` [("recap", both)]
      syncSkipped p `shouldBe` [("official/restate", SkipUpgrade [UpgradeCheckFailed (NameMismatch "official/restate" "other")])]

foreignSpec :: Spec
foreignSpec = describe "the same name from another catalog" $ do
  let scene sc = do
        void $ addCat sc "other" [stored "restate"] []
        fst <$> addCat sc "official" [stored "restate"] []

  it "is skipped, unless forced" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- scene sc
      void $ installOk sc env (req ["other/restate"])
      m <- official dir ["official/restate"]
      p <- plan sc env m
      syncSkipped p `shouldBe` [("official/restate", SkipForeignInstall "other")]
      syncPlanIsEmpty p `shouldBe` True
      f <- planForced sc env m
      syncSkipped f `shouldBe` []
      installs f `shouldBe` [("restate", both)]

  it "doesn't matter in a tool the manifest leaves out" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- scene sc
      void $ installOk sc env (onTool Codex ["other/restate"])
      p <- official dir ["{name: official/restate, tools: [claude-code]}"] >>= plan sc env
      installs p `shouldBe` [("restate", [ClaudeCode])]
      syncSkipped p `shouldBe` []

changedEntrySpec :: Spec
changedEntrySpec = describe "an entry that changed in its catalog" $ do
  let installedThen sc env entry = do
        (dir, _) <- addCat sc "official" [stored "restate", stored "plain"] []
        m <- official dir ["official/restate"]
        void $ installOk sc env (req ["restate"])
        change sc "official" dir [("catalog.yaml", catalogYaml (entry <> [stored "plain"])), newRestate]
        plan sc env m
      untouched p = do
        syncPlanIsEmpty p `shouldBe` True
      retired = (stored "restate") {eStatus = Just "retired", eReplacedBy = Just "plain"}

  it "reports a removed entry and leaves its install" $
    withScene $ \sc -> do
      env <- withTools sc
      p <- installedThen sc env []
      untouched p
      syncSkipped p `shouldBe` [("official/restate", SkipUpgrade [CantUpgrade "official/restate" EntryRemoved])]

  it "reports a retired entry and leaves its install" $
    withScene $ \sc -> do
      env <- withTools sc
      p <- installedThen sc env [retired]
      untouched p
      syncSkipped p `shouldBe` [("official/restate", SkipUpgrade [UpgradeRetired "official/restate" (Just "official/plain")])]

  it "reports a planned entry and leaves its install" $
    withScene $ \sc -> do
      env <- withTools sc
      p <- installedThen sc env [planned "restate"]
      untouched p
      syncSkipped p `shouldBe` [("official/restate", SkipUpgrade [CantUpgrade "official/restate" NowPlanned])]

  it "reports retired and planned entries that aren't installed, even with force" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [retired, stored "plain", planned "later"] []
      p <- official dir ["official/restate", "official/later"] >>= planForced sc env
      installs p `shouldBe` []
      syncSkipped p
        `shouldBe` [ ("official/restate", SkipInstall [IsRetired "official/restate" (Just "official/plain")])
                   , ("official/later", SkipInstall [IsPlanned "official/later"])
                   ]

  it "notes the replacement of a deprecated entry, and doesn't switch" $
    withScene $ \sc -> do
      env <- withTools sc
      p <- installedThen sc env [(stored "restate") {eStatus = Just "deprecated", eReplacedBy = Just "plain"}]
      syncNotes p `shouldMention` ["official/restate", "deprecated", "official/plain"]
      syncSkipped p `shouldBe` []
      installs p `shouldBe` []
      upgrades p `shouldBe` [("restate", both)]

  it "skips the upgrade of a broken entry, unless forced" $
    withScene $ \sc -> do
      env <- withTools sc
      p <- installedThen sc env [(stored "restate") {eStatus = Just "broken", eCaveats = Just "Crashes."}]
      upgrades p `shouldBe` []
      syncSkipped p `shouldBe` [("official/restate", SkipUpgrade [UpgradeBroken "official/restate"])]

cliSpec :: Spec
cliSpec = describe "CLIs" $ do
  let cli = (stored "standup") {eType = "cli", eTools = ["claude-code"]}
      needy = (stored "needy") {eRequires = ["standup"]}
      program = "components/standup/bin/standup"
      scene sc = do
        (dir, _) <-
          mkRepo sc "official-catalog" $
            [("catalog.yaml", catalogYaml [cli, needy]), (program, "#!/bin/sh\necho hi\n"), ("components/standup/LICENSE", mit)]
              <> defaultFiles needy
        perms <- getPermissions (dir </> program)
        setPermissions (dir </> program) (setOwnerExecutable True perms)
        void (git dir ["commit", "-q", "-am", "executable"])
        addUrl sc "official" dir
        pure dir

  it "installs a CLI into no tool, then has nothing to do" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- scene sc
      m <- official dir ["official/standup"]
      p <- plan sc env m
      installs p `shouldBe` [("standup", [])]
      map planCommand (syncInstall p) `shouldBe` [Just (home sc </> ".local" </> "bin" </> "standup")]
      apply sc p
      again <- plan sc env m
      syncPlanIsEmpty again `shouldBe` True
      change sc "official" dir [("components/standup/more.txt", "more\n")]
      upgrades <$> plan sc env m `shouldReturn` [("standup", [])]

  it "installs a skill beside the CLI it requires" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- scene sc
      p <- official dir ["official/needy", "official/standup"] >>= plan sc env
      installs p `shouldBe` [("needy", both), ("standup", [])]
      syncSkipped p `shouldBe` []

  -- SPEC GAP: a tools list on a CLI. Assumed to be a note, because "a CLI
  -- has no tools".
  it "notes a tools list on a CLI, and installs it" $
    withScene $ \sc -> do
      env <- withTools sc
      dir <- scene sc
      p <- official dir ["{name: official/standup, tools: [codex]}"] >>= plan sc env
      installs p `shouldBe` [("standup", [])]
      syncNotes p `shouldMention` ["official/standup", "tools"]

otherSpec :: Spec
otherSpec = describe "catalogs that can't be read" $ do
  it "reports the entries of a catalog whose copy is missing" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      removePathForcibly (dirsCache (scDirs sc) </> "official")
      p <- official dir ["official/restate"] >>= plan sc env
      syncSkipped p `shouldBe` [("official/restate", SkipInstall [LookupSkipped "official/restate" [CacheMissing "official"]])]

  -- SPEC GAP: a subscriptions file with problems. The plan has no place for
  -- an error, so each entry is assumed to be skipped with it.
  it "skips every entry when the subscriptions file has problems" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      writeUtf8 (dirsSubscriptions (scDirs sc)) "format: [\n"
      p <- official dir ["official/restate"] >>= plan sc env
      syncPlanIsEmpty p `shouldBe` True
      case syncSkipped p of
        [("official/restate", SkipInstall [LoadFailed (SubscriptionsProblems _)])] -> pure ()
        other -> expectationFailure (show other)

renderSpec :: Spec
renderSpec = describe "renderSyncPlan" $ do
  it "shows catalogs to follow with their entries, then upgrades, installs, and adoptions" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap", stored "plain"] []
      void $ installOk sc env (onTool ClaudeCode ["restate"])
      void $ installOk sc env (req ["plain"])
      change sc "official" dir [newRestate]
      m <-
        manifestOf
          ["official: " <> urlOf dir, "team: {url: \"https://git.example.com/c\", ref: dev}"]
          ["team/a", "{name: official/restate, tools: [claude-code]}", "official/recap", "official/plain", "team/b"]
      shown <- Text.lines . renderSyncPlan <$> plan sc env m
      take 3 shown `shouldBe` ["follow team", "  from: https://git.example.com/c (dev)", "  for: team/a, team/b"]
      filter (not . Text.isPrefixOf " ") shown
        `shouldBe` ["follow team", "upgrade official/restate", "install official/recap", "adopt official/restate", "adopt official/plain"]
      drop (length shown - 3) shown
        `shouldBe` [ "adopt official/plain"
                   , "  installed in: " <> Text.pack (claudeSkills sc </> "plain")
                   , "                " <> Text.pack (codexSkills sc </> "plain")
                   ]

  it "shows nothing for an empty plan" $
    renderSyncPlan emptyPlan `shouldBe` ""

emptyPlan :: SyncPlan
emptyPlan = SyncPlan [] [] [] [] [] [] []

runSpec :: Spec
runSpec = describe "runSync" $ do
  -- A copy can fail after planning, such as when the catalog's copy loses
  -- a folder in between.
  let breakCopy sc n = removePathForcibly (dirsCache (scDirs sc) </> "official" </> "components" </> n)
      managed sc = map (\m -> (managedFolder m, managedCatalog m <> "/" <> managedEntry m)) <$> readManaged (scDirs sc)
      folders sc n = [(claudeSkills sc </> n, "official/" <> Text.pack n), (codexSkills sc </> n, "official/" <> Text.pack n)]

  it "installs after the entries each one requires, and records them" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "base", (stored "needy") {eRequires = ["base"]}, (stored "top") {eRequires = ["needy"]}] []
      m <- official dir ["official/top", "official/needy", "official/base"]
      r <- plan sc env m >>= runSync (scDirs sc)
      r `shouldBe` SyncResult ["official/base", "official/needy", "official/top"] [] []
      managed sc `shouldReturn` sort (folders sc "base" <> folders sc "needy" <> folders sc "top")
      again <- plan sc env m
      syncPlanIsEmpty again `shouldBe` True

  it "installs a requirement before the upgrade that needs it" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "base"] []
      void $ installOk sc env (req ["restate"])
      change sc "official" dir [("catalog.yaml", catalogYaml [(stored "restate") {eRequires = ["base"]}, stored "base"]), newRestate]
      p <- official dir ["official/restate", "official/base"] >>= plan sc env
      breakCopy sc "base"
      r <- runSync (scDirs sc) p
      map fst (resultFailed r) `shouldBe` ["official/base", "official/restate"]
      readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"

  it "leaves the other entries alone when one copy fails" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "one", stored "bad", stored "two"] []
      p <- official dir ["official/one", "official/bad", "official/two"] >>= plan sc env
      breakCopy sc "bad"
      r <- runSync (scDirs sc) p
      resultDone r `shouldBe` ["official/one", "official/two"]
      map fst (resultFailed r) `shouldBe` ["official/bad"]
      map snd (resultFailed r) `shouldSatisfy` all (Text.isPrefixOf "copying failed: ")
      managed sc `shouldReturn` sort (folders sc "one" <> folders sc "two")
      map installedEntry <$> readInstalls (scDirs sc) `shouldReturn` ["one", "one", "two", "two"]
      forM_ [claudeSkills sc, codexSkills sc] $ \d -> listDirectory d >>= (`shouldMatchList` ["one", "two"])

  -- SPEC GAP: an entry that requires one whose copy fails. The spec says a
  -- failed copy affects only its own entry, but installing the other would
  -- leave it without its requirement, which every other check refuses.
  it "doesn't install an entry without the one it requires" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [(stored "needy") {eRequires = ["base"]}, stored "base", stored "fine"] []
      p <- official dir ["official/needy", "official/base", "official/fine"] >>= plan sc env
      breakCopy sc "base"
      r <- runSync (scDirs sc) p
      resultDone r `shouldBe` ["official/fine"]
      map fst (resultFailed r) `shouldBe` ["official/base", "official/needy"]
      map snd (drop 1 (resultFailed r)) `shouldSatisfy` all (Text.isInfixOf "requires official/base")
      doesPathExist (claudeSkills sc </> "needy") `shouldReturn` False

  it "installs an entry whose requirement is installed and couldn't be upgraded" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", (stored "needy") {eRequires = ["restate"]}] []
      void $ installOk sc env (req ["restate"])
      change sc "official" dir [newRestate]
      p <- official dir ["official/restate", "official/needy"] >>= plan sc env
      breakCopy sc "restate"
      r <- runSync (scDirs sc) p
      -- restate was adopted, and then its upgrade failed.
      resultDone r `shouldMatchList` ["official/restate", "official/needy"]
      map fst (resultFailed r) `shouldBe` ["official/restate"]

  it "installs entries that require each other" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [(stored "one") {eRequires = ["two"]}, (stored "two") {eRequires = ["one"]}] []
      r <- official dir ["official/one", "official/two"] >>= plan sc env >>= runSync (scDirs sc)
      resultDone r `shouldMatchList` ["official/one", "official/two"]

  it "upgrades one tool and installs into another together, or does neither" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (onTool ClaudeCode ["restate"])
      change sc "official" dir [newRestate]
      m <- official dir ["official/restate"]
      p <- plan sc env m
      -- The folder above Codex's target can't be created.
      writeUtf8 (home sc </> ".agents") "in the way\n"
      failed <- runSync (scDirs sc) p
      map fst (resultFailed failed) `shouldBe` ["official/restate"]
      readUtf8 (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` skillMd "restate"
      removePathForcibly (home sc </> ".agents")
      r <- plan sc env m >>= runSync (scDirs sc)
      r `shouldBe` SyncResult ["official/restate"] [] []
      forM_ [claudeSkills sc, codexSkills sc] $ \d ->
        readUtf8 (d </> "restate" </> "SKILL.md") `shouldReturn` snd newRestate
      managed sc `shouldReturn` sort (folders sc "restate")

  it "records the new folder when a tool is added to an installed entry" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      let listing ts = official dir ["{name: official/restate, tools: [" <> ts <> "]}"]
      void $ listing "claude-code" >>= plan sc env >>= runSync (scDirs sc)
      map fst <$> managed sc `shouldReturn` [claudeSkills sc </> "restate"]
      void $ listing "claude-code, codex" >>= plan sc env >>= runSync (scDirs sc)
      managed sc `shouldReturn` sort (folders sc "restate")

  it "adopts a hand install without touching its files or the install record" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["restate"])
      let skill = claudeSkills sc </> "restate" </> "SKILL.md"
          times = mapM getModificationTime [skill, installRecordFile (scDirs sc)]
      before' <- times
      r <- official dir ["official/restate"] >>= plan sc env >>= runSync (scDirs sc)
      r `shouldBe` SyncResult ["official/restate"] [] []
      managed sc `shouldReturn` sort (folders sc "restate")
      times `shouldReturn` before'

  it "replaces another catalog's install with force, and records the new one" $
    withScene $ \sc -> do
      env <- withTools sc
      void $ addCat sc "other" [stored "restate"] []
      (dir, _) <- addCat sc "official" [stored "restate"] []
      void $ installOk sc env (req ["other/restate"])
      r <- official dir ["official/restate"] >>= planForced sc env >>= runSync (scDirs sc)
      resultDone r `shouldBe` ["official/restate"]
      map installedCatalog <$> readInstalls (scDirs sc) `shouldReturn` ["official", "official"]
      managed sc `shouldReturn` sort (folders sc "restate")

  it "writes the same installed.yaml as pantry install" $
    withScene $ \sc -> do
      env <- withTools sc
      (dir, _) <- addCat sc "official" [stored "restate", stored "recap"] []
      void $ official dir ["official/restate", "official/recap"] >>= plan sc env >>= runSync (scDirs sc)
      synced <- readUtf8 (installRecordFile (scDirs sc))
      void $ uninstallOk sc (ureq ["restate", "recap"])
      void $ installOk sc env (req ["restate", "recap"])
      readUtf8 (installRecordFile (scDirs sc)) `shouldReturn` synced
exitSpec :: Spec
exitSpec = describe "syncExitCode" $ do
  let skipping = emptyPlan {syncSkipped = [("official/bad", SkipInstall [IsBroken "official/bad" ""])]}
      failed = [("official/two", "copying failed: disk full")]

  it "is 0 when nothing was skipped and nothing failed" $ do
    syncExitCode emptyPlan (SyncResult [] [] []) `shouldBe` ExitSuccess
    syncExitCode emptyPlan (SyncResult ["official/one"] [] []) `shouldBe` ExitSuccess

  it "is 1 when no entry changed" $ do
    syncExitCode skipping (SyncResult [] [] []) `shouldBe` ExitFailure 1
    syncExitCode emptyPlan (SyncResult [] failed []) `shouldBe` ExitFailure 1

  it "is 2 when some entries changed and others didn't" $ do
    syncExitCode skipping (SyncResult ["official/one"] [] []) `shouldBe` ExitFailure 2
    syncExitCode emptyPlan (SyncResult ["official/one"] failed []) `shouldBe` ExitFailure 2
