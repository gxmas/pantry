-- | Tests for reading catalogs for @pantry list@ and @pantry show@, written
-- from docs/cli.md, docs/subscriptions.md, docs/catalog-format.md, and the
-- haddocks of "Pantry.Entries", not from any implementation.
--
-- Disk fixtures are built at runtime in a fresh scratch directory: local git
-- repositories made with the @git@ program and referred to by
-- @file:///absolute/path@ URLs, plus plain directories for @path@ catalogs.
-- The 'Dirs' always point inside the scratch directory.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.EntriesSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Catalog
  ( Catalog (..)
  , Component (..)
  , ComponentType (..)
  , Status (..)
  , Tool (..)
  , parseCatalog
  )
import Pantry.Catalogs
import Pantry.Color (Span (..), Style (..), renderSpans, spansText)
import Pantry.Entries
import Pantry.Yaml (Located (..))
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , createFileLink
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcess)
import Test.Hspec

-- ---------------------------------------------------------------------
-- Scratch environment

data Env = Env
  { envRoot :: FilePath
  , envDirs :: Dirs
  }

withEnv :: (Env -> IO a) -> IO a
withEnv action =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-entries"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly
    ( \root -> do
        createDirectoryIfMissing True (root </> "config" </> "pantry")
        action
          Env
            { envRoot = root
            , envDirs =
                Dirs
                  { dirsSubscriptions = root </> "config" </> "pantry" </> "catalogs.yaml"
                  , dirsState = root </> "state" </> "pantry" </> "catalogs.yaml"
                  , dirsCache = root </> "cache" </> "pantry" </> "catalogs"
                  }
            }
    )

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

writeSubs :: Env -> [Text] -> IO ()
writeSubs env = writeUtf8 (dirsSubscriptions (envDirs env)) . Text.unlines

cacheOf :: Env -> Text -> FilePath
cacheOf env name = dirsCache (envDirs env) </> Text.unpack name

-- ---------------------------------------------------------------------
-- Fixtures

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

-- | A new git repository under the scratch directory holding the given
-- files. Returns its path and the commit.
mkRepo :: Env -> FilePath -> [(FilePath, Text)] -> IO (FilePath, Text)
mkRepo env name files = do
  let dir = envRoot env </> "repos" </> name
  createDirectoryIfMissing True dir
  void (git dir ["init", "-q", "-b", "main"])
  void (git dir ["config", "user.email", "test@example.com"])
  void (git dir ["config", "user.name", "Test"])
  void (git dir ["config", "commit.gpgsign", "false"])
  commit <- commitFiles dir files
  pure (dir, commit)

-- | A plain directory holding a catalog, for @path@ catalogs.
mkPlain :: Env -> FilePath -> [(FilePath, Text)] -> IO FilePath
mkPlain env name files = do
  let dir = envRoot env </> "plain" </> name
  createDirectoryIfMissing True dir
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (dir </> reverse (dropWhile (/= '/') (reverse file)))
    writeUtf8 (dir </> file) contents
  pure dir

urlOf :: FilePath -> Text
urlOf dir = "file://" <> Text.pack dir

urlSub :: Text -> FilePath -> [Text]
urlSub name dir = ["  " <> name <> ":", "    url: " <> urlOf dir]

pathSub :: Text -> FilePath -> [Text]
pathSub name dir = ["  " <> name <> ":", "    path: " <> Text.pack dir]

subsHeader :: [Text]
subsHeader = ["format: 1", "catalogs:"]

-- | Add a repo as a url catalog with an explicit name.
addAs :: Env -> Text -> FilePath -> IO ()
addAs env name dir =
  addCatalog (envDirs env) (AddRequest (urlOf dir) (Just name) Nothing) >>= \case
    Right _ -> pure ()
    Left err -> expectationFailure ("fixture could not be added: " <> show err)

-- ---------------------------------------------------------------------
-- Catalog YAML

hash40 :: Text
hash40 = "37a77f767cd0a409a746e00bff005f6a9166d218"

catalogDoc :: [Text] -> Text
catalogDoc entries =
  Text.unlines $
    [ "format: 1"
    , "categories:"
    , "  explanation: Help you understand things."
    , "  workflow: Shape how work flows."
    ]
      <> if null entries then ["components: []"] else "components:" : concatMap Text.lines entries

-- | A referenced entry: no path, has @source.commit@.
refEntry :: Text -> Text -> Text -> Text -> Text -> Text
refEntry name ty cat status tools =
  Text.unlines
    [ "  - name: " <> name
    , "    type: " <> ty
    , "    category: " <> cat
    , "    status: " <> status
    , "    works_with: [" <> tools <> "]"
    , "    invocation: manual"
    , "    description: About " <> name <> "."
    , "    source:"
    , "      license: MIT"
    , "      repo: https://example.com/up"
    , "      path: up/" <> name
    , "      commit: " <> hash40
    ]

-- | A planned entry: neither path nor commit.
plannedEntry :: Text -> Text -> Text -> Text -> Text
plannedEntry name ty cat tools =
  Text.unlines
    [ "  - name: " <> name
    , "    type: " <> ty
    , "    category: " <> cat
    , "    works_with: [" <> tools <> "]"
    , "    invocation: auto"
    , "    description: Planned " <> name <> "."
    , "    source:"
    , "      license: MIT"
    , "      repo: https://example.com/up"
    , "      path: up/" <> name
    ]

-- | A stored entry at @components/NAME@. The directory needs a LICENSE.
storedEntry :: Text -> Text -> Text -> Text -> Text -> Text
storedEntry name ty cat status tools =
  Text.unlines
    [ "  - name: " <> name
    , "    type: " <> ty
    , "    category: " <> cat
    , "    path: components/" <> name
    , "    status: " <> status
    , "    works_with: [" <> tools <> "]"
    , "    invocation: manual"
    , "    description: Stored " <> name <> "."
    ]

licenseFile :: Text -> (FilePath, Text)
licenseFile name = ("components/" <> Text.unpack name </> "LICENSE", "MIT License\n")

invalidYaml :: Text
invalidYaml = "format: 1\nbogus: true\ncategories: {}\ncomponents: []\n"

-- | The components of a catalog document.
componentsOf :: Text -> [Component]
componentsOf yaml =
  case parseCatalog (BL.fromStrict (Encoding.encodeUtf8 yaml)) of
    Right catalog -> catalogComponents catalog
    Left problems -> error ("fixture does not parse: " <> show problems)

-- | The one component of a one-entry document.
oneComponent :: Text -> Component
oneComponent block = case componentsOf (catalogDoc [block]) of
  [c] -> c
  _ -> error "expected one component"

entryIn :: Text -> Text -> Entry
entryIn catalog block = Entry (CatalogRef catalog Nothing ("/cat/" <> Text.unpack catalog)) (oneComponent block)

entryName :: Entry -> (Text, Text)
entryName e = (refName (entryCatalog e), locValue (componentName (entryComponent e)))

skippedName :: Skipped -> Text
skippedName = \case
  NotFetched n -> n
  CacheMissing n -> n
  HasProblems n _ -> n

load :: Env -> IO ([Entry], [Skipped])
load env =
  loadEntries (envDirs env) >>= \case
    Right r -> pure r
    Left err -> expectationFailure ("loadEntries failed: " <> show err) >> pure ([], [])

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
  loadSpec
  matchesSpec
  findSpec
  renderEntriesSpec
  renderEntriesSpansSpec
  renderEntrySpec
  statusesSpec
  groupedSpec
  longSpec
  summarySpec
  namesSpec
  versionSpec

loadSpec :: Spec
loadSpec = describe "loadEntries" $ do
  it "reads a url catalog at the recorded commit, with its ref" $ withEnv $ \env -> do
    let yaml = catalogDoc [refEntry "alpha" "skill" "explanation" "ready" "claude-code"]
    (repo, commit) <- mkRepo env "tools" [("catalog.yaml", yaml)]
    writeSubs env ["format: 1", "catalogs: {}"]
    addAs env "tools" repo
    (entries, skipped) <- load env
    skipped `shouldBe` []
    entries
      `shouldBe` [Entry (CatalogRef "tools" (Just commit) (cacheOf env "tools")) c | c <- componentsOf yaml]
    Text.length commit `shouldBe` 40

  it "reads a stored entry of a url catalog" $ withEnv $ \env -> do
    let yaml = catalogDoc [storedEntry "beta" "agent" "workflow" "needs-work" "codex"]
    (repo, _) <- mkRepo env "stor" [("catalog.yaml", yaml), licenseFile "beta", ("components/beta/agent.toml", "name = \"beta\"\ndescription = \"Beta.\"\ndeveloper_instructions = \"Body\"\n")]
    writeSubs env ["format: 1", "catalogs: {}"]
    addAs env "stor" repo
    (entries, skipped) <- load env
    skipped `shouldBe` []
    map entryName entries `shouldBe` [("stor", "beta")]

  it "reads a path catalog as it is now, with no commit and its directory" $ withEnv $ \env -> do
    let yaml = catalogDoc [plannedEntry "gamma" "cli" "workflow" ""]
    dir <- mkPlain env "mine" [("catalog.yaml", yaml)]
    writeSubs env (subsHeader <> pathSub "mine" dir)
    (entries, skipped) <- load env
    skipped `shouldBe` []
    entries `shouldBe` [Entry (CatalogRef "mine" Nothing dir) c | c <- componentsOf yaml]

  it "sees edits to a path catalog made after the first read" $ withEnv $ \env -> do
    dir <- mkPlain env "mine" [("catalog.yaml", catalogDoc [plannedEntry "one" "cli" "workflow" ""])]
    writeSubs env (subsHeader <> pathSub "mine" dir)
    _ <- load env
    writeUtf8 (dir </> "catalog.yaml") (catalogDoc [plannedEntry "two" "cli" "workflow" ""])
    (entries, _) <- load env
    map entryName entries `shouldBe` [("mine", "two")]

  it "sorts by catalog name, then entry name" $ withEnv $ \env -> do
    zeta <-
      mkPlain env "zeta" [("catalog.yaml", catalogDoc [plannedEntry "b" "cli" "workflow" "", plannedEntry "a" "cli" "workflow" ""])]
    alpha <-
      mkPlain env "alpha" [("catalog.yaml", catalogDoc [plannedEntry "z" "cli" "workflow" "", plannedEntry "m" "cli" "workflow" ""])]
    writeSubs env (subsHeader <> pathSub "zeta" zeta <> pathSub "alpha" alpha)
    (entries, _) <- load env
    map entryName entries `shouldBe` [("alpha", "m"), ("alpha", "z"), ("zeta", "a"), ("zeta", "b")]

  it "returns a catalog with zero entries as no entries and no skip" $ withEnv $ \env -> do
    dir <- mkPlain env "empty" [("catalog.yaml", catalogDoc [])]
    writeSubs env (subsHeader <> pathSub "empty" dir)
    load env `shouldReturn` ([], [])

  it "returns nothing for an empty subscriptions list" $ withEnv $ \env -> do
    writeSubs env ["format: 1", "catalogs: {}"]
    load env `shouldReturn` ([], [])

  it "skips a url catalog with no recorded commit as NotFetched" $ withEnv $ \env -> do
    (repo, _) <- mkRepo env "never" [("catalog.yaml", catalogDoc [])]
    writeSubs env (subsHeader <> urlSub "never" repo)
    load env `shouldReturn` ([], [NotFetched "never"])

  it "skips a catalog whose cache folder was deleted as CacheMissing" $ withEnv $ \env -> do
    (repo, _) <- mkRepo env "gone" [("catalog.yaml", catalogDoc [refEntry "a" "skill" "workflow" "ready" "codex"])]
    writeSubs env ["format: 1", "catalogs: {}"]
    addAs env "gone" repo
    removePathForcibly (cacheOf env "gone")
    load env `shouldReturn` ([], [CacheMissing "gone"])

  it "skips a catalog whose cache folder is at another commit as CacheMissing" $ withEnv $ \env -> do
    (repo, _) <- mkRepo env "moved" [("catalog.yaml", catalogDoc [refEntry "a" "skill" "workflow" "ready" "codex"])]
    writeSubs env ["format: 1", "catalogs: {}"]
    addAs env "moved" repo
    void (git (cacheOf env "moved") ["-c", "user.email=t@example.com", "-c", "user.name=T", "-c", "commit.gpgsign=false", "commit", "-q", "--allow-empty", "-m", "drift"])
    load env `shouldReturn` ([], [CacheMissing "moved"])

  it "skips a catalog as NotFetched after its url is edited in the subscriptions file" $ withEnv $ \env -> do
    (repo, _) <- mkRepo env "moved-url" [("catalog.yaml", catalogDoc [refEntry "a" "skill" "workflow" "ready" "codex"])]
    (repo2, _) <- mkRepo env "moved-url-2" [("catalog.yaml", catalogDoc [refEntry "a" "skill" "workflow" "ready" "codex"])]
    writeSubs env ["format: 1", "catalogs: {}"]
    addAs env "moved" repo
    (loaded, _) <- load env
    map entryName loaded `shouldBe` [("moved", "a")]
    writeSubs env (subsHeader <> urlSub "moved" repo2)
    load env `shouldReturn` ([], [NotFetched "moved"])

  it "skips a catalog as NotFetched after its ref is edited in the subscriptions file" $ withEnv $ \env -> do
    (repo, _) <- mkRepo env "moved-ref" [("catalog.yaml", catalogDoc [refEntry "a" "skill" "workflow" "ready" "codex"])]
    writeSubs env ["format: 1", "catalogs: {}"]
    addAs env "moved" repo
    writeSubs env (subsHeader <> urlSub "moved" repo <> ["    ref: main"])
    load env `shouldReturn` ([], [NotFetched "moved"])

  it "skips a catalog as NotFetched when its state entry has no url" $ withEnv $ \env -> do
    (repo, commit) <- mkRepo env "old-state" [("catalog.yaml", catalogDoc [])]
    writeSubs env ["format: 1", "catalogs: {}"]
    addAs env "old" repo
    writeUtf8 (dirsState (envDirs env)) ("format: 1\ncatalogs:\n  old:\n    commit: " <> commit <> "\n")
    load env `shouldReturn` ([], [NotFetched "old"])

  it "skips a path catalog whose stored entry folder holds a symlink, with its problems" $ withEnv $ \env -> do
    dir <-
      mkPlain
        env
        "linked"
        [ ("catalog.yaml", catalogDoc [storedEntry "s" "skill" "workflow" "ready" "codex"])
        , ("components/s/LICENSE", "MIT\n")
        , ("components/s/SKILL.md", "body\n")
        , ("shared.md", "shared\n")
        ]
    createFileLink ("../../shared.md") (dir </> "components" </> "s" </> "link.md")
    writeSubs env (subsHeader <> pathSub "linked" dir)
    (entries, skipped) <- load env
    entries `shouldBe` []
    map skippedName skipped `shouldBe` ["linked"]
    case skipped of
      [HasProblems _ (_ : _)] -> pure ()
      other -> expectationFailure ("unexpected " <> show other)

  it "skips an invalid path catalog with its problems and still loads the others" $ withEnv $ \env -> do
    bad <- mkPlain env "bad" [("catalog.yaml", invalidYaml)]
    good <- mkPlain env "good" [("catalog.yaml", catalogDoc [plannedEntry "ok" "cli" "workflow" ""])]
    writeSubs env (subsHeader <> pathSub "bad" bad <> pathSub "good" good)
    (entries, skipped) <- load env
    map entryName entries `shouldBe` [("good", "ok")]
    case skipped of
      [HasProblems "bad" problems] -> problems `shouldSatisfy` (not . null)
      other -> expectationFailure ("unexpected skipped list: " <> show other)

  it "lists skipped catalogs sorted by name" $ withEnv $ \env -> do
    zz <- mkPlain env "zz" [("catalog.yaml", invalidYaml)]
    aa <- mkPlain env "aa" [("catalog.yaml", invalidYaml)]
    (repo, _) <- mkRepo env "mm" [("catalog.yaml", catalogDoc [])]
    writeSubs env (subsHeader <> pathSub "zz" zz <> urlSub "mm" repo <> pathSub "aa" aa)
    (entries, skipped) <- load env
    entries `shouldBe` []
    map skippedName skipped `shouldBe` ["aa", "mm", "zz"]

  it "returns Left SubscriptionsProblems for a broken subscriptions file" $ withEnv $ \env -> do
    writeSubs env ["format: 1", "catalogs: 5"]
    loadEntries (envDirs env) >>= \case
      Left (SubscriptionsProblems (_ : _)) -> pure ()
      other -> expectationFailure ("expected SubscriptionsProblems, got " <> show other)

-- ---------------------------------------------------------------------

skillEntry, agentEntry, hookReady, plannedCli, needsWork :: Entry
skillEntry = entryIn "official" (refEntry "restate" "skill" "explanation" "ready" "claude-code, codex")
agentEntry = entryIn "mine" (refEntry "helper" "agent" "workflow" "ready" "cursor")
hookReady = entryIn "mine" (storedEntry "guard" "hook" "workflow" "ready" "claude-code")
plannedCli = entryIn "official" (plannedEntry "tool" "cli" "workflow" "codex")
needsWork = entryIn "official" (refEntry "rough" "skill" "explanation" "needs-work" "claude-code")

matchesSpec :: Spec
matchesSpec = describe "matches" $ do
  let allEntries = [skillEntry, agentEntry, hookReady, plannedCli, needsWork]
      keep f = map entryName (filter (matches f) allEntries)

  it "keeps everything with noFilter" $
    keep noFilter `shouldBe` map entryName allEntries

  it "filters by catalog" $
    keep noFilter {filterCatalog = Just "mine"} `shouldBe` [("mine", "helper"), ("mine", "guard")]

  it "matches no entry for a catalog nobody has" $
    keep noFilter {filterCatalog = Just "nope"} `shouldBe` []

  it "filters by type" $ do
    keep noFilter {filterType = Just Skill} `shouldBe` [("official", "restate"), ("official", "rough")]
    keep noFilter {filterType = Just Cli} `shouldBe` [("official", "tool")]
    keep noFilter {filterType = Just Library} `shouldBe` []

  it "filters by a tool in works_with, including when there are several" $ do
    keep noFilter {filterTool = Just Codex} `shouldBe` [("official", "restate"), ("official", "tool")]
    keep noFilter {filterTool = Just ClaudeCode}
      `shouldBe` [("official", "restate"), ("mine", "guard"), ("official", "rough")]
    keep noFilter {filterTool = Just Cursor} `shouldBe` [("mine", "helper")]

  it "filters by category" $ do
    keep noFilter {filterCategory = Just "explanation"} `shouldBe` [("official", "restate"), ("official", "rough")]
    keep noFilter {filterCategory = Just "missing"} `shouldBe` []

  -- SPEC GAP: category names are compared exactly, with case.
  it "compares the category exactly" $
    keep noFilter {filterCategory = Just "Explanation"} `shouldBe` []

  it "with --ready keeps only ready entries, dropping needs-work and planned" $
    keep noFilter {filterReady = True}
      `shouldBe` [("official", "restate"), ("mine", "helper"), ("mine", "guard")]

  it "requires every set field to match" $ do
    keep (Filter (Just "official") (Just Skill) (Just ClaudeCode) (Just "explanation") False [] False)
      `shouldBe` [("official", "restate"), ("official", "rough")]
    keep (Filter (Just "official") (Just Skill) (Just ClaudeCode) (Just "explanation") True [] False)
      `shouldBe` [("official", "restate")]
    keep (Filter (Just "mine") (Just Skill) Nothing Nothing False [] False) `shouldBe` []
    keep (Filter (Just "mine") Nothing (Just Codex) Nothing False [] False) `shouldBe` []
    keep (Filter Nothing (Just Hook) Nothing (Just "workflow") True [] False) `shouldBe` [("mine", "guard")]

  describe "hidden and retired entries" $ do
    let hidden = withExtras "secret" "ready" ["    hidden: true"]
        retired = withExtras "gone" "retired" ["    caveats: Gone."]
        unlisted = [skillEntry, hidden, retired, plannedCli]
        keepU f = map entryName (filter (matches f) unlisted)

    it "leaves them out by default" $
      keepU noFilter `shouldBe` [("official", "restate"), ("official", "tool")]

    it "keeps them with --all" $
      keepU noFilter {filterAll = True} `shouldBe` map entryName unlisted

    it "leaves out a retired entry asked for with --status but not --all" $ do
      keepU noFilter {filterStatuses = [Just Retired]} `shouldBe` []
      keepU noFilter {filterStatuses = [Just Retired], filterAll = True} `shouldBe` [("official", "gone")]

  describe "--status" $ do
    let byStatus = [entryIn "c" (refEntry st "skill" "workflow" st "codex") | st <- ["experimental", "ready", "needs-work", "broken", "deprecated", "retired"]] <> [entryIn "c" (plannedEntry "planned" "skill" "workflow" "codex")]
        names f = map snd (map entryName (filter (matches f) byStatus))

    it "keeps any status when not given" $
      names noFilter {filterAll = True} `shouldBe` ["experimental", "ready", "needs-work", "broken", "deprecated", "retired", "planned"]

    it "keeps exactly the statuses given" $
      names noFilter {filterStatuses = [Just Broken, Just Deprecated]} `shouldBe` ["broken", "deprecated"]

    it "keeps planned entries for planned" $
      names noFilter {filterStatuses = [Nothing]} `shouldBe` ["planned"]

    it "works with --ready" $ do
      names noFilter {filterStatuses = [Just Ready, Just Broken], filterReady = True} `shouldBe` ["ready"]
      names noFilter {filterStatuses = [Just Broken], filterReady = True} `shouldBe` []

-- ---------------------------------------------------------------------

findSpec :: Spec
findSpec = describe "findEntry" $ do
  let a = entryIn "alpha" (refEntry "shared" "skill" "workflow" "ready" "codex")
      b = entryIn "beta" (refEntry "shared" "skill" "workflow" "ready" "codex")
      only = entryIn "beta" (refEntry "solo" "skill" "workflow" "ready" "codex")
      entries = [a, b, only]
      catalogs = ["alpha", "beta", "skipped"]

  it "finds CATALOG/ENTRY" $ do
    findEntry catalogs "alpha/shared" entries `shouldBe` Found a
    findEntry catalogs "beta/shared" entries `shouldBe` Found b

  it "finds a bare name that only one catalog has" $
    findEntry catalogs "solo" entries `shouldBe` Found only

  it "reports a bare name in two catalogs as Ambiguous, sorted by catalog" $ do
    findEntry catalogs "shared" entries `shouldBe` Ambiguous [a, b]
    -- Input order must not matter.
    findEntry catalogs "shared" [only, b, a] `shouldBe` Ambiguous [a, b]

  it "reports NoEntry for an unknown bare name" $
    findEntry catalogs "missing" entries `shouldBe` NoEntry

  it "reports NoEntry for a known catalog without that entry" $
    findEntry catalogs "alpha/solo" entries `shouldBe` NoEntry

  it "reports NoCatalog with the catalog name for an unknown catalog" $
    findEntry catalogs "nope/shared" entries `shouldBe` NoCatalog "nope"

  it "reports NoEntry, not NoCatalog, for a catalog that is known but skipped" $
    findEntry catalogs "skipped/anything" entries `shouldBe` NoEntry

  it "reports NoEntry on an empty entry list" $
    findEntry catalogs "alpha/shared" [] `shouldBe` NoEntry

  -- SPEC GAP: a name with an empty side, such as "alpha/", has no entry
  -- named "" and is a known catalog, so it gives NoEntry.
  it "reports NoEntry for a known catalog with an empty entry name" $
    findEntry catalogs "alpha/" entries `shouldBe` NoEntry

-- ---------------------------------------------------------------------

renderEntriesSpec :: Spec
renderEntriesSpec = describe "renderEntries" $ do
  -- SPEC GAP: docs show lines without saying whether the last ends in a
  -- newline. Assume every line, header included, ends with one, and that
  -- the last column (DESCRIPTION) isn't padded.
  let restate =
        Entry
          (CatalogRef "official" (Just (Text.replicate 40 "c")) "/c/official")
          (oneComponent restateBlock)
      restateBlock =
        Text.unlines
          [ "  - name: restate"
          , "    type: skill"
          , "    category: explanation"
          , "    path: components/restate"
          , "    status: ready"
          , "    works_with: [claude-code, codex]"
          , "    invocation: manual"
          , "    description: Has the agent say back what it thinks you want and why."
          ]

  it "prints nothing for no entries" $
    renderEntries [] `shouldBe` ""

  it "prints the header and a line, matching the docs example" $
    renderEntries [restate]
      `shouldBe` Text.unlines
        [ "NAME              TYPE   STATUS  TOOLS              DESCRIPTION"
        , "official/restate  skill  ready   claude-code,codex  Has the agent say back what it thinks you want and why."
        ]

  it "pads each column to its longest value, header included" $
    renderEntries [skillEntry, agentEntry, plannedCli]
      `shouldBe` Text.unlines
        [ "NAME              TYPE   STATUS   TOOLS              DESCRIPTION"
        , "official/restate  skill  ready    claude-code,codex  About restate."
        , "mine/helper       agent  ready    cursor             About helper."
        , "official/tool     cli    planned  codex              Planned tool."
        ]

  it "shows needs-work and planned statuses and - for no tools" $ do
    let noTools = entryIn "c" (plannedEntry "idea" "library" "workflow" "")
        out = Text.lines (renderEntries [needsWork, noTools])
    length out `shouldBe` 3
    (out !! 1) `shouldSatisfy` Text.isInfixOf "needs-work"
    (out !! 2) `shouldSatisfy` Text.isInfixOf "planned"
    map Text.words (drop 2 out) `shouldSatisfy` all (elem "-")

  it "prints entries in the order given" $ do
    let out = Text.lines (renderEntries [needsWork, skillEntry])
    map (Text.takeWhile (/= ' ')) (drop 1 out) `shouldBe` ["official/rough", "official/restate"]

-- ---------------------------------------------------------------------

renderEntriesSpansSpec :: Spec
renderEntriesSpansSpec = describe "renderEntriesSpans" $ do
  let noTools = entryIn "c" (plannedEntry "idea" "library" "workflow" "")
      samples =
        [ []
        , [skillEntry]
        , [skillEntry, agentEntry, plannedCli]
        , [needsWork, noTools, skillEntry]
        ]
      styled spans = [(st, Text.strip t) | Span (Just st) t <- spans]
      boldWords spans = concatMap (Text.words . snd) (filter ((== Bold) . fst) (styled spans))

  it "has the text of renderEntries" $
    mapM_ (\es -> spansText (renderEntriesSpans es) `shouldBe` renderEntries es) samples

  it "is empty for no entries" $
    spansText (renderEntriesSpans []) `shouldBe` ""

  it "colors nothing for no entries" $
    styled (renderEntriesSpans []) `shouldBe` []

  -- SPEC GAP: the header may be one bold span or one per word, so compare
  -- the words of the bold spans.
  it "makes the header words bold" $
    boldWords (renderEntriesSpans [skillEntry])
      `shouldBe` ["NAME", "TYPE", "STATUS", "TOOLS", "DESCRIPTION"]

  it "colors ready green, needs-work yellow, and planned dim" $
    filter ((/= Bold) . fst) (styled (renderEntriesSpans [skillEntry, needsWork, plannedCli]))
      `shouldBe` [(Green, "ready"), (Yellow, "needs-work"), (Dim, "planned")]

  it "colors only the status word, not other columns or descriptions" $
    filter ((/= Bold) . fst) (styled (renderEntriesSpans [skillEntry, agentEntry]))
      `shouldBe` [(Green, "ready"), (Green, "ready")]

-- ---------------------------------------------------------------------

-- | A field line: two spaces, then the label and colon padded to 16, then a
-- space.
fld :: Text -> Text -> Text
fld label value = "  " <> Text.justifyLeft 17 ' ' (label <> ":") <> value

-- | A continuation line of a list field, aligned under the first value.
cont :: Text -> Text
cont value = Text.replicate 19 " " <> value

restateStored :: Entry
restateStored =
  Entry
    (CatalogRef "official" (Just ("cec9076" <> Text.replicate 33 "a")) "/cache/official")
    (oneComponent block)
  where
    block =
      Text.unlines
        [ "  - name: restate"
        , "    type: skill"
        , "    category: explanation"
        , "    path: components/restate"
        , "    status: ready"
        , "    works_with: [claude-code, codex]"
        , "    invocation: manual"
        , "    description: Has the agent say back what it thinks you want and why."
        , "    source:"
        , "      license: MIT"
        , "      repo: https://github.com/cursor/plugins"
        , "      path: pstack/skills/in-your-own-words"
        , "      commit: " <> hash40
        , "      name: in-your-own-words"
        , "      note: The copy renames the skill from in-your-own-words to restate."
        ]

fullBlock :: Text
fullBlock =
  Text.unlines
    [ "  - name: self-review"
    , "    type: skill"
    , "    category: workflow"
    , "    tags: [quality, hooks]"
    , "    path: components/self-review"
    , "    status: needs-work"
    , "    works_with: [claude-code, cursor]"
    , "    invocation: auto"
    , "    description: Checks the changes."
    , "    use_when:"
    , "      - Before a turn ends"
    , "      - After large edits"
    , "    requires: [restate, other]"
    , "    includes:"
    , "      - {type: hook, name: self-review-check}"
    , "      - {type: script, name: hook.py}"
    , "    caveats: Slow on big repos."
    , "    source:"
    , "      license: MIT"
    , "      repo: https://example.com/up"
    , "      path: up/self-review"
    , "      commit: " <> hash40
    , "      name: reviewer"
    , "      note: Reworked."
    ]

renderEntrySpec :: Spec
renderEntrySpec = describe "renderEntry" $ do
  -- SPEC GAP: assume the output ends with a newline after the last line.
  it "matches the docs example for the stored restate entry" $
    renderEntry restateStored
      `shouldBe` Text.unlines
        [ "official/restate"
        , "  description:     Has the agent say back what it thinks you want and why."
        , "  type:            skill"
        , "  category:        explanation"
        , "  status:          ready"
        , "  works with:      claude-code, codex"
        , "  invocation:      manual"
        , "  catalog:         official at cec9076"
        , "  install from:    the catalog, components/restate"
        , "  upstream:        https://github.com/cursor/plugins pstack/skills/in-your-own-words"
        , "  upstream commit: 37a77f767cd0a409a746e00bff005f6a9166d218"
        , "  upstream name:   in-your-own-words"
        , "  license:         MIT"
        , "  note:            The copy renames the skill from in-your-own-words to restate."
        ]

  -- SPEC GAP: tags and requires are "joined by commas"; assume ", " as the
  -- docs example does for works with. Values align at a fixed column (the
  -- width of the longest label, "upstream commit:"), even when that field
  -- is absent.
  it "shows every field in order, lists one per line, and includes as TYPE NAME" $
    renderEntry (Entry (CatalogRef "mine" Nothing "/home/me/cat") (oneComponent fullBlock))
      `shouldBe` Text.unlines
        [ "mine/self-review"
        , fld "description" "Checks the changes."
        , fld "type" "skill"
        , fld "category" "workflow"
        , fld "tags" "quality, hooks"
        , fld "status" "needs-work"
        , fld "works with" "claude-code, cursor"
        , fld "invocation" "auto"
        , fld "use when" "Before a turn ends"
        , cont "After large edits"
        , fld "requires" "restate, other"
        , fld "includes" "hook self-review-check"
        , cont "script hook.py"
        , fld "caveats" "Slow on big repos."
        , fld "catalog" "mine in /home/me/cat"
        , fld "install from" "the catalog, components/self-review"
        , fld "upstream" "https://example.com/up up/self-review"
        , fld "upstream commit" hash40
        , fld "upstream name" "reviewer"
        , fld "license" "MIT"
        , fld "note" "Reworked."
        ]

  it "shows a url catalog as NAME at the first 7 characters of the commit" $
    renderEntry restateStored `shouldSatisfy` Text.isInfixOf (fld "catalog" "official at cec9076" <> "\n")

  it "shows a path catalog as NAME in DIRECTORY" $
    renderEntry (Entry (CatalogRef "mine" Nothing "/x/y") (entryComponent skillEntry))
      `shouldSatisfy` Text.isInfixOf (fld "catalog" "mine in /x/y" <> "\n")

  it "installs a referenced entry from upstream at the first 7 characters of its commit" $
    renderEntry skillEntry
      `shouldSatisfy` Text.isInfixOf (fld "install from" ("upstream at " <> Text.take 7 hash40) <> "\n")

  it "installs a planned entry from nowhere yet" $
    renderEntry plannedCli `shouldSatisfy` Text.isInfixOf (fld "install from" "not installable yet" <> "\n")

  it "shows status planned for a planned entry" $
    renderEntry plannedCli `shouldSatisfy` Text.isInfixOf (fld "status" "planned" <> "\n")

  it "starts with CATALOG/ENTRY on its own line" $
    take 1 (Text.lines (renderEntry skillEntry)) `shouldBe` ["official/restate"]

  it "leaves out fields the entry doesn't have" $ do
    let out = renderEntry plannedCli
        has label = any (Text.isPrefixOf ("  " <> label <> ":")) (Text.lines out)
    mapM_ (\l -> has l `shouldBe` False) ["tags", "use when", "requires", "includes", "caveats", "upstream commit", "upstream name", "note"]
    mapM_ (\l -> has l `shouldBe` True) ["description", "type", "category", "status", "works with", "invocation", "catalog", "install from", "upstream", "license"]

  it "leaves out upstream fields for an entry written in the catalog itself" $ do
    let own = entryIn "mine" (storedEntry "plain" "script" "workflow" "ready" "codex")
        lbls = map (Text.takeWhile (/= ':') . Text.strip) (Text.lines (renderEntry own))
    lbls `shouldNotContain` ["upstream"]
    lbls `shouldNotContain` ["upstream commit"]
    lbls `shouldNotContain` ["upstream name"]
    lbls `shouldNotContain` ["license"]
    lbls `shouldNotContain` ["note"]

-- ---------------------------------------------------------------------

-- | A referenced entry with the given status and extra lines.
withExtras :: Text -> Text -> [Text] -> Entry
withExtras name st extras = entryIn "official" (refEntry name "skill" "explanation" st "claude-code" <> Text.unlines extras)

statusesSpec :: Spec
statusesSpec = describe "the statuses beyond ready and needs-work" $ do
  let newStatuses = ["experimental", "broken", "deprecated", "retired"]

  it "parses each new status and shows it in pantry show" $
    forM_ newStatuses $ \st ->
      renderEntry (withExtras "x" st []) `shouldSatisfy` Text.isInfixOf (fld "status" st <> "\n")

  it "shows each new status in pantry list" $
    forM_ newStatuses $ \st ->
      renderEntries [withExtras "x" st []] `shouldSatisfy` Text.isInfixOf st

  it "colors experimental cyan, broken red, deprecated yellow, and retired dim" $
    [ (st, Text.strip t)
    | Span (Just st) t <- renderEntriesSpans (map (\st' -> withExtras st' st' []) newStatuses)
    , st /= Bold
    ]
      `shouldBe` [(Cyan, "experimental"), (Red, "broken"), (Yellow, "deprecated"), (Dim, "retired")]

  it "shows replaced by right after status, and hidden after that" $ do
    let e = withExtras "old" "deprecated" ["    replaced_by: new", "    hidden: true"]
        out = Text.lines (renderEntry e)
    take 3 (dropWhile (not . ("  status:" `Text.isPrefixOf`)) out)
      `shouldBe` [fld "status" "deprecated", fld "replaced by" "new", fld "hidden" "yes"]

  it "leaves out replaced by and hidden when they aren't set" $ do
    let out = renderEntry (withExtras "x" "ready" ["    hidden: false"])
    out `shouldNotSatisfy` Text.isInfixOf "replaced by:"
    out `shouldNotSatisfy` Text.isInfixOf "hidden:"

  describe "isListed" $ do
    it "is False for a hidden entry" $
      isListed (entryComponent (withExtras "x" "ready" ["    hidden: true"])) `shouldBe` False
    it "is False for a retired entry" $
      isListed (entryComponent (withExtras "x" "retired" ["    caveats: Gone."])) `shouldBe` False
    it "is True for a ready entry" $
      isListed (entryComponent skillEntry) `shouldBe` True
    it "is True for an entry with hidden: false" $
      isListed (entryComponent (withExtras "x" "ready" ["    hidden: false"])) `shouldBe` True
    it "is True for a planned, broken, deprecated, or experimental entry" $ do
      isListed (entryComponent plannedCli) `shouldBe` True
      forM_ ["broken", "deprecated", "experimental"] $ \st ->
        isListed (entryComponent (withExtras "x" st ["    caveats: Note."])) `shouldBe` True

  it "pantry show prints replaced_by and hidden from the all-fields fixture" $ do
    bytes <- BL.readFile ("test" </> "fixtures" </> "all-fields" </> "catalog.yaml")
    catalog <- either (\ps -> fail ("all-fields does not parse: " <> show ps)) pure (parseCatalog bytes)
    case [c | c <- catalogComponents catalog, locValue (componentName c) == "eta"] of
      [c] -> do
        let out = renderEntry (Entry (CatalogRef "full" Nothing "/cat") c)
        out `shouldSatisfy` Text.isInfixOf (fld "replaced by" "beta" <> "\n")
        out `shouldSatisfy` Text.isInfixOf (fld "hidden" "yes" <> "\n")
      _ -> expectationFailure "all-fields has no entry named eta"

-- ---------------------------------------------------------------------

-- | A referenced entry in a catalog, with this description.
described :: Text -> Text -> Text -> Text -> Text -> Text -> Entry
described catalog name ty st tools desc =
  entryIn catalog (Text.replace ("About " <> name <> ".") desc (refEntry name ty "explanation" st tools))

-- | A planned entry in a catalog.
plannedIn :: Text -> Text -> Text -> Text -> Entry
plannedIn catalog name ty tools = entryIn catalog (plannedEntry name ty "workflow" tools)

offScreen, terminal80 :: Screen
offScreen = Screen False 80
terminal80 = Screen True 80

groupedText :: Screen -> [Entry] -> Text
groupedText screen = spansText . renderGroupedSpans screen

groupedSpec :: Spec
groupedSpec = describe "renderGroupedSpans" $ do
  let styled spans = [(st, t) | Span (Just st) t <- spans]
      shared =
        [ described "staples" "brief" "skill" "ready" "claude-code, codex" "Turns a skill idea into an authoring prompt."
        , described "staples" "plain" "skill" "ready" "claude-code, codex" "Rewords text so it reads clearly."
        ]

  it "is what renderListSpans prints for the grouped format" $
    forM_ [offScreen, terminal80, Screen True 30] $ \screen ->
      renderListSpans Grouped screen shared `shouldBe` renderGroupedSpans screen shared

  it "prints nothing for no entries" $ do
    renderGroupedSpans offScreen [] `shouldBe` []
    renderGroupedSpans terminal80 [] `shouldBe` []

  it "puts shared tools on the heading, right-aligned to the widest row" $
    groupedText offScreen shared
      `shouldBe` Text.unlines
        [ "2 entries"
        , ""
        , "staples" <> Text.replicate 24 " " <> "for claude-code, codex"
        , "  brief  Turns a skill idea into an authoring prompt."
        , "  plain  Rewords text so it reads clearly."
        ]

  it "treats the same tools in another order as shared" $
    groupedText offScreen [described "c" "a" "skill" "ready" "codex, claude-code" "A.", described "c" "b" "skill" "ready" "claude-code, codex" "B."]
      `shouldSatisfy` Text.isInfixOf "c  for claude-code, codex\n  a  A.\n  b  B.\n"

  it "leaves the tools off the heading when every entry has none" $
    groupedText offScreen [plannedIn "c" "idea" "skill" ""]
      `shouldBe` Text.unlines ["1 entry, 1 planned", "", "c", "~ idea  Planned idea.", "", "~ planned"]

  it "shows tools on each row when they differ, with - for none" $
    groupedText offScreen
      [ described "mix" "one" "skill" "ready" "claude-code" "One."
      , described "mix" "two" "skill" "ready" "claude-code, codex" "Two."
      , plannedIn "mix" "zed" "skill" ""
      ]
      `shouldBe` Text.unlines
        [ "3 entries, 1 planned"
        , ""
        , "mix"
        , "  one  claude-code         One."
        , "  two  claude-code, codex  Two."
        , "~ zed  -                   Planned zed."
        , ""
        , "~ planned"
        ]

  it "shows a type only when it differs from the most common type of the catalog" $
    groupedText offScreen
      [ described "c" "a" "skill" "ready" "codex" "A."
      , described "c" "b" "cli" "ready" "codex" "B."
      , described "c" "c" "skill" "ready" "codex" "C."
      , described "d" "x" "agent" "ready" "codex" "X."
      , described "d" "y" "agent" "ready" "codex" "Y."
      ]
      `shouldBe` Text.unlines
        [ "5 entries"
        , ""
        , "c  for codex"
        , "  a       A."
        , "  b  cli  B."
        , "  c       C."
        , ""
        , "d  for codex"
        , "  x  X."
        , "  y  Y."
        ]

  -- SPEC GAP: #4 doesn't say which type is the most common on a tie.
  -- Pantry takes the first in the order of the catalog format's list.
  it "takes the first type in the catalog format's order on a tie" $
    groupedText offScreen [described "c" "a" "hook" "ready" "codex" "A.", described "c" "b" "agent" "ready" "codex" "B."]
      `shouldSatisfy` Text.isInfixOf "  a  hook  A.\n  b        B.\n"

  it "shows names without the catalog and one heading per catalog" $ do
    let out = groupedText offScreen [skillEntry, agentEntry, hookReady]
    out `shouldNotSatisfy` Text.isInfixOf "official/"
    out `shouldNotSatisfy` Text.isInfixOf "mine/"
    filter (`elem` ["mine", "official"]) (map (Text.takeWhile (/= ' ')) (Text.lines out)) `shouldBe` ["mine", "official"]

  it "puts a blank line between the summary and each catalog, and ends every heading's tools at the same column" $
    Text.lines (groupedText offScreen [skillEntry, agentEntry])
      `shouldBe` ["2 entries", "", "mine" <> Text.replicate 11 " " <> "for cursor", "  helper  About helper.", "", "official  for claude-code, codex", "  restate  About restate."]

  it "makes the catalog name bold" $
    filter ((== Bold) . fst) (styled (renderGroupedSpans offScreen [skillEntry, agentEntry]))
      `shouldBe` [(Bold, "mine"), (Bold, "official")]

  describe "markers" $ do
    it "marks needs-work with a yellow ! and lists it in the legend" $ do
      let spans = renderGroupedSpans offScreen [needsWork, skillEntry]
      spansText spans `shouldSatisfy` Text.isInfixOf "\n! rough"
      spansText spans `shouldSatisfy` Text.isSuffixOf "\n\n! needs work\n"
      filter ((/= Bold) . fst) (styled spans) `shouldBe` [(Yellow, "!"), (Yellow, "!")]

    it "marks planned with a dim ~ and lists it in the legend" $ do
      let spans = renderGroupedSpans offScreen [plannedCli, skillEntry]
      spansText spans `shouldSatisfy` Text.isInfixOf "\n~ tool"
      spansText spans `shouldSatisfy` Text.isSuffixOf "\n\n~ planned\n"
      filter ((/= Bold) . fst) (styled spans) `shouldBe` [(Dim, "~"), (Dim, "~")]

    it "lists both markers in one legend line, needs work first" $
      Text.lines (groupedText offScreen [plannedCli, needsWork, skillEntry])
        `shouldEndWith` ["", "! needs work   ~ planned"]

    it "has no legend and blank markers when every entry is ready" $ do
      let out = groupedText offScreen [skillEntry, agentEntry, hookReady]
      Text.lines out `shouldSatisfy` all (\l -> not ("!" `Text.isPrefixOf` l || "~" `Text.isPrefixOf` l))
      fmap fst (Text.unsnoc out) `shouldSatisfy` maybe False (not . Text.isSuffixOf "\n")
      styled (renderGroupedSpans offScreen [skillEntry]) `shouldBe` [(Bold, "official")]

    it "gives every status but ready a marker, in the order of the legend" $
      [(s, markerChar m, markerStyle m, markerLegend m) | (s, m) <- markers]
        `shouldBe` [ (Just Experimental, '?', Cyan, "experimental")
                   , (Just NeedsWork, '!', Yellow, "needs work")
                   , (Just Broken, 'x', Red, "broken")
                   , (Just Deprecated, 'v', Yellow, "deprecated")
                   , (Just Retired, '-', Dim, "retired")
                   , (Nothing, '~', Dim, "planned")
                   ]

    it "marks each new status in its style and lists only it in the legend" $
      forM_ [("experimental", "?", Cyan), ("broken", "x", Red), ("deprecated", "v", Yellow), ("retired", "-", Dim)] $ \(st, mark, style) -> do
        let spans = renderGroupedSpans offScreen [withExtras "e" st ["    caveats: Note."], skillEntry]
        spansText spans `shouldSatisfy` Text.isInfixOf ("\n" <> mark <> " e ")
        spansText spans `shouldSatisfy` Text.isSuffixOf ("\n\n" <> mark <> " " <> st <> "\n")
        filter ((/= Bold) . fst) (styled spans) `shouldBe` [(style, mark), (style, mark)]

    it "lists every marker that appears in one legend line, in order" $
      Text.lines (groupedText offScreen [plannedCli, withExtras "r" "retired" ["    caveats: Gone."], withExtras "b" "broken" ["    caveats: Bad."], withExtras "x" "experimental" [], needsWork, withExtras "d" "deprecated" ["    caveats: Old."]])
        `shouldEndWith` ["", "? experimental   ! needs work   x broken   v deprecated   - retired   ~ planned"]

    it "makes the name of a hidden entry dim" $ do
      let spans = renderGroupedSpans offScreen [withExtras "secret" "ready" ["    hidden: true"], skillEntry]
      filter ((/= Bold) . fst) (styled spans) `shouldBe` [(Dim, "secret")]

  describe "summary line" $ do
    it "counts entries, and needs-work and planned entries when there are any" $ do
      summaryText [Just Ready] `shouldBe` "1 entry"
      summaryText [Just Ready, Just Ready] `shouldBe` "2 entries"
      summaryText [Just NeedsWork] `shouldBe` "1 entry, 1 needs work"
      summaryText [Just NeedsWork, Just NeedsWork, Nothing, Just Ready] `shouldBe` "4 entries, 2 need work, 1 planned"
      summaryText [Nothing, Nothing] `shouldBe` "2 entries, 2 planned"

    it "counts each new status that appears" $ do
      summaryText [Just Ready, Just Broken] `shouldBe` "2 entries, 1 broken"
      summaryText [Just Experimental, Just Experimental, Just NeedsWork, Just NeedsWork, Just Broken, Just Deprecated, Just Retired, Just Retired, Nothing]
        `shouldBe` "9 entries, 2 experimental, 2 need work, 1 broken, 1 deprecated, 2 retired, 1 planned"

    it "is the first line" $
      take 1 (Text.lines (groupedText offScreen [needsWork, plannedCli])) `shouldBe` ["2 entries, 1 needs work, 1 planned"]

  describe "cutting descriptions" $ do
    let long = Text.unwords (replicate 30 "word")
        entries = [described "c" "a" "skill" "ready" "codex" long, described "c" "bb" "skill" "needs-work" "codex" "Short."]

    it "cuts each row to 80 columns with … in a terminal" $ do
      let out = groupedText terminal80 entries
      Text.lines out `shouldSatisfy` all ((<= 80) . Text.length)
      Text.lines out `shouldContain` ["  a   " <> Text.stripEnd (Text.take 73 long) <> "…"]
      out `shouldSatisfy` Text.isInfixOf "! bb  Short.\n"

    it "right-aligns the shared tools to the screen width in a terminal" $
      Text.lines (groupedText terminal80 entries) !! 2 `shouldBe` "c" <> Text.replicate 70 " " <> "for codex"

    it "cuts to the screen width it's given" $
      Text.lines (groupedText (Screen True 40) entries) `shouldSatisfy` all ((<= 40) . Text.length)

    it "never cuts when not in a terminal, whatever the width" $
      forM_ [Screen False 80, Screen False 20] $ \screen -> do
        let out = groupedText screen entries
        out `shouldSatisfy` Text.isInfixOf ("  a   " <> long <> "\n")
        out `shouldNotSatisfy` Text.isInfixOf "…"

    it "doesn't cut a row that fits" $
      groupedText terminal80 shared `shouldNotSatisfy` Text.isInfixOf "…"

  describe "cutToWidth" $ do
    it "keeps text that fits" $ do
      cutToWidth 5 "abcde" `shouldBe` "abcde"
      cutToWidth 10 "abc" `shouldBe` "abc"

    it "ends cut text with … within the width" $
      cutToWidth 5 "abcdefgh" `shouldBe` "abcd…"

    it "drops spaces before the …" $ do
      cutToWidth 6 "abc defgh" `shouldBe` "abc d…"
      cutToWidth 5 "abc defgh" `shouldBe` "abc…"

    it "gives … alone when there's no room" $ do
      cutToWidth 1 "abc" `shouldBe` "…"
      cutToWidth 0 "abc" `shouldBe` "…"

-- ---------------------------------------------------------------------

longText :: Screen -> [Entry] -> Text
longText screen = spansText . renderLongSpans screen

longSpec :: Spec
longSpec = describe "renderLongSpans" $ do
  let draft =
        described "emsxapi" "draft-drqs" "skill" "needs-work" "claude-code" $
          "Drafts plain-text DRQS notes (updates, replies, linking, transfers) that "
            <> "paste cleanly into the DRQS UI, with per-example Humio queries and links."

  it "is what renderListSpans prints for the long format" $
    forM_ [offScreen, terminal80, Screen True 30] $ \screen ->
      renderListSpans Long screen [draft, skillEntry] `shouldBe` renderLongSpans screen [draft, skillEntry]

  it "prints nothing for no entries" $ do
    renderLongSpans offScreen [] `shouldBe` []
    renderLongSpans terminal80 [] `shouldBe` []

  it "prints the card of #4, wrapped to 80 columns" $
    longText offScreen [draft]
      `shouldBe` Text.unlines
        [ "emsxapi/draft-drqs" <> Text.replicate 30 " " <> "skill · needs work · claude-code"
        , "    Drafts plain-text DRQS notes (updates, replies, linking, transfers) that"
        , "    paste cleanly into the DRQS UI, with per-example Humio queries and links."
        ]

  it "right-aligns type, status, and tools to the screen width" $
    forM_ [60, 80, 120] $ \w ->
      case Text.lines (longText (Screen True w) [skillEntry]) of
        first : _ -> do
          Text.length first `shouldBe` w
          first `shouldSatisfy` Text.isPrefixOf "official/restate  "
          first `shouldSatisfy` Text.isSuffixOf "  skill · ready · claude-code, codex"
        [] -> expectationFailure "no output"

  it "keeps two spaces after the name when the line doesn't fit" $
    take 1 (Text.lines (longText (Screen True 20) [skillEntry]))
      `shouldBe` ["official/restate  skill · ready · claude-code, codex"]

  it "leaves out the tools of an entry with none, and shows planned" $
    take 1 (Text.lines (longText offScreen [plannedIn "c" "idea" "skill" ""]))
      `shouldBe` ["c/idea" <> Text.replicate 59 " " <> "skill · planned"]

  it "colors only the status, in its --plain style" $ do
    [(st, t) | Span (Just st) t <- renderLongSpans offScreen [draft, skillEntry, plannedCli]]
      `shouldBe` [(Yellow, "needs work"), (Green, "ready"), (Dim, "planned")]

  it "puts a blank line between cards and none after the last" $
    longText offScreen [skillEntry, agentEntry]
      `shouldBe` Text.unlines
        [ "official/restate" <> Text.replicate 30 " " <> "skill · ready · claude-code, codex"
        , "    About restate."
        , ""
        , "mine/helper" <> Text.replicate 47 " " <> "agent · ready · cursor"
        , "    About helper."
        ]

  it "wraps the full description at the width it's given, in a terminal or not" $ do
    let long = Text.unwords (replicate 30 "word")
        e = described "c" "a" "skill" "ready" "codex" long
    forM_ [Screen True 40, Screen False 40] $ \screen -> do
      let body = drop 1 (Text.lines (longText screen [e]))
      body `shouldSatisfy` all ((<= 40) . Text.length)
      body `shouldSatisfy` all ("    word" `Text.isPrefixOf`)
      Text.unwords (map Text.strip body) `shouldBe` long
    longText (Screen True 40) [e] `shouldNotSatisfy` Text.isInfixOf "…"

  it "keeps a word longer than the width whole, on its own line" $ do
    let word = Text.replicate 50 "x"
        e = described "c" "a" "skill" "ready" "codex" ("Short " <> word <> " end.")
    drop 1 (Text.lines (longText (Screen True 30) [e]))
      `shouldBe` ["    Short", "    " <> word, "    end."]

  describe "wrapToWidth" $ do
    it "fills each line with as many words as fit" $
      wrapToWidth 10 "aa bb cc dd ee" `shouldBe` ["aa bb cc", "dd ee"]

    it "fits a line of exactly the width" $
      wrapToWidth 5 "ab cd ef" `shouldBe` ["ab cd", "ef"]

    it "treats newlines and runs of spaces as one space" $
      wrapToWidth 80 "one\ntwo   three" `shouldBe` ["one two three"]

    it "gives a long word a line of its own" $
      wrapToWidth 3 "a abcdef b" `shouldBe` ["a", "abcdef", "b"]

    it "gives no lines for blank text" $ do
      wrapToWidth 10 "" `shouldBe` []
      wrapToWidth 10 "   " `shouldBe` []

-- | A referenced entry with a summary.
summarized :: Text -> Text -> Entry
summarized name summary = entryIn "c" (refEntry name "skill" "explanation" "ready" "codex" <> "    summary: " <> summary <> "\n")

summarySpec :: Spec
summarySpec = describe "the summary field" $ do
  it "parses an entry without a summary as Nothing" $
    componentSummary (entryComponent skillEntry) `shouldBe` Nothing

  it "shows the summary in the grouped format when it is set" $
    groupedText offScreen [summarized "a" "Short a.", described "c" "b" "skill" "ready" "codex" "Long b."]
      `shouldSatisfy` Text.isInfixOf "\n  a  Short a.\n  b  Long b.\n"

  it "cuts the summary, not the description, to the terminal width" $
    groupedText (Screen True 20) [summarized "a" "A summary that runs long."]
      `shouldSatisfy` Text.isInfixOf "  a  A summary that\8230\n"

  it "shows the description with --long" $ do
    let out = spansText (renderListSpans Long offScreen [summarized "a" "Short a."])
    out `shouldSatisfy` Text.isInfixOf "About a."
    out `shouldNotSatisfy` Text.isInfixOf "Short a."

  it "shows the description with --plain" $ do
    let out = spansText (renderListSpans Plain offScreen [summarized "a" "Short a."])
    out `shouldSatisfy` Text.isInfixOf "About a."
    out `shouldNotSatisfy` Text.isInfixOf "Short a."

  it "shows summary right after description in pantry show" $ do
    let ls = Text.lines (renderEntry (summarized "a" "Short a."))
    take 3 ls `shouldBe` ["c/a", fld "description" "About a.", fld "summary" "Short a."]

  it "leaves summary out of pantry show when it isn't set" $
    renderEntry skillEntry `shouldNotSatisfy` Text.isInfixOf "  summary:"

  it "pantry show prints the summary from the all-fields fixture" $ do
    bytes <- BL.readFile ("test" </> "fixtures" </> "all-fields" </> "catalog.yaml")
    catalog <- either (\ps -> fail ("all-fields does not parse: " <> show ps)) pure (parseCatalog bytes)
    case [c | c <- catalogComponents catalog, locValue (componentName c) == "alpha"] of
      [c] -> renderEntry (Entry (CatalogRef "full" Nothing "/cat") c) `shouldSatisfy` Text.isInfixOf (fld "summary" "Alpha, in short." <> "\n")
      _ -> expectationFailure "all-fields has no entry named alpha"

namesText :: Screen -> [Entry] -> Text
namesText screen = spansText . renderNamesSpans screen

namesSpec :: Spec
namesSpec = describe "renderNamesSpans" $ do
  let ready catalog name = described catalog name "skill" "ready" "codex" "D."
      short = map (ready "c") ["aa", "bb", "cc", "dd", "ee"]
      hint = "Run `pantry list -l` for descriptions."
      rowsAt w = takeWhile (not . Text.null) (drop 1 (Text.lines (namesText (Screen True w) short)))
      mixed = [ready "a" "x", described "a" "y" "skill" "needs-work" "codex" "D.", plannedIn "b" "z" "skill" ""]

  it "is what renderListSpans prints for Names" $
    forM_ [offScreen, terminal80, Screen True 10] $ \screen ->
      renderListSpans Names screen mixed `shouldBe` renderNamesSpans screen mixed

  it "prints nothing when the list is empty" $ do
    renderNamesSpans offScreen [] `shouldBe` []
    renderNamesSpans terminal80 [] `shouldBe` []

  describe "not in a terminal" $ do
    it "prints exactly one CATALOG/ENTRY per line, whatever the width" $
      forM_ [Screen False 80, Screen False 5] $ \screen ->
        namesText screen mixed `shouldBe` "a/x\na/y\nb/z\n"

    it "has no styles, so no escape codes whatever --color says" $ do
      [t | Span (Just _) t <- renderNamesSpans offScreen mixed] `shouldBe` []
      renderSpans True (renderNamesSpans offScreen mixed) `shouldNotSatisfy` Text.isInfixOf "\ESC"

  describe "in a terminal" $ do
    it "groups names by catalog under a bold heading, then the legend and a hint" $ do
      namesText terminal80 mixed
        `shouldBe` Text.unlines ["a", "  x  y!", "", "b", "  z~", "", "! needs work   ~ planned", hint]
      [(st, t) | Span (Just st) t <- renderNamesSpans terminal80 mixed]
        `shouldBe` [(Bold, "a"), (Yellow, "!"), (Bold, "b"), (Dim, "~"), (Yellow, "!"), (Dim, "~")]

    it "has no suffixes and no legend when every entry is ready" $
      namesText terminal80 (take 2 short) `shouldBe` Text.unlines ["c", "  aa  bb", "", hint]

    it "shows only the markers that appear" $
      namesText terminal80 [ready "c" "a", plannedIn "c" "b" "skill" ""]
        `shouldBe` Text.unlines ["c", "  a  b~", "", "~ planned", hint]

    it "lays names out in as many columns as fit, down then across" $ do
      rowsAt 80 `shouldBe` ["  aa  bb  cc  dd  ee"]
      rowsAt 20 `shouldBe` ["  aa  bb  cc  dd  ee"]
      rowsAt 19 `shouldBe` ["  aa  cc  ee", "  bb  dd"]
      rowsAt 12 `shouldBe` ["  aa  cc  ee", "  bb  dd"]
      rowsAt 8 `shouldBe` ["  aa  dd", "  bb  ee", "  cc"]
      rowsAt 4 `shouldBe` ["  aa", "  bb", "  cc", "  dd", "  ee"]

    it "uses one column when even one name doesn't fit" $
      rowsAt 3 `shouldBe` ["  aa", "  bb", "  cc", "  dd", "  ee"]

    it "pads each column to its widest name, suffix included" $ do
      let entries = [ready "c" "a", described "c" "bbbb" "skill" "needs-work" "codex" "D.", ready "c" "cc"]
      take 3 (Text.lines (namesText (Screen True 11) entries)) `shouldBe` ["c", "  a      cc", "  bbbb!"]

    it "keeps every row of names within the screen width when names fit" $
      forM_ [20, 30, 40] $ \w -> do
        let rows = takeWhile (not . Text.null) (drop 1 (Text.lines (namesText (Screen True w) (map (ready "c") ["alpha", "beta", "delta", "epsilon", "eta", "gamma", "zeta"]))))
        rows `shouldSatisfy` all ((<= w) . Text.length)
        length rows `shouldSatisfy` (< 7)

-- ---------------------------------------------------------------------

-- | An entry with this version.
versioned :: Text -> Text -> Entry
versioned name v = entryIn "c" (refEntry name "skill" "explanation" "ready" "codex" <> "    version: " <> v <> "\n")

versionSpec :: Spec
versionSpec = describe "the version field" $ do
  it "parses an entry without a version as Nothing" $
    componentVersion (entryComponent skillEntry) `shouldBe` Nothing

  it "parses the version as the catalog writes it" $ do
    componentVersion (entryComponent (versioned "a" "1.2.0")) `shouldBe` Just "1.2.0"
    componentVersion (entryComponent (versioned "a" "\"2024-06 beta\"")) `shouldBe` Just "2024-06 beta"

  it "puts the version after the type on the first line of --long, right-aligned" $
    forM_ [offScreen, Screen True 60] $ \screen ->
      case Text.lines (longText screen [versioned "a" "1.2.0"]) of
        first : _ -> do
          Text.length first `shouldBe` screenWidth screen
          first `shouldSatisfy` Text.isSuffixOf "  skill · 1.2.0 · ready · codex"
        [] -> expectationFailure "no output"

  it "keeps two spaces after the name in --long when the line doesn't fit" $
    take 1 (Text.lines (longText (Screen True 20) [versioned "a" "1.2.0"]))
      `shouldBe` ["c/a  skill · 1.2.0 · ready · codex"]

  it "colors only the status in --long" $
    [(st, t) | Span (Just st) t <- renderLongSpans offScreen [versioned "a" "1.2.0"]] `shouldBe` [(Green, "ready")]

  it "adds nothing to --long without a version" $
    take 1 (Text.lines (longText offScreen [skillEntry]))
      `shouldBe` ["official/restate" <> Text.replicate 30 " " <> "skill · ready · claude-code, codex"]

  it "shows version right after type in pantry show" $ do
    let ls = Text.lines (renderEntry (versioned "a" "1.2.0"))
    take 2 (drop 2 ls) `shouldBe` [fld "type" "skill", fld "version" "1.2.0"]

  it "leaves version out of pantry show when it isn't set" $
    renderEntry skillEntry `shouldNotSatisfy` Text.isInfixOf "  version:"

  it "leaves the version out of --plain, the grouped format, and --names" $
    forM_ [Plain, Grouped, Names] $ \fmt ->
      forM_ [offScreen, terminal80] $ \screen ->
        spansText (renderListSpans fmt screen [versioned "a" "1.2.0"]) `shouldNotSatisfy` Text.isInfixOf "1.2.0"

  it "pantry show prints the version from the all-fields fixture" $ do
    bytes <- BL.readFile ("test" </> "fixtures" </> "all-fields" </> "catalog.yaml")
    catalog <- either (\ps -> fail ("all-fields does not parse: " <> show ps)) pure (parseCatalog bytes)
    case [c | c <- catalogComponents catalog, locValue (componentName c) == "alpha"] of
      [c] -> renderEntry (Entry (CatalogRef "full" Nothing "/cat") c) `shouldSatisfy` Text.isInfixOf (fld "version" "1.4.0" <> "\n")
      _ -> expectationFailure "all-fields has no entry named alpha"
