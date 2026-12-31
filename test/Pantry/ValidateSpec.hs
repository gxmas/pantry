-- | Tests for @pantry validate@, written from docs/catalog-format.md and the
-- contract of 'validateDir', not from the implementation.
--
-- Each broken fixture under @test/fixtures@ is otherwise valid, so it yields
-- exactly the diagnostics listed here. Messages are checked loosely: a
-- diagnostic must mention the offending field name or value.
module Pantry.ValidateSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless, zipWithM_)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Diagnostic (Diagnostic (..), Pos (..), Severity (..), renderDiagnostic)
import Pantry.Validate (validateDir)
import System.Directory
  ( createDirectory
  , createDirectoryIfMissing
  , createDirectoryLink
  , createFileLink
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

-- | An expected diagnostic: line, column, and substrings of which the message
-- must contain at least one (none listed means the message is not checked).
data Want = Want Int Int [Text]

-- | @(fixture name, expected diagnostics)@.
type Case = (String, [Want])

fixtureDir :: String -> FilePath
fixtureDir name = "test" </> "fixtures" </> name

-- | Validate a directory and compare every diagnostic with the expectation,
-- in order.
checkDir :: FilePath -> [Want] -> Expectation
checkDir dir wants = do
  diagnostics <- validateDir dir
  let describeAll = Text.unpack (Text.unlines (map renderDiagnostic diagnostics))
  map diagnosticPos diagnostics
    `shouldBe` [Just (Pos line column) | Want line column _ <- wants]
  forM_ diagnostics $ \d ->
    diagnosticFile d `shouldBe` dir </> "catalog.yaml"
  zipWithM_ (checkMessage describeAll) diagnostics wants

checkMessage :: String -> Diagnostic -> Want -> Expectation
checkMessage describeAll d (Want _ _ alternatives) =
  unless (null alternatives || any (`Text.isInfixOf` diagnosticMessage d) alternatives) $
    expectationFailure $
      "message "
        <> show (diagnosticMessage d)
        <> " mentions none of "
        <> show alternatives
        <> "\nall diagnostics:\n"
        <> describeAll

checkFixture :: Case -> Spec
checkFixture (name, wants) =
  it name $ checkDir (fixtureDir name) wants

validFixtures :: [String]
validFixtures =
  [ "all-fields"
  , "default-catalog"
  , "optional-fields-omitted"
  , "empty-components"
  , "empty-categories"
  , "path-dotdot-inside"
  , "requires-planned-entry"
  , "referenced-without-commit-is-planned"
  , "planned-empty-works-with"
  , "spdx-expressions"
  ]

topLevelCases :: [Case]
topLevelCases =
  [ ("missing-format", [Want 1 1 ["format"]])
  , ("unsupported-format-version", [Want 1 9 ["format", "2"]])
  , ("format-not-a-number", [Want 1 9 ["format", "one"]])
  , ("catalog-name-uppercase", [Want 2 7 ["name", "Official"]])
  , ("catalog-name-underscore", [Want 2 7 ["name", "my_catalog"]])
  , ("missing-categories", [Want 1 1 ["categories"]])
  , ("missing-components", [Want 1 1 ["components"]])
  , ("unknown-top-level-field", [Want 2 1 ["owner"]])
  , ("components-not-a-list", [Want 6 13 ["components"]])
  , ("root-not-a-mapping", [Want 1 1 []])
  , ("comments-shift-positions", [Want 12 11 ["type", "widget"]])
  , ("duplicate-quoted-category", [Want 6 3 ["explanation"]])
  ]

entryCases :: [Case]
entryCases =
  [ ("missing-entry-name", [Want 7 5 ["name"]])
  , ("missing-entry-type", [Want 7 5 ["type"]])
  , ("missing-entry-category", [Want 7 5 ["category"]])
  , ("missing-entry-works-with", [Want 7 5 ["works_with"]])
  , ("missing-entry-invocation", [Want 7 5 ["invocation"]])
  , ("missing-entry-description", [Want 7 5 ["description"]])
  , ("entry-not-a-mapping", [Want 7 5 []])
  , ("unknown-entry-type", [Want 8 11 ["type", "widget"]])
  , ("entry-type-wrong-case", [Want 8 11 ["type", "Skill"]])
  , ("unknown-category", [Want 9 15 ["category", "cooking"]])
  , ("unknown-works-with-tool", [Want 10 31 ["works_with", "vim"]])
  , ("works-with-not-a-list", [Want 10 17 ["works_with"]])
  , ("empty-works-with", [Want 10 17 ["works_with"]])
  , ("unknown-invocation", [Want 11 17 ["invocation", "always"]])
  , ("unknown-entry-field", [Want 13 5 ["license"]])
  , ("duplicate-name", [Want 13 11 ["alpha"]])
  , ("requires-unknown-entry", [Want 13 16 ["requires", "ghost"]])
  , ("duplicate-quoted-key", [Want 13 5 ["name"]])
  , ("entry-name-unsafe", [Want 7 11 ["name", "../alpha"]])
  ]

statusCases :: [Case]
statusCases =
  [ ("stored-missing-status", [Want 7 5 ["status"]])
  , ("referenced-missing-status", [Want 7 5 ["status"]])
  , ("planned-with-status", [Want 13 13 ["status", "ready"]])
  , ("invalid-status", [Want 11 13 ["status", "broken"]])
  ]

pathCases :: [Case]
pathCases =
  [ ("missing-path-directory", [Want 10 11 ["path", "components/alpha"]])
  , ("missing-license", [Want 10 11 ["LICENSE", "components/alpha"]])
  , ("path-escapes-catalog", [Want 10 11 ["path", "../shared-component"]])
  ]

includesCases :: [Case]
includesCases =
  [ ("includes-unknown-type", [Want 14 15 ["type", "skill"]])
  , ("includes-missing-name", [Want 14 9 ["name"]])
  , ("includes-missing-type", [Want 14 9 ["type"]])
  , ("unknown-includes-field", [Want 16 9 ["path"]])
  , -- "é" is two bytes in UTF-8; columns count characters.
    ("unicode-before-error", [Want 14 27 ["type", "skill"]])
  ]

sourceCases :: [Case]
sourceCases =
  [ ("source-missing-license", [Want 15 7 ["license"]])
  , ("source-missing-repo", [Want 15 7 ["repo"]])
  , ("source-missing-path", [Want 15 7 ["path"]])
  , ("source-repo-without-host", [Want 16 13 ["repo", "example/plugins"]])
  , ("source-invalid-license", [Want 15 16 ["license", "NOT-A-LICENSE-1.0"]])
  , ("unknown-source-field", [Want 19 7 ["url"]])
  ]

-- | A one-entry catalog whose stored entry has the given path, on line 10.
storedCatalog :: FilePath -> String
storedCatalog path =
  unlines
    [ "format: 1"
    , "name: test"
    , "categories:"
    , "  explanation: Help you understand things."
    , "  workflow: Run long work."
    , "components:"
    , "  - name: alpha"
    , "    type: skill"
    , "    category: explanation"
    , "    path: " <> path
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: Does alpha things."
    ]

-- | A catalog with one referenced entry, with the given @source.repo@ and
-- @source.path@.
referencedCatalog :: Text -> Text -> String
referencedCatalog repo path =
  Text.unpack . Text.unlines $
    [ "format: 1"
    , "name: test"
    , "categories:"
    , "  explanation: Help you understand things."
    , "components:"
    , "  - name: alpha"
    , "    type: skill"
    , "    category: explanation"
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: Does alpha things."
    , "    source:"
    , "      license: MIT"
    , "      repo: " <> repo
    , "      path: " <> path
    , "      commit: 37a77f767cd0a409a746e00bff005f6a9166d218"
    ]

-- | One entry of 'entriesCatalog': its name, its status ('Nothing' for a
-- planned entry), and extra lines added after its other fields.
data Ent = Ent Text (Maybe Text) [Text]

-- | A catalog of referenced and planned entries, so it needs no files.
-- The first entry starts on line 6. Its @status@ value is at 9:13, and
-- its first extra line is line 18 when it has a status and line 16 when
-- it's planned.
entriesCatalog :: [Ent] -> String
entriesCatalog ents =
  Text.unpack . Text.unlines $
    [ "format: 1"
    , "name: test"
    , "categories:"
    , "  explanation: Help you understand things."
    , "components:"
    ]
      <> concatMap block ents
  where
    block (Ent name status extras) =
      [ "  - name: " <> name
      , "    type: skill"
      , "    category: explanation"
      ]
        <> ["    status: " <> st | Just st <- [status]]
        <> [ "    works_with: [claude-code]"
           , "    invocation: manual"
           , "    description: Does " <> name <> " things."
           , "    source:"
           , "      license: MIT"
           , "      repo: https://example.com/up"
           , "      path: up/" <> name
           ]
        <> ["      commit: 37a77f767cd0a409a746e00bff005f6a9166d218" | Just _ <- [status]]
        <> extras

-- | Validate 'entriesCatalog' in a scratch directory and compare its
-- diagnostics with the expectation.
checkEntries :: [Ent] -> [Want] -> Expectation
checkEntries ents wants =
  withScratchDir $ \scratch -> do
    writeFile (scratch </> "catalog.yaml") (entriesCatalog ents)
    checkDir scratch wants

-- | An entry with nothing that the status checks look at.
plain :: Text -> Text -> Ent
plain name status = Ent name (Just status) []

-- | Run an action with a fresh empty directory, removed afterwards.
withScratchDir :: (FilePath -> IO a) -> IO a
withScratchDir =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-validate"
        hClose handle
        removeFile file
        createDirectory file
        pure file
    )
    removePathForcibly

spec :: Spec
spec = do
  describe "validateDir on valid catalogs" $
    forM_ validFixtures $ \name ->
      it (name <> " has no diagnostics") $
        validateDir (fixtureDir name) `shouldReturn` []

  describe "validateDir on the catalog file itself" $ do
    it "reports a missing catalog.yaml without a position" $ do
      let dir = fixtureDir "no-catalog"
      diagnostics <- validateDir dir
      map diagnosticPos diagnostics `shouldBe` [Nothing]
      map diagnosticFile diagnostics `shouldBe` [dir </> "catalog.yaml"]

    it "reports a nonexistent directory as a missing catalog.yaml" $ do
      let dir = fixtureDir "does-not-exist"
      diagnostics <- validateDir dir
      map diagnosticPos diagnostics `shouldBe` [Nothing]
      map diagnosticFile diagnostics `shouldBe` [dir </> "catalog.yaml"]

    it "reports one diagnostic for YAML that does not parse" $ do
      let dir = fixtureDir "yaml-syntax-error"
      diagnostics <- validateDir dir
      length diagnostics `shouldBe` 1
      map diagnosticFile diagnostics `shouldBe` [dir </> "catalog.yaml"]
      forM_ (map diagnosticPos diagnostics) $ \case
        Nothing -> pure ()
        Just (Pos line column) -> (line >= 1 && column >= 1) `shouldBe` True

    it "reports one diagnostic for an empty catalog.yaml" $ do
      diagnostics <- validateDir (fixtureDir "empty-file")
      length diagnostics `shouldBe` 1

  describe "top level" $ mapM_ checkFixture topLevelCases
  describe "entry fields" $ mapM_ checkFixture entryCases
  describe "status" $ mapM_ checkFixture statusCases
  describe "statuses, replaced_by, and hidden" $ do
    let caveats = "    caveats: Something to know."
        replacedBy name = "    replaced_by: " <> name
        requires name = "    requires: [" <> name <> "]"
        needCaveats = "broken entries need caveats saying what's broken"
        needReplacement = "deprecated and retired entries need replaced_by or caveats"
        onlyAllowed = "replaced_by is only allowed on deprecated and retired entries"
    forM_ ["experimental", "ready", "needs-work"] $ \st ->
      it ("accepts status " <> Text.unpack st <> " with no other fields") $
        checkEntries [plain "alpha" st] []
    forM_ ["broken", "deprecated", "retired"] $ \st ->
      it ("accepts status " <> Text.unpack st <> " with caveats") $
        checkEntries [Ent "alpha" (Just st) [caveats]] []
    forM_ ["deprecated", "retired"] $ \st ->
      it ("accepts status " <> Text.unpack st <> " with a replaced_by naming an entry in the catalog") $
        checkEntries [Ent "alpha" (Just st) [replacedBy "beta"], plain "beta" "ready"] []
    it "rejects an unknown status, listing the known ones" $
      checkEntries [plain "alpha" "stable"] [Want 9 13 ["experimental, ready, needs-work, broken, deprecated, retired"]]
    it "rejects broken without caveats, at status" $
      checkEntries [plain "alpha" "broken"] [Want 9 13 [needCaveats]]
    it "rejects broken with only a replaced_by, once for each" $
      checkEntries [Ent "alpha" (Just "broken") [replacedBy "beta"], plain "beta" "ready"] [Want 9 13 [needCaveats], Want 18 18 [onlyAllowed]]
    forM_ ["deprecated", "retired"] $ \st ->
      it ("rejects " <> Text.unpack st <> " with neither replaced_by nor caveats, at status") $
        checkEntries [plain "alpha" st] [Want 9 13 [needReplacement]]
    forM_ ["experimental", "ready", "needs-work"] $ \st ->
      it ("rejects replaced_by on an entry with status " <> Text.unpack st <> ", at replaced_by") $
        checkEntries [Ent "alpha" (Just st) [replacedBy "beta"], plain "beta" "ready"] [Want 18 18 [onlyAllowed]]
    it "rejects replaced_by on a planned entry, at replaced_by" $
      checkEntries [Ent "alpha" Nothing [replacedBy "beta"], plain "beta" "ready"] [Want 16 18 [onlyAllowed]]
    it "rejects replaced_by naming an entry that isn't in the catalog" $
      checkEntries [Ent "alpha" (Just "deprecated") [replacedBy "ghost"]] [Want 18 18 ["replaced_by \"ghost\", which is not in this catalog"]]
    it "rejects replaced_by naming the entry itself" $
      checkEntries [Ent "alpha" (Just "retired") [replacedBy "alpha"]] [Want 18 18 ["replaced_by names the entry itself"]]
    forM_ ["experimental", "ready", "needs-work", "deprecated"] $ \st ->
      it ("rejects an entry with status " <> Text.unpack st <> " that requires a retired entry, at requires") $
        checkEntries
          [Ent "alpha" (Just st) [requires "beta", caveats], Ent "beta" (Just "retired") [caveats]]
          [Want 18 16 ["requires \"beta\", which is retired"]]
    it "rejects a planned entry that requires a retired entry" $
      checkEntries
        [Ent "alpha" Nothing [requires "beta"], Ent "beta" (Just "retired") [caveats]]
        [Want 16 16 ["requires \"beta\", which is retired"]]
    it "accepts a retired entry that requires a retired entry" $
      checkEntries [Ent "alpha" (Just "retired") [requires "beta", caveats], Ent "beta" (Just "retired") [caveats]] []
    it "accepts an entry that requires a deprecated entry" $
      checkEntries
        [ Ent "alpha" (Just "ready") [requires "beta"]
        , Ent "beta" (Just "deprecated") [caveats]
        ]
        []
    it "warns about an entry that requires a broken entry" $
      checkEntries
        [ Ent "alpha" (Just "ready") ["    requires: [beta, gamma]"]
        , Ent "beta" (Just "deprecated") [caveats]
        , Ent "gamma" (Just "broken") [caveats]
        ]
        [Want 18 22 ["requires \"gamma\", which is broken"]]
    it "reports requiring a broken entry as a warning, not an error" $
      withScratchDir $ \scratch -> do
        writeFile
          (scratch </> "catalog.yaml")
          (entriesCatalog [Ent "alpha" (Just "ready") [requires "beta"], Ent "beta" (Just "broken") [caveats]])
        diagnostics <- validateDir scratch
        map diagnosticSeverity diagnostics `shouldBe` [Warning]
    it "warns about a planned entry that requires a broken entry" $
      checkEntries
        [Ent "alpha" Nothing [requires "beta"], Ent "beta" (Just "broken") [caveats]]
        [Want 16 16 ["requires \"beta\", which is broken"]]
    it "accepts a broken entry that requires a broken entry" $
      checkEntries [Ent "alpha" (Just "broken") [requires "beta", caveats], Ent "beta" (Just "broken") [caveats]] []
    forM_ ["true", "false"] $ \v ->
      it ("accepts hidden: " <> Text.unpack v) $
        checkEntries [Ent "alpha" (Just "ready") ["    hidden: " <> v]] []
    it "accepts hidden on a planned entry" $
      checkEntries [Ent "alpha" Nothing ["    hidden: true"]] []
    it "rejects hidden that isn't true or false" $
      checkEntries [Ent "alpha" (Just "ready") ["    hidden: yes"]] [Want 18 13 ["hidden", "yes"]]
    it "rejects status on a planned entry, whatever the status" $
      checkEntries [Ent "alpha" Nothing ["    status: retired", caveats]] [Want 16 13 ["status"]]

  describe "summary" $ do
    let summary t = "    summary: " <> t
        tooLong = "summary is longer than 60 characters"
    it "accepts a summary of 60 characters without a warning" $
      checkEntries [Ent "alpha" (Just "ready") [summary (Text.replicate 60 "a")]] []
    it "counts characters, not bytes" $
      checkEntries [Ent "alpha" (Just "ready") [summary (Text.replicate 60 "\233")]] []
    it "warns about a summary of 61 characters, at summary" $
      checkEntries [Ent "alpha" (Just "ready") [summary (Text.replicate 61 "a")]] [Want 18 14 [tooLong]]
    it "warns about a long summary on a planned entry" $
      checkEntries [Ent "alpha" Nothing [summary (Text.replicate 61 "a")]] [Want 16 14 [tooLong]]
    it "reports a long summary as a warning, not an error" $
      withScratchDir $ \scratch -> do
        writeFile (scratch </> "catalog.yaml") (entriesCatalog [Ent "alpha" (Just "ready") [summary (Text.replicate 61 "a")]])
        diagnostics <- validateDir scratch
        map diagnosticSeverity diagnostics `shouldBe` [Warning]
    it "rejects an empty summary" $
      checkEntries [Ent "alpha" (Just "ready") [summary "\"\""]] [Want 18 14 ["summary", "empty"]]
    it "rejects a summary that isn't a string" $
      checkEntries [Ent "alpha" (Just "ready") [summary "[a, b]"]] [Want 18 14 ["summary", "string"]]

  describe "path" $ do
    mapM_ checkFixture pathCases
    it "rejects an absolute path, even when it holds a component with a LICENSE" $
      withScratchDir $ \scratch -> do
        let catalog = scratch </> "catalog"
            component = scratch </> "component"
        createDirectoryIfMissing True catalog
        createDirectoryIfMissing True component
        writeFile (component </> "SKILL.md") "body\n"
        writeFile (component </> "LICENSE") "MIT\n"
        writeFile (catalog </> "catalog.yaml") $
          unlines
            [ "format: 1"
            , "name: test"
            , "categories:"
            , "  explanation: Help you understand things."
            , "  workflow: Run long work."
            , "components:"
            , "  - name: alpha"
            , "    type: skill"
            , "    category: explanation"
            , "    path: " <> component
            , "    status: ready"
            , "    works_with: [claude-code]"
            , "    invocation: manual"
            , "    description: Does alpha things."
            ]
        checkDir catalog [Want 10 11 ["path", Text.pack component]]
    it "rejects a path that is a symlink to a directory outside the catalog" $
      withScratchDir $ \scratch -> do
        let catalog = scratch </> "catalog"
            outside = scratch </> "outside"
        createDirectoryIfMissing True (catalog </> "components")
        createDirectoryIfMissing True outside
        writeFile (outside </> "LICENSE") "MIT\n"
        createDirectoryLink outside (catalog </> "components" </> "alpha")
        writeFile (catalog </> "catalog.yaml") (storedCatalog "components/alpha")
        checkDir catalog [Want 10 11 ["path", "components/alpha"]]

    it "rejects a component holding a symlink to a file outside the catalog" $
      withScratchDir $ \scratch -> do
        let catalog = scratch </> "catalog"
            component = catalog </> "components" </> "alpha"
        createDirectoryIfMissing True (component </> "sub")
        writeFile (component </> "LICENSE") "MIT\n"
        writeFile (component </> "SKILL.md") "body\n"
        writeFile (scratch </> "secret") "secret\n"
        createFileLink (scratch </> "secret") (component </> "sub" </> "SKILL.md")
        writeFile (catalog </> "catalog.yaml") (storedCatalog "components/alpha")
        checkDir catalog [Want 10 11 ["path", "sub/SKILL.md"]]

    it "rejects a symlink that stays inside the catalog" $
      -- The spec changed: any symlink in a stored entry's folder fails.
      withScratchDir $ \scratch -> do
        let catalog = scratch </> "catalog"
            component = catalog </> "components" </> "alpha"
        createDirectoryIfMissing True component
        writeFile (catalog </> "shared.md") "shared\n"
        writeFile (component </> "LICENSE") "MIT\n"
        createFileLink (".." </> ".." </> "shared.md") (component </> "SKILL.md")
        writeFile (catalog </> "catalog.yaml") (storedCatalog "components/alpha")
        diagnostics <- validateDir catalog
        map diagnosticPos diagnostics `shouldBe` [Just (Pos 10 11)]
        map diagnosticMessage diagnostics `shouldSatisfy` all (Text.isInfixOf "SKILL.md")

    it "rejects a symlink to a directory inside the same entry folder" $
      withScratchDir $ \scratch -> do
        let catalog = scratch </> "catalog"
            component = catalog </> "components" </> "alpha"
        createDirectoryIfMissing True (component </> "real")
        writeFile (component </> "LICENSE") "MIT\n"
        writeFile (component </> "SKILL.md") "body\n"
        writeFile (component </> "real" </> "f.md") "f\n"
        createDirectoryLink "real" (component </> "alias")
        writeFile (catalog </> "catalog.yaml") (storedCatalog "components/alpha")
        diagnostics <- validateDir catalog
        length diagnostics `shouldBe` 1
        map diagnosticMessage diagnostics `shouldSatisfy` all (Text.isInfixOf "alias")

    it "rejects a dangling symlink, deep inside the folder" $
      withScratchDir $ \scratch -> do
        let catalog = scratch </> "catalog"
            component = catalog </> "components" </> "alpha"
        createDirectoryIfMissing True (component </> "a" </> "b")
        writeFile (component </> "LICENSE") "MIT\n"
        writeFile (component </> "SKILL.md") "body\n"
        createFileLink "nowhere" (component </> "a" </> "b" </> "gone")
        writeFile (catalog </> "catalog.yaml") (storedCatalog "components/alpha")
        diagnostics <- validateDir catalog
        length diagnostics `shouldBe` 1

    it "ignores a symlink outside every entry folder" $
      withScratchDir $ \scratch -> do
        let catalog = scratch </> "catalog"
            component = catalog </> "components" </> "alpha"
        createDirectoryIfMissing True component
        writeFile (component </> "LICENSE") "MIT\n"
        writeFile (component </> "SKILL.md") "body\n"
        writeFile (catalog </> "README.md") "readme\n"
        createFileLink "README.md" (catalog </> "README-link.md")
        writeFile (catalog </> "catalog.yaml") (storedCatalog "components/alpha")
        validateDir catalog `shouldReturn` []

  describe "includes" $ mapM_ checkFixture includesCases
  describe "source" $ mapM_ checkFixture sourceCases
  describe "source.repo scheme" $ do
    forM_ ["https://example.com/up", "http://example.com/up", "ssh://git@example.com/up", "git://host/r", "file://localhost/tmp/r"] $ \repo ->
      it ("accepts " <> Text.unpack repo) $
        withScratchDir $ \scratch -> do
          writeFile (scratch </> "catalog.yaml") (referencedCatalog repo "up/alpha")
          validateDir scratch `shouldReturn` []
    forM_ ["javascript://x/y", "ftp://example.com/up", "data://x/y"] $ \repo ->
      it ("rejects " <> Text.unpack repo) $
        withScratchDir $ \scratch -> do
          writeFile (scratch </> "catalog.yaml") (referencedCatalog repo "up/alpha")
          diagnostics <- validateDir scratch
          length diagnostics `shouldBe` 1
          map diagnosticMessage diagnostics `shouldSatisfy` all (Text.isInfixOf "repo")
  describe "source.path" $ do
    it "accepts ." $
      withScratchDir $ \scratch -> do
        writeFile (scratch </> "catalog.yaml") (referencedCatalog "https://example.com/up" ".")
        validateDir scratch `shouldReturn` []
    it "accepts a nested relative path" $
      withScratchDir $ \scratch -> do
        writeFile (scratch </> "catalog.yaml") (referencedCatalog "https://example.com/up" "a/b/c")
        validateDir scratch `shouldReturn` []
    forM_ ["/etc", "/", "../x", "a/../b", "a/..", ".."] $ \path ->
      it ("rejects " <> Text.unpack path) $
        withScratchDir $ \scratch -> do
          writeFile (scratch </> "catalog.yaml") (referencedCatalog "https://example.com/up" path)
          diagnostics <- validateDir scratch
          length diagnostics `shouldBe` 1
          map diagnosticMessage diagnostics `shouldSatisfy` all (Text.isInfixOf "path")

  describe "several problems in one file" $
    it "reports all of them, sorted by position" $
      checkDir
        (fixtureDir "several-problems")
        [ Want 2 1 ["owner"]
        , Want 9 11 ["type", "widget"]
        , Want 10 15 ["category", "cooking"]
        , Want 11 11 ["path", "components/gone"]
        , Want 13 31 ["works_with", "vim"]
        , Want 16 5 ["flavor"]
        , Want 17 11 ["alpha"]
        , Want 23 16 ["requires", "ghost"]
        , Want 24 5 ["name"]
        ]

  describe "renderDiagnostic" $ do
    it "renders file, line, column and message" $
      renderDiagnostic (Diagnostic "dir/catalog.yaml" (Just (Pos 3 7)) "bad type")
        `shouldBe` "dir/catalog.yaml:3:7: error: bad type"
    it "omits the location when there is no position" $
      renderDiagnostic (Diagnostic "dir/catalog.yaml" Nothing "file not found")
        `shouldBe` "dir/catalog.yaml: error: file not found"
    it "says warning for a warning" $
      renderDiagnostic (MkDiagnostic "dir/catalog.yaml" (Just (Pos 3 7)) "summary is long" Warning)
        `shouldBe` "dir/catalog.yaml:3:7: warning: summary is long"
