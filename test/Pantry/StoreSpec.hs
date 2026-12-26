-- | Tests for @pantry store@, written from docs/cli.md ("pantry store"),
-- docs/design.md ("The copy is the record of local changes"),
-- docs/installs.md ("What Pantry copies"), and the haddocks of
-- "Pantry.Store", not from any implementation.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.StoreSpec (spec) where

import Control.Monad (void)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog (Availability (..), Located (..), commitHashText)
import Pantry.Diagnostic (Pos (..))
import Pantry.Hook (leftOutParts)
import Pantry.Install (InstallProblem (..))
import Pantry.InstallFixtures
import Pantry.MaintainFixtures
import Pantry.Store
import Pantry.Validate (validateDir)
import System.Directory (createDirectoryIfMissing, createFileLink, doesPathExist)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  successSpec
  fileSetsSpec
  refusalSpec
  pathNotAddedSpec
  addPathLineSpec

-- | Stores the entry, failing the test on a problem.
storeOk :: Sc -> FilePath -> Text -> IO StoreResult
storeOk sc dir n = store (scDirs sc) dir n >>= shouldBeRight

-- | Runs store, expects a problem, and checks nothing in the catalog
-- directory changed.
refusedWith :: Sc -> FilePath -> Text -> MaintainProblem -> Expectation
refusedWith sc dir n problem = do
  prior <- snapshot dir
  store (scDirs sc) dir n `shouldReturn` Left problem
  snapshot dir `shouldReturn` prior

-- ---------------------------------------------------------------------

successSpec :: Spec
successSpec = describe "store of a referenced skill" $ do
  it "copies the folder at source.commit, not at the latest commit, and adds LICENSE" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up] []
      void (storeOk sc dir "tidy")
      filesIn (dir </> "components" </> "tidy")
        `shouldReturn` ["LICENSE", "SKILL.md", "notes.md", "sub/extra.md"]
      readUtf8 (dir </> "components/tidy/SKILL.md") `shouldReturn` tidyMd "c1"
      readUtf8 (dir </> "components/tidy/sub/extra.md") `shouldReturn` "nested\n"
      -- The license lives above the skill's folder upstream.
      readUtf8 (dir </> "components/tidy/LICENSE") `shouldReturn` "Root license\n"

  it "returns the entry, the folder, and where it came from with a 7-character commit" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up] []
      r <- storeOk sc dir "tidy"
      r
        `shouldBe` StoreResult
          { storeEntry = "tidy"
          , storeFolder = "components/tidy"
          , storeFrom = upstreamUrl (upDir up) <> " skills/tidy at " <> Text.take 7 (upC1 up)
          }

  it "adds one path line later the type line and leaves every other byte alone, comments included" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let plain = catalogYaml [refSkill up, stored "restate"]
          original =
            "# Maintained by hand.\n"
              <> Text.replace "    type: skill\n" "    type: skill # a skill\n"
                ( Text.replace "  - name: restate" "  # restate is ours\n  - name: restate"
                    (Text.replace "  - name: tidy" "  # tidy comes from upstream\n  - name: tidy" plain)
                )
              <> "\n# end of file\n"
      dir <- catalogDirText sc original (concatMap defaultFiles [stored "restate"])
      void (storeOk sc dir "tidy")
      later <- readUtf8 (dir </> "catalog.yaml")
      later `shouldBe` insertAfterType "tidy" "    path: components/tidy" original

  it "makes the entry a stored one that records its upstream commit" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up] []
      void (storeOk sc dir "tidy")
      later <- readUtf8 (dir </> "catalog.yaml")
      case availabilityOf "tidy" later of
        Stored {storedPath, storedBase} -> do
          locValue storedPath `shouldBe` "components/tidy"
          fmap commitHashText storedBase `shouldBe` Just (upC1 up)
        other -> expectationFailure ("expected a stored entry, got " <> show other)

  it "leaves a catalog that pantry validate accepts" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up, stored "restate"] []
      validateDir dir `shouldReturn` []
      void (storeOk sc dir "tidy")
      validateDir dir `shouldReturn` []

  it "changes only the named entry when others are referenced too" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let es = [refSkill up, refAgentMd up]
      dir <- catalogDir sc es []
      void (storeOk sc dir "review-bot")
      later <- readUtf8 (dir </> "catalog.yaml")
      later `shouldBe` insertAfterType "review-bot" "    path: components/review-bot" (catalogYaml es)
      doesPathExist (dir </> "components" </> "tidy") `shouldReturn` False

  it "keeps the indentation of the type line when the entries are indented deeper" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let original =
            Text.unlines
              [ "format: 1"
              , "categories:"
              , "  workflow: Shape how work flows."
              , "components:"
              , "      - name: tidy"
              , "        type: skill"
              , "        category: workflow"
              , "        status: ready"
              , "        works_with: [claude-code, codex]"
              , "        invocation: manual"
              , "        description: About tidy."
              , "        source:"
              , "          license: MIT"
              , "          repo: " <> upstreamUrl (upDir up)
              , "          path: skills/tidy"
              , "          commit: " <> upC1 up
              ]
      dir <- catalogDirText sc original []
      void (storeOk sc dir "tidy")
      later <- readUtf8 (dir </> "catalog.yaml")
      later
        `shouldBe` Text.replace
          "        type: skill\n"
          "        type: skill\n        path: components/tidy\n"
          original

-- ---------------------------------------------------------------------

fileSetsSpec :: Spec
fileSetsSpec = describe "the files store copies" $ do
  it "copies a single-file agent as agent.md, with LICENSE" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refAgentMd up] []
      r <- storeOk sc dir "review-bot"
      storeFolder r `shouldBe` "components/review-bot"
      filesIn (dir </> "components/review-bot") `shouldReturn` ["LICENSE", "agent.md"]
      readUtf8 (dir </> "components/review-bot/agent.md") `shouldReturn` agentMdText "review-bot"
      validateDir dir `shouldReturn` []

  it "copies a single .toml agent file as agent.toml" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let e = (refTo up "review-bot" "agents/review-bot.toml") {eType = "agent", eTools = ["codex"]}
      dir <- catalogDir sc [e] []
      void (storeOk sc dir "review-bot")
      filesIn (dir </> "components/review-bot") `shouldReturn` ["LICENSE", "agent.toml"]

  it "copies only the agent files of an agent folder, not other files in it" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refAgentDir up] []
      void (storeOk sc dir "crew-reviewer")
      -- SPEC GAP: docs/installs.md says an agent's install holds only the
      -- tool's agent file and LICENSE, and docs/cli.md says store copies the
      -- files install takes, so notes.md stays behind.
      filesIn (dir </> "components/crew-reviewer") `shouldReturn` ["LICENSE", "agent.md", "agent.toml"]
      validateDir dir `shouldReturn` []

  it "copies a hook's folder without the parts Pantry leaves out" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refHookE up] []
      void (storeOk sc dir "guard")
      copied <- filesIn (dir </> "components/guard")
      copied `shouldBe` ["LICENSE", "README.md", "hooks/hooks.json", "scripts/guard.sh"]
      validateDir dir `shouldReturn` []

  it "leaves out every part leftOutParts lists" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refHookE up] []
      void (storeOk sc dir "guard")
      forEachLeftOut $ \p ->
        doesPathExist (dir </> "components/guard" </> p) `shouldReturn` False
  where
    agentMdText n = "---\nname: " <> n <> "\ndescription: About " <> n <> ".\n---\nInstructions of " <> n <> ".\n"
    forEachLeftOut f = mapM_ (f . dropSlash) leftOutParts
    dropSlash p = if last p == '/' then init p else p

-- ---------------------------------------------------------------------

refusalSpec :: Spec
refusalSpec = describe "a refusal" $ do
  it "reports the problems of pantry validate and changes nothing" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      -- A required field is missing from the stored entry.
      let broken = Text.replace "    description: About restate.\n" "" (catalogYaml [refSkill up, stored "restate"])
      dir <- catalogDirText sc broken (defaultFiles (stored "restate"))
      problems <- validateDir dir
      problems `shouldSatisfy` (not . null)
      refusedWith sc dir "tidy" (CatalogProblems (dir </> "catalog.yaml") problems)

  it "reports a catalog directory with no catalog.yaml as a catalog problem" $
    withScene $ \sc -> do
      let dir = scRoot sc </> "empty"
      createDirectoryIfMissing True dir
      problems <- validateDir dir
      problems `shouldSatisfy` (not . null)
      store (scDirs sc) dir "tidy" `shouldReturn` Left (CatalogProblems (dir </> "catalog.yaml") problems)

  it "reports no such entry" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up] []
      refusedWith sc dir "nope" (NoSuchEntry "nope" (dir </> "catalog.yaml"))

  it "reports an entry that is already stored, with its path" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up, stored "restate"] []
      refusedWith sc dir "restate" (AlreadyStored "restate" "components/restate")

  it "reports a planned entry as having nothing to copy" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up, planned "later"] []
      refusedWith sc dir "later" (NothingToCopy "later")

  it "refuses when components/ENTRY exists, and keeps what is there" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up] [("components/tidy/my-edit.md", "mine\n")]
      refusedWith sc dir "tidy" (FolderExists "components/tidy")

  it "refuses when components/ENTRY exists as an empty folder" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up] []
      createDirectoryIfMissing True (dir </> "components" </> "tidy")
      prior <- readUtf8 (dir </> "catalog.yaml")
      store (scDirs sc) dir "tidy" `shouldReturn` Left (FolderExists "components/tidy")
      readUtf8 (dir </> "catalog.yaml") `shouldReturn` prior
      filesIn (dir </> "components/tidy") `shouldReturn` []

  it "fails with SourceFailed when upstream can't be fetched, and changes nothing" $
    withScene $ \sc -> do
      let missing = referenced "tidy" ("file://localhost" <> Text.pack (scRoot sc) <> "/repos/nowhere") "skills/tidy" (Text.replicate 40 "a")
      dir <- catalogDir sc [missing] []
      prior <- snapshot dir
      r <- store (scDirs sc) dir "tidy"
      case r of
        Left (SourceFailed (FetchFailed _ _)) -> pure ()
        other -> expectationFailure ("expected a fetch failure, got " <> show other)
      snapshot dir `shouldReturn` prior

  it "fails with NoLicense when no license exists upstream, and changes nothing" $
    withScene $ \sc -> do
      (d, c1) <- mkRepo sc "unlicensed" [("skills/tidy/SKILL.md", tidyMd "c1")]
      let e = referenced "tidy" (upstreamUrl d) "skills/tidy" c1
      dir <- catalogDir sc [e] []
      prior <- snapshot dir
      r <- store (scDirs sc) dir "tidy"
      case r of
        Left (SourceFailed (NoLicense _ _)) -> pure ()
        other -> expectationFailure ("expected NoLicense, got " <> show other)
      snapshot dir `shouldReturn` prior

  it "fails with HasSymlink when the upstream folder holds a symlink, and changes nothing" $
    withScene $ \sc -> do
      (d, _) <- mkRepo sc "linked" [("LICENSE", "L\n"), ("skills/tidy/SKILL.md", tidyMd "c1")]
      createFileLink "SKILL.md" (d </> "skills/tidy/link.md")
      void (git d ["add", "-A"])
      void (git d ["commit", "-q", "-m", "link"])
      c <- Text.strip . Text.pack <$> git d ["rev-parse", "HEAD"]
      dir <- catalogDir sc [referenced "tidy" (upstreamUrl d) "skills/tidy" c] []
      prior <- snapshot dir
      r <- store (scDirs sc) dir "tidy"
      case r of
        Left (SourceFailed (HasSymlink _ _)) -> pure ()
        other -> expectationFailure ("expected HasSymlink, got " <> show other)
      snapshot dir `shouldReturn` prior

-- ---------------------------------------------------------------------

pathNotAddedSpec :: Spec
pathNotAddedSpec = describe "an entry in flow style" $ do
  it "keeps the copy, reports PathNotAdded, and leaves catalog.yaml alone" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let flow =
            Text.unlines
              [ "format: 1"
              , "categories:"
              , "  workflow: Shape how work flows."
              , "components:"
              , "  - {name: tidy, type: skill, category: workflow, status: ready, works_with: [claude-code, codex], invocation: manual, description: About tidy., source: {license: MIT, repo: "
                  <> upstreamUrl (upDir up)
                  <> ", path: skills/tidy, commit: "
                  <> upC1 up
                  <> "}}"
              ]
      dir <- catalogDirText sc flow []
      validateDir dir `shouldReturn` []
      store (scDirs sc) dir "tidy" `shouldReturn` Left (PathNotAdded "tidy" "components/tidy")
      readUtf8 (dir </> "catalog.yaml") `shouldReturn` flow
      filesIn (dir </> "components/tidy")
        `shouldReturn` ["LICENSE", "SKILL.md", "notes.md", "sub/extra.md"]

-- ---------------------------------------------------------------------

-- | A catalog text of two entries, and the position of each name.
twoEntries :: Text
twoEntries =
  Text.unlines
    [ "format: 1"
    , "categories:"
    , "  workflow: Shape how work flows."
    , "components:"
    , "  - name: first"
    , "    type: skill"
    , "    category: workflow"
    , "    path: components/first"
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: First."
    , "  - name: second"
    , "    type: skill # keep me"
    , "    category: workflow"
    , "    path: components/second"
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: Second."
    ]

addPathLineSpec :: Spec
addPathLineSpec = describe "addPathLine" $ do
  it "adds the line later type in a block entry that starts with - name:" $
    addPathLine twoEntries (posOfName "first" twoEntries) "components/first"
      `shouldBe` Just (insertAfterType "first" "    path: components/first" twoEntries)

  it "adds the line to the entry at the position, not another entry" $ do
    let r = addPathLine twoEntries (posOfName "second" twoEntries) "components/x"
    r `shouldBe` Just (insertAfterType "second" "    path: components/x" twoEntries)
    fmap (Text.count "path: components/x") r `shouldBe` Just 1

  it "keeps a comment on the type line and inserts below it" $ do
    addPathLine twoEntries (posOfName "second" twoEntries) "components/x"
      `shouldSatisfy` maybe False (Text.isInfixOf "    type: skill # keep me\n    path: components/x\n    category: workflow\n")

  it "uses the indentation of type when name is not the first key" $ do
    let text =
          Text.unlines
            [ "format: 1"
            , "categories:"
            , "  workflow: Shape how work flows."
            , "components:"
            , "  - category: workflow"
            , "    type: skill"
            , "    name: late"
            , "    status: ready"
            , "    works_with: [claude-code]"
            , "    invocation: manual"
            , "    description: Late."
            ]
    addPathLine text (posOfName "late" text) "components/late"
      `shouldBe` Just (Text.replace "    type: skill\n" "    type: skill\n    path: components/late\n" text)

  it "uses the indentation of type when type is on the dash line" $ do
    let text =
          Text.unlines
            [ "format: 1"
            , "categories:"
            , "  workflow: Shape how work flows."
            , "components:"
            , "  - type: skill"
            , "    name: dashed"
            , "    category: workflow"
            , "    status: ready"
            , "    works_with: [claude-code]"
            , "    invocation: manual"
            , "    description: Dashed."
            ]
    -- SPEC GAP: "the same indentation as type" is read as the column of the
    -- key, which is 4 here though the line starts with "  - ".
    addPathLine text (posOfName "dashed" text) "components/dashed"
      `shouldBe` Just (Text.replace "  - type: skill\n" "  - type: skill\n    path: components/dashed\n" text)

  it "returns Nothing for an entry in flow style" $ do
    let text =
          Text.unlines
            [ "format: 1"
            , "categories:"
            , "  workflow: Shape how work flows."
            , "components:"
            , "  - {name: flow, type: skill, category: workflow, status: ready, works_with: [claude-code], invocation: manual, description: Flow.}"
            ]
    addPathLine text (posOfName "flow" text) "components/flow" `shouldBe` Nothing

  it "returns Nothing when the entry has no type line" $ do
    let pos = posOfName "first" twoEntries
        noType = Text.replace "    type: skill\n    category: workflow\n    path: components/first\n" "    category: workflow\n    path: components/first\n" twoEntries
    pos `shouldSatisfy` (\(Pos l _) -> l > 0)
    addPathLine noType pos "components/first" `shouldBe` Nothing

  it "keeps CRLF files intact apart from the added line" $ do
    let crlf = Text.replace "\n" "\r\n" twoEntries
        pos = posOfName "first" crlf
        line = "    path: components/first"
    case addPathLine crlf pos "components/first" of
      Nothing -> expectationFailure "expected Just for a CRLF file"
      Just r -> do
        -- SPEC GAP: the docs don't say which line ending the added line
        -- gets. Either is accepted; every other byte must stay.
        -- The fixture already has a path line, so compare with the
        -- text plus the one added line.
        let typeLine = "    type: skill\r\n"
            (before', after') = Text.breakOn typeLine crlf
            withEnding e = before' <> typeLine <> line <> e <> Text.drop (Text.length typeLine) after'
        r `shouldSatisfy` (`elem` [withEnding "\r\n", withEnding "\n"])

  it "keeps non-ASCII text elsewhere in the entry as it is" $ do
    let text = Text.replace "description: First." "description: Première étape ✓." twoEntries
    addPathLine text (posOfName "first" text) "components/first"
      `shouldBe` Just (insertAfterType "first" "    path: components/first" text)
