-- | Tests for @pantry drift@, written from docs/cli.md ("pantry drift"),
-- docs/design.md ("The copy is the record of local changes"), and the
-- haddocks of "Pantry.Store", not from any implementation.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.DriftSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.InstallFixtures
import Pantry.MaintainFixtures
import Pantry.Store
import Pantry.Validate (validateDir)
import System.Directory (removeFile)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  comparesSpec
  leftOutSpec
  refusalSpec
  selectionSpec

-- | A catalog of the stored tidy skill, copied from upstream.
tidyCatalog :: Sc -> IO (Up, FilePath)
tidyCatalog sc = do
  (up, _) <- mkMaintainUpstream sc
  dir <- catalogDir sc [storedFrom up "tidy" "skills/tidy"] (tidyCopy "tidy")
  pure (up, dir)

driftOk :: Sc -> FilePath -> Maybe Text -> IO [Drift]
driftOk sc dir n = drift (scDirs sc) dir n >>= shouldBeRight

diffLines :: Drift -> [Text]
diffLines = Text.lines . driftDiff

comparesSpec :: Spec
comparesSpec = describe "drift of a stored entry" $ do
  it "finds no changes in an untouched copy: 0 files and an empty diff" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      validateDir dir `shouldReturn` []
      driftOk sc dir (Just "tidy") `shouldReturn` [Drift "tidy" 0 ""]

  it "compares against source.commit, not upstream's latest commit" $
    withScene $ \sc -> do
      -- The second upstream commit changed SKILL.md and added later.md.
      (_, dir) <- tidyCatalog sc
      map driftFiles <$> driftOk sc dir (Just "tidy") `shouldReturn` [0]

  it "shows an edited file with upstream as the old side and the copy as the new" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      writeUtf8 (dir </> "components/tidy/SKILL.md") "---\nname: tidy\ndescription: About tidy.\n---\nBody of tidy, edited.\n"
      [d] <- driftOk sc dir (Just "tidy")
      driftEntry d `shouldBe` "tidy"
      driftFiles d `shouldBe` 1
      diffLines d `shouldContain` ["-Body of tidy at c1."]
      diffLines d `shouldContain` ["+Body of tidy, edited."]
      driftDiff d `shouldSatisfy` Text.isInfixOf "SKILL.md"
      -- The files that match don't show.
      driftDiff d `shouldSatisfy` (not . Text.isInfixOf "notes.md")

  it "counts a file the copy added" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      writeUtf8 (dir </> "components/tidy/mine.md") "my own note\n"
      [d] <- driftOk sc dir (Just "tidy")
      driftFiles d `shouldBe` 1
      diffLines d `shouldContain` ["+my own note"]
      driftDiff d `shouldSatisfy` Text.isInfixOf "mine.md"

  it "counts a file the copy removed" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      removeFile (dir </> "components/tidy/notes.md")
      [d] <- driftOk sc dir (Just "tidy")
      driftFiles d `shouldBe` 1
      diffLines d `shouldContain` ["-Tidy notes."]
      driftDiff d `shouldSatisfy` Text.isInfixOf "notes.md"

  it "counts every differing file once: an edit, an addition, and a removal" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      writeUtf8 (dir </> "components/tidy/sub/extra.md") "nested, edited\n"
      writeUtf8 (dir </> "components/tidy/mine.md") "my own note\n"
      removeFile (dir </> "components/tidy/notes.md")
      [d] <- driftOk sc dir (Just "tidy")
      driftFiles d `shouldBe` 3

  it "counts an edited LICENSE, which store copies from upstream" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      writeUtf8 (dir </> "components/tidy/LICENSE") "Another license\n"
      [d] <- driftOk sc dir (Just "tidy")
      driftFiles d `shouldBe` 1

  it "counts a file with only a changed line ending or trailing newline" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      writeUtf8 (dir </> "components/tidy/notes.md") "Tidy notes."
      [d] <- driftOk sc dir (Just "tidy")
      driftFiles d `shouldBe` 1

  it "shows unicode changes" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      writeUtf8 (dir </> "components/tidy/notes.md") "Tidy notes: café ✓\n"
      [d] <- driftOk sc dir (Just "tidy")
      diffLines d `shouldContain` ["+Tidy notes: café ✓"]

  it "writes nothing in the catalog directory" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      writeUtf8 (dir </> "components/tidy/notes.md") "changed\n"
      prior <- snapshot dir
      _ <- driftOk sc dir (Just "tidy")
      _ <- driftOk sc dir Nothing
      snapshot dir `shouldReturn` prior

-- ---------------------------------------------------------------------

leftOutSpec :: Spec
leftOutSpec = describe "drift of copies Pantry makes from other types" $ do
  it "ignores the hook parts Pantry leaves out upstream" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [(storedFrom up "guard" "plugin") {eType = "hook"}] (pluginCopy "guard")
      validateDir dir `shouldReturn` []
      driftOk sc dir (Just "guard") `shouldReturn` [Drift "guard" 0 ""]

  it "still shows a change to a hook file Pantry copies" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [(storedFrom up "guard" "plugin") {eType = "hook"}] (pluginCopy "guard")
      writeUtf8 (dir </> "components/guard/scripts/guard.sh") "#!/bin/sh\nexit 1\n"
      [d] <- driftOk sc dir (Just "guard")
      driftFiles d `shouldBe` 1
      diffLines d `shouldContain` ["+exit 1"]

  it "compares a single-file agent as agent.md" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let e = (storedFrom up "review-bot" "agents/review-bot.md") {eType = "agent", eTools = ["claude-code"]}
          copy =
            [ ("components/review-bot/agent.md", "---\nname: review-bot\ndescription: About review-bot.\n---\nInstructions of review-bot.\n")
            , ("components/review-bot/LICENSE", "Root license\n")
            ]
      dir <- catalogDir sc [e] copy
      validateDir dir `shouldReturn` []
      driftOk sc dir (Just "review-bot") `shouldReturn` [Drift "review-bot" 0 ""]

  it "ignores the other files of an agent folder upstream" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let e = (storedFrom up "crew-reviewer" "crew/reviewer") {eType = "agent"}
          copy =
            [ ("components/crew-reviewer/agent.md", "---\nname: crew-reviewer\ndescription: About crew-reviewer.\n---\nInstructions of crew-reviewer.\n")
            , ("components/crew-reviewer/agent.toml", "name = \"crew-reviewer\"\ndescription = \"About crew-reviewer.\"\ndeveloper_instructions = \"Instructions of crew-reviewer.\"\n")
            , ("components/crew-reviewer/LICENSE", "Root license\n")
            ]
      dir <- catalogDir sc [e] copy
      -- SPEC GAP: upstream's notes.md isn't one of the files install takes
      -- from an agent folder, so a copy without it has no differences.
      driftOk sc dir (Just "crew-reviewer") `shouldReturn` [Drift "crew-reviewer" 0 ""]

-- ---------------------------------------------------------------------

refusalSpec :: Spec
refusalSpec = describe "a refusal" $ do
  it "reports the problems of pantry validate" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let broken = Text.replace "    description: About tidy.\n" "" (catalogYaml [storedFrom up "tidy" "skills/tidy"])
      dir <- catalogDirText sc broken (tidyCopy "tidy")
      problems <- validateDir dir
      problems `shouldSatisfy` (not . null)
      drift (scDirs sc) dir Nothing `shouldReturn` Left (CatalogProblems (dir </> "catalog.yaml") problems)

  it "reports no such entry" $
    withScene $ \sc -> do
      (_, dir) <- tidyCatalog sc
      drift (scDirs sc) dir (Just "nope") `shouldReturn` Left (NoSuchEntry "nope" (dir </> "catalog.yaml"))

  it "reports a referenced entry as not stored" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up] []
      drift (scDirs sc) dir (Just "tidy") `shouldReturn` Left (NotStored "tidy")

  it "reports a planned entry as not stored" $
    withScene $ \sc -> do
      dir <- catalogDir sc [planned "later"] []
      drift (scDirs sc) dir (Just "later") `shouldReturn` Left (NotStored "later")

  it "reports a named stored entry without source.commit" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [storedNoCommit up "tidy" "skills/tidy"] (tidyCopy "tidy")
      drift (scDirs sc) dir (Just "tidy") `shouldReturn` Left (NoSourceCommit "tidy")

  it "reports an upstream it can't fetch as SourceFailed" $
    withScene $ \sc -> do
      let gone = "file://localhost" <> Text.pack (scRoot sc) <> "/repos/nowhere"
          e = (stored "tidy") {eSource = Just (gone, "skills/tidy", Just (Text.replicate 40 "a"))}
      dir <- catalogDir sc [e] (tidyCopy "tidy")
      r <- drift (scDirs sc) dir (Just "tidy")
      case r of
        Left (SourceFailed _) -> pure ()
        other -> expectationFailure ("expected SourceFailed, got " <> show other)

-- ---------------------------------------------------------------------

selectionSpec :: Spec
selectionSpec = describe "drift without a name" $ do
  it "returns every stored entry with a source.commit, sorted by name" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let es =
            [ storedFrom up "tidy" "skills/tidy"
            , (storedFrom up "guard" "plugin") {eType = "hook"}
            ]
      dir <- catalogDir sc es (tidyCopy "tidy" <> pluginCopy "guard")
      writeUtf8 (dir </> "components/tidy/notes.md") "changed\n"
      map (\d -> (driftEntry d, driftFiles d)) <$> driftOk sc dir Nothing
        `shouldReturn` [("guard", 0), ("tidy", 1)]

  it "skips stored entries without source.commit, and referenced and planned ones" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let es =
            [ stored "restate"
            , storedNoCommit up "zeta" "skills/tidy"
            , storedFrom up "tidy" "skills/tidy"
            , refAgentMd up
            , planned "later"
            ]
      dir <- catalogDir sc es (tidyCopy "tidy")
      map driftEntry <$> driftOk sc dir Nothing `shouldReturn` ["tidy"]

  it "returns an empty list when nothing is stored with a commit" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      dir <- catalogDir sc [refSkill up, stored "restate"] []
      driftOk sc dir Nothing `shouldReturn` []

  it "with a name returns that entry alone" $
    withScene $ \sc -> do
      (up, _) <- mkMaintainUpstream sc
      let es = [storedFrom up "tidy" "skills/tidy", (storedFrom up "guard" "plugin") {eType = "hook"}]
      dir <- catalogDir sc es (tidyCopy "tidy" <> pluginCopy "guard")
      map driftEntry <$> driftOk sc dir (Just "guard") `shouldReturn` ["guard"]
