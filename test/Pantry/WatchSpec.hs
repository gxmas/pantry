-- | Tests for @pantry watch@, written from docs/cli.md ("pantry watch"),
-- docs/design.md ("The copy is the record of local changes"), and the
-- haddocks of "Pantry.Store", not from any implementation.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.WatchSpec (spec) where

import Control.Monad (void)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Install (InstallProblem (..))
import Pantry.InstallFixtures
import Pantry.MaintainFixtures
import Pantry.Store
import Pantry.Validate (validateDir)
import System.FilePath ((</>))
import Test.Hspec

spec :: Spec
spec = do
  countingSpec
  selectionSpec
  branchSpec
  failureSpec
  refusalSpec

-- | An upstream with folders @a@, @ab@, @b@, @c@, pinned at @w1@, then:
--
-- * @w2@ changes @a/x.md@
-- * @w3@ changes @b/x.md@
-- * @w4@ adds @a/sub/y.md@
-- * @w5@ changes @ab/x.md@ (a sibling whose name starts with @a@)
-- * @w6@ changes only @README.md@
data W = W
  { wUp :: Up
  , wC :: [Text]
  -- ^ @w1@ to @w6@.
  }

mkW :: Sc -> IO W
mkW sc = do
  (dir, w1) <-
    mkRepo
      sc
      "watch-upstream"
      [ ("README.md", "Readme\n")
      , ("LICENSE", "L\n")
      , ("a/x.md", "a1\n")
      , ("ab/x.md", "ab1\n")
      , ("b/x.md", "b1\n")
      , ("c/x.md", "c1\n")
      ]
  w2 <- commitFiles dir [("a/x.md", "a2\n")]
  w3 <- commitFiles dir [("b/x.md", "b2\n")]
  w4 <- commitFiles dir [("a/sub/y.md", "y\n")]
  w5 <- commitFiles dir [("ab/x.md", "ab2\n")]
  w6 <- commitFiles dir [("README.md", "Readme 2\n")]
  pure (W (Up dir w1) [w1, w2, w3, w4, w5, w6])

wTuple :: W -> (Text, Text, Text, Text, Text, Text)
wTuple w = case wC w of
  [a, b, c, d, e, f] -> (a, b, c, d, e, f)
  _ -> error "fixture has six commits"

-- | A referenced entry pinned at the first commit.
refAt :: W -> Text -> Text -> E
refAt w n path = referenced n (upstreamUrl (upDir (wUp w))) path (upC1 (wUp w))

-- | A stored entry that records the first commit.
storedAt :: W -> Text -> Text -> E
storedAt w n path = (stored n) {eSource = Just (upstreamUrl (upDir (wUp w)), path, Just (upC1 (wUp w)))}

watchOk :: Sc -> FilePath -> Maybe Text -> IO ([Moved], [MaintainProblem])
watchOk sc dir n = watch (scDirs sc) dir n >>= shouldBeRight

-- ---------------------------------------------------------------------

countingSpec :: Spec
countingSpec = describe "counting commits" $ do
  it "counts only commits that change source.path, and names the latest one" $
    withScene $ \sc -> do
      w <- mkW sc
      let (w1, _, w3, w4, w5, _) = wTuple w
      dir <- catalogDir sc [refAt w "a" "a"] []
      watchOk sc dir Nothing `shouldReturn` ([Moved "a" "a" 2 w1 w4], [])
      -- w3 changed b, w5 changed ab, and w6 changed the readme: none count.
      w3 `shouldNotBe` w4
      w5 `shouldNotBe` w4

  it "does not count commits to a sibling folder whose name starts with the path" $
    withScene $ \sc -> do
      w <- mkW sc
      let (w1, _, _, _, w5, _) = wTuple w
      dir <- catalogDir sc [refAt w "ab" "ab"] []
      watchOk sc dir Nothing `shouldReturn` ([Moved "ab" "ab" 1 w1 w5], [])

  it "leaves out an entry whose path has no new commits, though the repository does" $
    withScene $ \sc -> do
      w <- mkW sc
      dir <- catalogDir sc [refAt w "c" "c"] []
      watchOk sc dir Nothing `shouldReturn` ([], [])

  it "leaves out an entry pinned at the latest commit" $
    withScene $ \sc -> do
      w <- mkW sc
      let e = (refAt w "a" "a") {eSource = Just (upstreamUrl (upDir (wUp w)), "a", Just (last (wC w)))}
      dir <- catalogDir sc [e] []
      watchOk sc dir Nothing `shouldReturn` ([], [])

  it "reports movedOld as the full source.commit and movedNew in full" $
    withScene $ \sc -> do
      w <- mkW sc
      dir <- catalogDir sc [refAt w "b" "b"] []
      ([m], []) <- watchOk sc dir Nothing
      Text.length (movedOld m) `shouldBe` 40
      Text.length (movedNew m) `shouldBe` 40
      movedPath m `shouldBe` "b"
      movedEntry m `shouldBe` "b"
      movedCount m `shouldBe` 1

  it "checks stored and referenced entries the same way, sorted by name" $
    withScene $ \sc -> do
      w <- mkW sc
      let (w1, _, w3, w4, _, _) = wTuple w
          -- Listed out of order on purpose.
          es = [storedAt w "b" "b", refAt w "a" "a", refAt w "c" "c"]
      dir <- catalogDir sc es []
      validateDir dir `shouldReturn` []
      watchOk sc dir Nothing
        `shouldReturn` ([Moved "a" "a" 2 w1 w4, Moved "b" "b" 1 w1 w3], [])

  it "counts every commit for an entry whose source.path is the repository root" $
    withScene $ \sc -> do
      w <- mkW sc
      let (w1, _, _, _, _, w6) = wTuple w
      -- SPEC GAP: the docs don't treat "." specially; a commit that
      -- changes any file changes the root, so all five count.
      dir <- catalogDir sc [refAt w "whole" "."] []
      watchOk sc dir Nothing `shouldReturn` ([Moved "whole" "." 5 w1 w6], [])

  it "checks each upstream repository: two repositories at once" $
    withScene $ \sc -> do
      w <- mkW sc
      (d2, p1) <- mkRepo sc "other-upstream" [("LICENSE", "L\n"), ("p/x.md", "p1\n")]
      p2 <- commitFiles d2 [("p/x.md", "p2\n")]
      let other = referenced "pee" (upstreamUrl d2) "p" p1
          (w1, w2, _, _, _, _) = wTuple w
      dir <- catalogDir sc [refAt w "a" "a", other] []
      (ms, ps) <- watchOk sc dir Nothing
      ps `shouldBe` []
      map movedEntry ms `shouldBe` ["a", "pee"]
      ms `shouldSatisfy` any (== Moved "pee" "p" 1 p1 p2)
      ms `shouldSatisfy` any (\m -> movedEntry m == "a" && movedOld m == w1 && movedCount m == 2 && w2 /= "")

  it "follows the default branch when it isn't called main" $
    withScene $ \sc -> do
      w <- mkW sc
      void (git (upDir (wUp w)) ["branch", "-m", "trunk"])
      let (w1, _, _, w4, _, _) = wTuple w
      dir <- catalogDir sc [refAt w "a" "a"] []
      watchOk sc dir Nothing `shouldReturn` ([Moved "a" "a" 2 w1 w4], [])

  it "writes nothing in the catalog directory" $
    withScene $ \sc -> do
      w <- mkW sc
      dir <- catalogDir sc [refAt w "a" "a", storedAt w "b" "b"] []
      prior <- snapshot dir
      _ <- watchOk sc dir Nothing
      _ <- watchOk sc dir (Just "a")
      snapshot dir `shouldReturn` prior

-- ---------------------------------------------------------------------

selectionSpec :: Spec
selectionSpec = describe "choosing entries" $ do
  it "with a name checks that entry alone" $
    withScene $ \sc -> do
      w <- mkW sc
      let (w1, _, w3, _, _, _) = wTuple w
      dir <- catalogDir sc [refAt w "a" "a", refAt w "b" "b"] []
      watchOk sc dir (Just "b") `shouldReturn` ([Moved "b" "b" 1 w1 w3], [])

  it "with a name and no new commits returns nothing moved" $
    withScene $ \sc -> do
      w <- mkW sc
      dir <- catalogDir sc [refAt w "a" "a", refAt w "c" "c"] []
      watchOk sc dir (Just "c") `shouldReturn` ([], [])

  it "without a name skips entries that have no source.commit" $
    withScene $ \sc -> do
      w <- mkW sc
      let (w1, _, _, w4, _, _) = wTuple w
          noCommit = (stored "plain") {eSource = Just (upstreamUrl (upDir (wUp w)), "a", Nothing)}
      dir <- catalogDir sc [refAt w "a" "a", noCommit, stored "restate", planned "later"] []
      watchOk sc dir Nothing `shouldReturn` ([Moved "a" "a" 2 w1 w4], [])

  it "with the name of an entry without source.commit reports NoSourceCommit" $
    withScene $ \sc -> do
      w <- mkW sc
      let noCommit = (stored "plain") {eSource = Just (upstreamUrl (upDir (wUp w)), "a", Nothing)}
      dir <- catalogDir sc [refAt w "a" "a", noCommit] []
      watch (scDirs sc) dir (Just "plain") `shouldReturn` Left (NoSourceCommit "plain")

  it "with the name of a stored entry that has no source at all reports NoSourceCommit" $
    withScene $ \sc -> do
      dir <- catalogDir sc [stored "restate"] []
      watch (scDirs sc) dir (Just "restate") `shouldReturn` Left (NoSourceCommit "restate")

  it "with nothing to check returns nothing moved and no problems" $
    withScene $ \sc -> do
      dir <- catalogDir sc [stored "restate", planned "later"] []
      watchOk sc dir Nothing `shouldReturn` ([], [])

-- ---------------------------------------------------------------------

branchSpec :: Spec
branchSpec = describe "a commit that isn't on the default branch" $ do
  -- A side branch from the first commit holds one commit that changes a.
  let sideCommit w = do
        let d = upDir (wUp w)
        void (git d ["checkout", "-q", "-b", "side", Text.unpack (upC1 (wUp w))])
        s <- commitFiles d [("a/side.md", "side\n")]
        void (git d ["checkout", "-q", "main"])
        pure s

  it "gives NotOnDefaultBranch in the per-entry list, with the entry and source.repo" $
    withScene $ \sc -> do
      w <- mkW sc
      s <- sideCommit w
      let repo = upstreamUrl (upDir (wUp w))
          e = (refAt w "onside" "a") {eSource = Just (repo, "a", Just s)}
      dir <- catalogDir sc [e] []
      watchOk sc dir Nothing `shouldReturn` ([], [NotOnDefaultBranch "onside" repo])
      watchOk sc dir (Just "onside") `shouldReturn` ([], [NotOnDefaultBranch "onside" repo])

  it "still checks the other entries" $
    withScene $ \sc -> do
      w <- mkW sc
      s <- sideCommit w
      let repo = upstreamUrl (upDir (wUp w))
          (w1, _, _, w4, _, _) = wTuple w
          e = (refAt w "onside" "a") {eSource = Just (repo, "a", Just s)}
      dir <- catalogDir sc [e, refAt w "a" "a"] []
      watchOk sc dir Nothing
        `shouldReturn` ([Moved "a" "a" 2 w1 w4], [NotOnDefaultBranch "onside" repo])

-- ---------------------------------------------------------------------

failureSpec :: Spec
failureSpec = describe "an upstream that can't be fetched" $ do
  let gone sc = "file://localhost" <> Text.pack (scRoot sc) <> "/repos/nowhere"

  it "gives a per-entry problem and still checks the other entries" $
    withScene $ \sc -> do
      w <- mkW sc
      let (w1, _, _, w4, _, _) = wTuple w
          lost = (stored "lost") {eSource = Just (gone sc, "x", Just (Text.replicate 40 "a"))}
      dir <- catalogDir sc [lost, refAt w "a" "a"] []
      (ms, ps) <- watchOk sc dir Nothing
      ms `shouldBe` [Moved "a" "a" 2 w1 w4]
      case ps of
        [SourceFailed (FetchFailed _ _)] -> pure ()
        other -> expectationFailure ("expected one fetch failure, got " <> show other)

  it "gives a per-entry problem when that entry is named" $
    withScene $ \sc -> do
      let lost = (stored "lost") {eSource = Just (gone sc, "x", Just (Text.replicate 40 "a"))}
      dir <- catalogDir sc [lost] []
      (ms, ps) <- watchOk sc dir (Just "lost")
      ms `shouldBe` []
      case ps of
        [SourceFailed (FetchFailed _ _)] -> pure ()
        other -> expectationFailure ("expected one fetch failure, got " <> show other)

-- ---------------------------------------------------------------------

refusalSpec :: Spec
refusalSpec = describe "a refusal prior fetching" $ do
  it "reports the problems of pantry validate" $
    withScene $ \sc -> do
      w <- mkW sc
      let broken = Text.replace "    description: About a.\n" "" (catalogYaml [refAt w "a" "a"])
      dir <- catalogDirText sc broken []
      problems <- validateDir dir
      problems `shouldSatisfy` (not . null)
      watch (scDirs sc) dir Nothing `shouldReturn` Left (CatalogProblems (dir </> "catalog.yaml") problems)

  it "reports no such entry" $
    withScene $ \sc -> do
      w <- mkW sc
      dir <- catalogDir sc [refAt w "a" "a"] []
      watch (scDirs sc) dir (Just "nope") `shouldReturn` Left (NoSuchEntry "nope" (dir </> "catalog.yaml"))
