-- | Tests for matching a manifest's catalogs to the ones the user follows,
-- written from the manifest proposal (now docs/design.md, "The manifest")
-- and the contract of "Pantry.ManifestResolve", not from the
-- implementation.
--
-- Where the proposal is silent, a test carries a @SPEC GAP:@ comment that
-- says what it assumes.
module Pantry.ManifestResolveSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Pantry.Diagnostic (Pos (..))
import Pantry.Manifest (Manifest (..), ManifestCatalog (..), ManifestComponent (..))
import Pantry.ManifestResolve
import Pantry.Subscriptions (Location (..), Subscription (..))
import Test.Hspec

url, otherUrl, thirdUrl :: Text
url = "https://git.example.com/team/catalog"
otherUrl = "https://git.example.com/other/catalog"
thirdUrl = "https://git.example.com/third/catalog"

git :: Text -> Location
git u = GitUrl u Nothing

component :: Int -> Text -> Text -> ManifestComponent
component line catalog entry = ManifestComponent catalog entry Nothing (Pos line 5)

-- | A manifest with these catalogs and one component, @thing@, from each.
manifestOf :: [(Text, Location)] -> Manifest
manifestOf cats =
  Manifest
    [ManifestCatalog name loc | (name, loc) <- cats]
    [component line name "thing" | (line, (name, _)) <- zip [10 ..] cats]

matchesOf :: [Subscription] -> [(Text, Location)] -> [(Text, CatalogMatch)]
matchesOf subs cats = let (matches, _, _) = resolveManifest subs (manifestOf cats) in Map.toList matches

spec :: Spec
spec = do
  describe "resolveManifest" $ do
    it "matches a catalog by URL, whatever the user named it" $ do
      let cats = [("mine", git url)]
      matchesOf [Subscription "staples" (git url)] cats `shouldBe` [("mine", Followed "staples")]
      matchesOf [Subscription "gx" (git url)] cats `shouldBe` [("mine", Followed "gx")]

    it "gives each component its local catalog name, in manifest order" $ do
      let a = component 7 "mine" "zeta"
          b = component 8 "new" "beta"
          c = component 9 "mine" "alpha"
          m = Manifest [ManifestCatalog "mine" (git url), ManifestCatalog "new" (git otherUrl)] [a, b, c]
          (_, usable, conflicted) = resolveManifest [Subscription "gx" (git url)] m
      usable `shouldBe` [ResolvedComponent a "gx", ResolvedComponent b "new", ResolvedComponent c "gx"]
      conflicted `shouldBe` []

    it "doesn't match a catalog that only has the same name" $
      matchesOf [Subscription "team" (git otherUrl)] [("team", git url)]
        `shouldBe` [("team", ToFollow "team-2" (git url))]

    it "follows a new catalog under the manifest's short name when it's free" $ do
      let loc = GitUrl url (Just "main")
      matchesOf [Subscription "staples" (git otherUrl)] [("team", loc)]
        `shouldBe` [("team", ToFollow "team" loc)]

    it "gives components the free name when the short name is taken" $ do
      let (_, usable, _) = resolveManifest [Subscription "team" (git otherUrl)] (manifestOf [("team", git url)])
      map rcLocalName usable `shouldBe` ["team-2"]

    it "never picks one local name for two new catalogs" $
      matchesOf [Subscription "team" (git otherUrl)] [("team", git url), ("team-2", git thirdUrl)]
        `shouldBe` [("team", ToFollow "team-3" (git url)), ("team-2", ToFollow "team-2" (git thirdUrl))]

    it "reports a different ref, and sets that catalog's components apart" $ do
      let m = manifestOf [("fine", git otherUrl), ("team", GitUrl url (Just "dev"))]
          subs = [Subscription "gx" (GitUrl url (Just "main")), Subscription "ok" (git otherUrl)]
          (matches, usable, conflicted) = resolveManifest subs m
      Map.toList matches
        `shouldBe` [("fine", Followed "ok"), ("team", RefConflict "gx" (Just "dev") (Just "main"))]
      usable `shouldBe` [ResolvedComponent (component 10 "fine" "thing") "ok"]
      conflicted `shouldBe` [ResolvedComponent (component 11 "team" "thing") "gx"]

    it "accepts the followed ref when the manifest names none" $ do
      matchesOf [Subscription "gx" (GitUrl url (Just "main"))] [("team", git url)]
        `shouldBe` [("team", Followed "gx")]

    it "reports a named ref when the subscription names none" $ do
      -- SPEC GAP: only git knows the default branch, so this is a conflict
      -- even when the default branch is the one the manifest names.
      matchesOf [Subscription "gx" (git url)] [("team", GitUrl url (Just "main"))]
        `shouldBe` [("team", RefConflict "gx" (Just "main") Nothing)]

    it "prefers the subscription with the same ref when a URL is followed twice" $
      -- SPEC GAP: the subscriptions file may list one URL under two names.
      matchesOf
        [Subscription "a" (GitUrl url (Just "main")), Subscription "b" (GitUrl url (Just "dev"))]
        [("team", GitUrl url (Just "dev"))]
        `shouldBe` [("team", Followed "b")]

    it "follows a new catalog once when the manifest lists it under two names" $
      -- SPEC GAP: both short names then mean the one local catalog.
      matchesOf [] [("a", git url), ("b", git (url <> ".git"))]
        `shouldBe` [("a", ToFollow "a" (git url)), ("b", ToFollow "a" (git url))]

    it "follows a new URL listed with two refs as two catalogs" $ do
      -- SPEC GAP: the user follows neither, so there is no subscription for
      -- either ref to conflict with.
      let main = GitUrl url (Just "main")
          dev = GitUrl url (Just "dev")
      matchesOf [] [("a", main), ("b", dev)] `shouldBe` [("a", ToFollow "a" main), ("b", ToFollow "b" dev)]

    it "matches a path catalog by its directory" $
      matchesOf [Subscription "local" (LocalPath "/srv/catalog/")] [("mine", LocalPath "/srv/catalog")]
        `shouldBe` [("mine", Followed "local")]

    it "resolves an empty manifest to nothing" $
      resolveManifest [Subscription "gx" (git url)] (Manifest [] []) `shouldBe` (Map.empty, [], [])

  describe "sameLocation" $ do
    it "ignores a trailing / and .git in a URL" $ do
      sameLocation (git "https://h/r") (git "https://h/r.git/") `shouldBe` True
      sameLocation (git "https://h/r/") (git "https://h/r.git") `shouldBe` True

    it "ignores refs" $
      sameLocation (GitUrl url (Just "main")) (GitUrl url (Just "dev")) `shouldBe` True

    it "tells URLs, hosts and schemes apart" $ do
      sameLocation (git "https://h/r") (git "https://h/r2") `shouldBe` False
      sameLocation (git "https://h/r") (git "https://other/r") `shouldBe` False
      sameLocation (git "https://h/r") (git "ssh://h/r") `shouldBe` False

    it "compares normalised paths" $ do
      sameLocation (LocalPath "/srv/catalog") (LocalPath "/srv/./catalog//") `shouldBe` True
      sameLocation (LocalPath "/srv/catalog") (LocalPath "/srv/other") `shouldBe` False

    it "keeps .git in a path" $
      sameLocation (LocalPath "/srv/catalog") (LocalPath "/srv/catalog.git") `shouldBe` False

    it "never matches a URL to a path" $
      sameLocation (git "file:///srv/catalog") (LocalPath "/srv/catalog") `shouldBe` False

  describe "freeName" $ do
    it "keeps a free name" $
      freeName ["staples"] "team" `shouldBe` "team"

    it "counts up from 2 to the first free name" $ do
      freeName ["team"] "team" `shouldBe` "team-2"
      freeName ["team", "team-3", "team-2"] "team" `shouldBe` "team-4"
