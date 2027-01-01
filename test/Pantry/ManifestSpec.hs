-- | Tests for the manifest file, written from docs/manifest-proposal.md and
-- the contract of "Pantry.Manifest", not from the implementation.
--
-- Each fixture is @test/fixtures/manifest-NAME/manifest.yaml@. Messages are
-- checked loosely: a diagnostic must mention the offending field or value.
-- Where the proposal is silent, a test carries a @SPEC GAP:@ comment that
-- says what it assumes. The environment tests change @XDG_CONFIG_HOME@, so
-- nothing here is marked @parallel@.
module Pantry.ManifestSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, zipWithM_)
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog (Tool (..))
import Pantry.Diagnostic (Diagnostic (..), Pos (..), isError)
import Pantry.Manifest
import Pantry.Subscriptions (Location (..))
import System.Directory
  ( createDirectory
  , doesPathExist
  , getHomeDirectory
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

-- | An expected diagnostic: line, column, and substrings the message must
-- all contain.
data Want = Want Int Int [Text]

fixturePath :: FilePath -> FilePath
fixturePath name = "test" </> "fixtures" </> ("manifest-" <> name) </> "manifest.yaml"

parseFixture :: FilePath -> IO (Either [Diagnostic] Manifest)
parseFixture name = parseManifest (fixturePath name) "/home/me" <$> BL.readFile (fixturePath name)

-- | The fixture must be rejected with exactly these diagnostics, in order.
rejects :: FilePath -> [Want] -> Expectation
rejects name wants = parseFixture name >>= \case
  Right m -> expectationFailure ("expected diagnostics, got " <> show m)
  Left diagnostics -> do
    map diagnosticPos diagnostics `shouldBe` [Just (Pos l c) | Want l c _ <- wants]
    forM_ diagnostics $ \d -> do
      diagnosticFile d `shouldBe` fixturePath name
      isError d `shouldBe` True
    zipWithM_
      (\d (Want _ _ parts) -> forM_ parts $ \part -> Text.unpack (diagnosticMessage d) `shouldContain` Text.unpack part)
      diagnostics
      wants

withScratchDir :: (FilePath -> IO a) -> IO a
withScratchDir =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-manifest"
        hClose handle
        removeFile file
        createDirectory file
        pure file
    )
    removePathForcibly

-- | Run an action with @XDG_CONFIG_HOME@ set (or unset), then restore it.
withXdgConfigHome :: Maybe FilePath -> IO a -> IO a
withXdgConfigHome new action =
  bracket (lookupEnv "XDG_CONFIG_HOME") put (\_ -> put new >> action)
  where
    put = maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME")

spec :: Spec
spec = do
  describe "a valid manifest" $ do
    it "reads every location form and both component forms" $
      parseFixture "valid"
        `shouldReturn` Right
          Manifest
            { manifestCatalogs =
                [ ManifestCatalog "local" (LocalPath "/srv/catalog")
                , ManifestCatalog "mine" (LocalPath "/home/me/code/my-catalog")
                , ManifestCatalog "plain" (GitUrl "https://example.com/plain.git" Nothing)
                , ManifestCatalog "staples" (GitUrl "https://github.com/gxmas/pantry-catalog" Nothing)
                , ManifestCatalog "team" (GitUrl "https://git.example.com/team/catalog" (Just "main"))
                ]
            , manifestComponents =
                [ ManifestComponent "staples" "tldr" Nothing (Pos 13 5)
                , ManifestComponent "team" "standup" Nothing (Pos 14 5)
                , ManifestComponent "team" "code-reviewer" (Just [ClaudeCode, Codex]) (Pos 15 5)
                , ManifestComponent "mine" "notes" Nothing (Pos 17 5)
                ]
            }

    it "may list nothing" $
      parseFixture "empty" `shouldReturn` Right (Manifest [] [])

    -- SPEC GAP: the proposal says the entry installs once, but not which
    -- item counts when their tools differ. The first one does.
    it "keeps the first copy of an entry listed twice" $
      parseFixture "same-entry-twice"
        `shouldReturn` Right
          ( Manifest
              [ManifestCatalog "staples" (GitUrl "https://example.com/staples" Nothing)]
              [ ManifestComponent "staples" "tldr" Nothing (Pos 5 5)
              , ManifestComponent "staples" "review" Nothing (Pos 6 5)
              ]
          )

  describe "format" $ do
    it "is required, and the rest is checked as format 1" $
      rejects "missing-format" [Want 1 1 ["format"], Want 2 3 ["Staples"]]
    it "is the only problem reported when it's unknown" $
      rejects "unknown-format" [Want 1 9 ["format", "2"]]

  describe "required fields" $ do
    -- SPEC GAP: the proposal calls only format required. catalogs and
    -- components are too, as catalogs is in the subscriptions file.
    it "include catalogs, without also reporting each component's catalog" $
      rejects "missing-catalogs" [Want 1 1 ["catalogs"]]
    it "include components" $
      rejects "missing-components" [Want 1 1 ["components"]]

  describe "unknown fields" $ do
    it "are errors at the top level" $
      rejects "unknown-top-level-field" [Want 2 1 ["owner"]]
    it "are errors in a catalog" $
      rejects "unknown-catalog-field" [Want 5 5 ["branch"]]
    it "are errors in a component" $
      rejects "unknown-component-field" [Want 6 5 ["version"]]

  describe "catalogs" $ do
    it "need a safe short name, reported once and not for each use" $
      rejects "unsafe-catalog-name" [Want 3 3 ["My_Catalog"]]
    it "need a full URL when written as a string" $
      rejects "url-string-invalid" [Want 3 12 ["example.com/staples"]]
    it "need a full URL in url" $
      rejects "url-invalid" [Want 4 10 ["url", "example.com/staples"]]
    it "need an absolute path, or one under ~/" $
      rejects "path-relative" [Want 4 11 ["path", "code/my-catalog"]]
    it "can't have both url and path" $
      rejects "url-and-path" [Want 5 11 ["url", "path"]]
    it "need one of url and path" $
      rejects "no-url-or-path" [Want 4 5 ["url", "path"]]
    it "can't have ref with path" $
      rejects "ref-with-path" [Want 5 5 ["ref", "path"]]
    it "can't be a list" $
      rejects "catalog-is-list" [Want 3 9 ["URL"]]

  describe "components" $ do
    it "must be written as CATALOG/ENTRY" $
      rejects
        "malformed-component"
        [ Want 5 5 ["CATALOG/ENTRY", "tldr"]
        , Want 6 5 ["CATALOG/ENTRY", "staples/"]
        , Want 7 5 ["CATALOG/ENTRY", "/tldr"]
        , Want 8 5 ["CATALOG/ENTRY", "staples/tldr/extra"]
        , -- SPEC GAP: no catalog can hold an entry with an unsafe name, so
          -- the manifest check rejects one.
          Want 9 5 ["CATALOG/ENTRY", "staples/Tldr"]
        , Want 10 11 ["CATALOG/ENTRY", "tldr"]
        ]
    it "need a name when written as a block" $
      rejects "component-missing-name" [Want 5 5 ["name"]]
    it "can't be a list" $
      rejects "component-is-list" [Want 5 5 ["CATALOG/ENTRY"]]
    it "must name a catalog the manifest lists" $
      rejects "undeclared-catalog" [Want 5 5 ["team"], Want 6 11 ["team"]]
    it "must name tools Pantry knows" $
      rejects "unknown-tool" [Want 6 20 ["vim"]]
    it "can't take the same entry name from two catalogs" $
      rejects "same-entry-two-catalogs" [Want 8 11 ["team/tldr", "staples/tldr", "line 6"]]

  describe "several problems in one file" $
    it "are all reported in one run, sorted by position" $
      rejects
        "several-problems"
        [ Want 2 1 ["owner"]
        , Want 4 3 ["Bad_Name"]
        , Want 5 12 ["example.com/staples"]
        , Want 7 10 ["nope"]
        , Want 8 11 ["not both"]
        , Want 8 11 ["rel/team"]
        , Want 9 5 ["branch"]
        , Want 11 5 ["tldr"]
        , Want 12 5 ["ghost"]
        , Want 14 11 ["team/standup", "staples/standup"]
        , Want 15 13 ["vim"]
        , Want 16 5 ["version"]
        ]

  describe "readManifest" $ do
    it "returns Nothing for a missing file and creates nothing" $
      withScratchDir $ \dir -> do
        readManifest (dir </> "pantry" </> "manifest.yaml") `shouldReturn` Right Nothing
        readManifest (dir </> "manifest.yaml") `shouldReturn` Right Nothing
        listDirectory dir `shouldReturn` []
    it "reads a file, expanding ~/ with the home directory" $ do
      home <- getHomeDirectory
      result <- readManifest (fixturePath "valid")
      [p | Right (Just m) <- [result], ManifestCatalog "mine" (LocalPath p) <- manifestCatalogs m]
        `shouldBe` [home </> "code/my-catalog"]
    it "returns the problems in an invalid file" $ do
      result <- readManifest (fixturePath "unknown-format")
      either (map diagnosticPos) (const []) result `shouldBe` [Just (Pos 1 9)]

  describe "manifestFile" $ do
    it "is under XDG_CONFIG_HOME when it is set, and isn't created" $
      withScratchDir $ \dir -> withXdgConfigHome (Just dir) $ do
        manifestFile `shouldReturn` dir </> "pantry" </> "manifest.yaml"
        doesPathExist (dir </> "pantry") `shouldReturn` False
    it "falls back to ~/.config when XDG_CONFIG_HOME is unset" $ do
      home <- getHomeDirectory
      withXdgConfigHome Nothing $
        manifestFile `shouldReturn` home </> ".config" </> "pantry" </> "manifest.yaml"
