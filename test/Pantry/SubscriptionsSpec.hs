-- | Tests for the subscriptions file, written from docs/subscriptions.md and
-- the contract of 'readSubscriptions' and 'subscriptionsFile', not from the
-- implementation.
--
-- Fixtures are written into scratch directories at runtime. Messages are
-- checked loosely: a diagnostic must mention the offending field name or
-- value. The environment tests change @XDG_CONFIG_HOME@, so nothing here is
-- marked @parallel@.
module Pantry.SubscriptionsSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, unless, zipWithM_)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Diagnostic (Diagnostic (..), Pos (..), renderDiagnostic)
import Pantry.Subscriptions
import System.Directory
  ( createDirectory
  , doesFileExist
  , getHomeDirectory
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

-- | An expected diagnostic: line, column, and substrings of which the message
-- must contain at least one (none listed means the message is not checked).
data Want = Want Int Int [Text]

-- | Run an action with a fresh empty directory, removed afterwards.
withScratchDir :: (FilePath -> IO a) -> IO a
withScratchDir =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-subscriptions"
        hClose handle
        removeFile file
        createDirectory file
        pure file
    )
    removePathForcibly

-- | Write a file as UTF-8, whatever the locale.
writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

readUtf8 :: FilePath -> IO Text
readUtf8 path = Encoding.decodeUtf8 <$> ByteString.readFile path

-- | Write the given lines as @catalogs.yaml@ in a scratch directory and read
-- them back. The action also gets the path.
withFile :: [Text] -> (FilePath -> Either [Diagnostic] [Subscription] -> IO a) -> IO a
withFile contents action = withScratchDir $ \dir -> do
  let path = dir </> "catalogs.yaml"
  writeUtf8 path (Text.unlines contents)
  result <- readSubscriptions path
  action path result

-- | The file must be rejected with exactly these diagnostics, in order.
rejects :: [Text] -> [Want] -> Expectation
rejects contents wants = withFile contents $ \path result -> case result of
  Right subs -> expectationFailure ("expected diagnostics, got " <> show subs)
  Left diagnostics -> do
    let describeAll = Text.unpack (Text.unlines (map renderDiagnostic diagnostics))
    map diagnosticPos diagnostics
      `shouldBe` [Just (Pos line column) | Want line column _ <- wants]
    forM_ diagnostics $ \d -> diagnosticFile d `shouldBe` path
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

-- | The file must be accepted, with exactly these subscriptions.
accepts :: [Text] -> [Subscription] -> Expectation
accepts contents expected = withFile contents $ \_ result ->
  result `shouldBe` Right expected

officialUrl :: Text
officialUrl = "https://github.com/gxmas/pantry-catalog"

-- | The YAML shown under "First run" in docs/subscriptions.md.
firstRunText :: Text
firstRunText =
  Text.unlines
    [ "format: 1"
    , "catalogs:"
    , "  official:"
    , "    url: https://github.com/gxmas/pantry-catalog"
    , "    ref: main"
    ]

-- | Run an action with @XDG_CONFIG_HOME@ set (or unset), then restore it.
withXdgConfigHome :: Maybe FilePath -> IO a -> IO a
withXdgConfigHome new action =
  bracket
    (lookupEnv "XDG_CONFIG_HOME")
    (maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME"))
    (\_ -> maybe (unsetEnv "XDG_CONFIG_HOME") (setEnv "XDG_CONFIG_HOME") new >> action)

spec :: Spec
spec = do
  describe "defaultSubscriptions" $
    it "is the official catalog following main" $
      defaultSubscriptions
        `shouldBe` [Subscription "official" (GitUrl officialUrl (Just "main"))]

  describe "a valid file" $ do
    it "reads both kinds of catalog, sorted by name" $ do
      home <- getHomeDirectory
      accepts
        [ "format: 1"
        , "catalogs:"
        , "  zeta:"
        , "    path: /srv/catalogs/zeta"
        , "  official:"
        , "    url: https://github.com/gxmas/pantry-catalog"
        , "    ref: main"
        , "  mine:"
        , "    path: ~/code/my-catalog"
        , "  plain:"
        , "    url: https://example.com/team/plain.git"
        , "  tagged-2:"
        , "    url: ssh://git@example.com/team/tagged"
        , "    ref: v1.2.0"
        ]
        [ Subscription "mine" (LocalPath (home </> "code" </> "my-catalog"))
        , Subscription "official" (GitUrl officialUrl (Just "main"))
        , Subscription "plain" (GitUrl "https://example.com/team/plain.git" Nothing)
        , Subscription "tagged-2" (GitUrl "ssh://git@example.com/team/tagged" (Just "v1.2.0"))
        , Subscription "zeta" (LocalPath "/srv/catalogs/zeta")
        ]

    it "accepts an empty catalogs mapping" $
      accepts ["format: 1", "catalogs: {}"] []

    it "accepts quoted names and flow style" $
      accepts
        ["format: 1", "catalogs:", "  \"mine\": {path: /tmp/mine}"]
        [Subscription "mine" (LocalPath "/tmp/mine")]

    it "accepts non-ASCII text in a path, whatever the locale" $
      accepts
        ["format: 1", "catalogs:", "  mine:", "    path: /tmp/caf\233"]
        [Subscription "mine" (LocalPath "/tmp/caf\233")]

    it "expands ~/ with the home directory and leaves absolute paths alone" $ do
      home <- getHomeDirectory
      withFile
        [ "format: 1"
        , "catalogs:"
        , "  a:"
        , "    path: ~/x"
        , "  b:"
        , "    path: /x"
        ]
        $ \_ result -> do
          let paths = [p | Right subs <- [result], Subscription _ (LocalPath p) <- subs]
          paths `shouldBe` [home </> "x", "/x"]

  describe "first run" $ do
    it "writes the default file, creating missing directories, and returns the default" $
      withScratchDir $ \dir -> do
        let path = dir </> "not" </> "yet" </> "pantry" </> "catalogs.yaml"
        readSubscriptions path `shouldReturn` Right defaultSubscriptions
        doesFileExist path `shouldReturn` True
        text <- readUtf8 path
        Text.stripEnd text `shouldBe` Text.stripEnd firstRunText

    it "works when only the file is missing" $
      withScratchDir $ \dir -> do
        let path = dir </> "catalogs.yaml"
        readSubscriptions path `shouldReturn` Right defaultSubscriptions
        doesFileExist path `shouldReturn` True

    it "writes a file that reads back to the same value" $
      withScratchDir $ \dir -> do
        let path = dir </> "pantry" </> "catalogs.yaml"
        first <- readSubscriptions path
        second <- readSubscriptions path
        first `shouldBe` Right defaultSubscriptions
        second `shouldBe` first

    it "does not rewrite a file that exists" $
      withScratchDir $ \dir -> do
        let path = dir </> "catalogs.yaml"
            contents = "format: 1\ncatalogs: {}\n"
        writeUtf8 path contents
        readSubscriptions path `shouldReturn` Right []
        readUtf8 path `shouldReturn` contents

    it "does not bring official back after it is removed" $
      withScratchDir $ \dir -> do
        let path = dir </> "pantry" </> "catalogs.yaml"
        _ <- readSubscriptions path
        writeUtf8 path "format: 1\ncatalogs: {}\n"
        readSubscriptions path `shouldReturn` Right []
        readSubscriptions path `shouldReturn` Right []
        readUtf8 path `shouldReturn` "format: 1\ncatalogs: {}\n"

    it "starts over from the default when the whole file is deleted" $
      withScratchDir $ \dir -> do
        let path = dir </> "catalogs.yaml"
        writeUtf8 path "format: 1\ncatalogs: {}\n"
        removeFile path
        readSubscriptions path `shouldReturn` Right defaultSubscriptions

    it "does not create the file when it is invalid" $
      withScratchDir $ \dir -> do
        let path = dir </> "catalogs.yaml"
        writeUtf8 path "catalogs: {}\n"
        _ <- readSubscriptions path
        readUtf8 path `shouldReturn` "catalogs: {}\n"

  describe "format" $ do
    it "is required" $
      rejects ["catalogs: {}"] [Want 1 1 ["format"]]
    it "must be 1" $
      rejects ["format: 2", "catalogs: {}"] [Want 1 9 ["format", "2"]]
    it "must be a number" $
      rejects ["format: one", "catalogs: {}"] [Want 1 9 ["format", "one"]]
    it "must not be 0" $
      rejects ["format: 0", "catalogs: {}"] [Want 1 9 ["format", "0"]]

  describe "catalogs" $ do
    it "is required" $
      rejects ["format: 1"] [Want 1 1 ["catalogs"]]
    it "must be a mapping, not a list" $
      rejects ["format: 1", "catalogs: [official]"] [Want 2 11 ["catalogs"]]
    it "must be a mapping, not a string" $
      rejects ["format: 1", "catalogs: official"] [Want 2 11 ["catalogs"]]

  describe "catalog names" $ do
    let named name = ["format: 1", "catalogs:", "  " <> name <> ":", "    path: /tmp/x"]
    it "rejects uppercase letters" $
      rejects (named "Official") [Want 3 3 ["Official"]]
    it "rejects underscores" $
      rejects (named "my_catalog") [Want 3 3 ["my_catalog"]]
    it "rejects a slash that would climb out of the cache" $
      rejects (named "\"../x\"") [Want 3 3 ["../x"]]
    it "rejects the empty name" $
      rejects (named "\"\"") [Want 3 3 []]
    it "rejects a name starting with a hyphen" $
      rejects (named "-a") [Want 3 3 []]
    it "accepts a name starting with a digit" $
      accepts (named "1-a") [Subscription "1-a" (LocalPath "/tmp/x")]
    it "accepts digits and hyphens" $
      accepts (named "a-1-b") [Subscription "a-1-b" (LocalPath "/tmp/x")]

  describe "url and path" $ do
    it "rejects both in one catalog" $
      -- The spec does not say which key the error points at, only that it
      -- belongs to this catalog's mapping (lines 4 and 5).
      withFile
        [ "format: 1"
        , "catalogs:"
        , "  mine:"
        , "    url: https://example.com/x"
        , "    path: /tmp/x"
        ]
        $ \path result -> case result of
          Right subs -> expectationFailure ("expected diagnostics, got " <> show subs)
          Left diagnostics -> do
            length diagnostics `shouldBe` 1
            forM_ diagnostics $ \d -> do
              diagnosticFile d `shouldBe` path
              fmap posLine (diagnosticPos d) `shouldSatisfy` (`elem` [Just 4, Just 5])
              any (`Text.isInfixOf` diagnosticMessage d) ["url", "path"] `shouldBe` True
    it "rejects neither, pointing at the first key of the catalog" $
      rejects
        ["format: 1", "catalogs:", "  mine:", "    ref: main"]
        [Want 4 5 ["url", "path"]]

  describe "ref" $ do
    it "is not allowed with path" $
      rejects
        ["format: 1", "catalogs:", "  mine:", "    path: /tmp/x", "    ref: main"]
        [Want 5 5 ["ref"]]
    it "is not allowed with path, whichever key comes first" $
      rejects
        ["format: 1", "catalogs:", "  mine:", "    ref: main", "    path: /tmp/x"]
        [Want 4 5 ["ref"]]

  describe "url" $ do
    let url value = ["format: 1", "catalogs:", "  mine:", "    url: " <> value]
    it "needs a scheme" $
      rejects (url "github.com/gxmas/pantry-catalog") [Want 4 10 ["github.com/gxmas"]]
    it "needs a scheme, even in the scp-like git form" $
      rejects (url "git@github.com:gxmas/pantry-catalog") [Want 4 10 ["git@github.com"]]
    it "needs a host" $
      rejects (url "https:///gxmas/pantry-catalog") [Want 4 10 ["https:///gxmas"]]
    it "rejects a scheme with nothing after it" $
      rejects (url "https://") [Want 4 10 ["https://"]]

  describe "path" $ do
    let path value = ["format: 1", "catalogs:", "  mine:", "    path: " <> value]
    it "must not be relative" $
      rejects (path "code/my-catalog") [Want 4 11 ["path", "code/my-catalog"]]
    it "must not start with ./" $
      rejects (path "./my-catalog") [Want 4 11 ["path", "./my-catalog"]]
    it "must not start with ../" $
      rejects (path "../my-catalog") [Want 4 11 ["path", "../my-catalog"]]
    it "must not be another user's home" $
      rejects (path "~other/catalog") [Want 4 11 ["path", "~other/catalog"]]

  describe "unknown fields" $ do
    it "are errors at the top level, at the key" $
      rejects ["format: 1", "owner: me", "catalogs: {}"] [Want 2 1 ["owner"]]
    it "are errors in a catalog, at the key" $
      rejects
        ["format: 1", "catalogs:", "  mine:", "    path: /tmp/x", "    branch: main"]
        [Want 5 5 ["branch"]]
    it "are errors next to url, at the key" $
      rejects
        ["format: 1", "catalogs:", "  mine:", "    url: https://example.com/x", "    tag: v1"]
        [Want 5 5 ["tag"]]

  describe "repeated keys" $ do
    it "rejects a catalog name written twice" $
      rejects
        [ "format: 1"
        , "catalogs:"
        , "  mine:"
        , "    path: /tmp/a"
        , "  mine:"
        , "    path: /tmp/b"
        ]
        [Want 5 3 ["mine"]]
    it "rejects a plain name and its quoted twin" $
      rejects
        [ "format: 1"
        , "catalogs:"
        , "  mine:"
        , "    path: /tmp/a"
        , "  \"mine\":"
        , "    path: /tmp/b"
        ]
        [Want 5 3 ["mine"]]
    it "rejects a repeated field in a catalog" $
      rejects
        ["format: 1", "catalogs:", "  mine:", "    path: /tmp/a", "    path: /tmp/b"]
        [Want 5 5 ["path"]]
    it "rejects a repeated top-level key" $
      rejects ["format: 1", "format: 1", "catalogs: {}"] [Want 2 1 ["format"]]

  describe "YAML that does not parse" $
    it "reports one diagnostic for the file" $
      withFile ["format: 1", "catalogs: ["] $ \path result -> case result of
        Right subs -> expectationFailure ("expected a diagnostic, got " <> show subs)
        Left diagnostics -> do
          length diagnostics `shouldBe` 1
          map diagnosticFile diagnostics `shouldBe` [path]
          forM_ (map diagnosticPos diagnostics) $ \case
            Nothing -> pure ()
            Just (Pos line column) -> (line >= 1 && column >= 1) `shouldBe` True

  describe "positions" $ do
    it "count characters, not bytes" $
      -- "\233" is two bytes in UTF-8.
      rejects
        ["format: 1", "catalogs:", "  mine: {path: /tmp/\233, ref: main}"]
        [Want 3 24 ["ref"]]
    it "are not shifted by comments and blank lines" $
      rejects
        [ "# my catalogs"
        , "format: 1"
        , ""
        , "catalogs:"
        , "  # the only one"
        , "  mine:"
        , "    path: relative"
        ]
        [Want 7 11 ["path", "relative"]]

  describe "several problems in one file" $ do
    it "reports all of them, sorted by position" $
      rejects
        [ "format: 1"
        , "owner: me"
        , "catalogs:"
        , "  Bad_Name:"
        , "    path: /tmp/a"
        , "  mine:"
        , "    url: example.com/x"
        , "  other:"
        , "    path: rel/x"
        , "    ref: main"
        ]
        [ Want 2 1 ["owner"]
        , Want 4 3 ["Bad_Name"]
        , Want 7 10 ["example.com/x"]
        , Want 9 11 ["rel/x"]
        , Want 10 5 ["ref"]
        ]
    it "puts a missing field first, however late it is detected" $
      rejects
        ["catalogs:", "  Bad:", "    path: /tmp/a"]
        [Want 1 1 ["format"], Want 2 3 ["Bad"]]
    it "reports only an unsupported format, since a newer format may differ" $
      rejects
        ["format: 2", "catalogs:", "  mine:", "    path: rel"]
        [Want 1 9 ["format", "2"]]

  describe "subscriptionsFile" $ do
    it "is under XDG_CONFIG_HOME when it is set" $
      withXdgConfigHome (Just "/custom/config") $
        subscriptionsFile `shouldReturn` "/custom/config" </> "pantry" </> "catalogs.yaml"
    it "falls back to ~/.config when XDG_CONFIG_HOME is unset" $ do
      home <- getHomeDirectory
      withXdgConfigHome Nothing $
        subscriptionsFile `shouldReturn` home </> ".config" </> "pantry" </> "catalogs.yaml"
