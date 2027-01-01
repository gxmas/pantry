-- | Tests for the manifest file, written from the manifest proposal and the
-- contract of "Pantry.Manifest", not from the implementation. The proposal
-- is now docs/design.md, "The manifest", and for the file's fields
-- docs/installs.md, "The manifest".
--
-- Each fixture is @test/fixtures/manifest-NAME/manifest.yaml@. Messages are
-- checked loosely: a diagnostic must mention the offending field or value.
-- Where the proposal is silent, a test carries a @SPEC GAP:@ comment that
-- says what it assumes. The environment tests change @XDG_CONFIG_HOME@, so
-- nothing here is marked @parallel@.
module Pantry.ManifestSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_, zipWithM_)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Pantry.Catalog (Tool (..))
import Pantry.Diagnostic (Diagnostic (..), Pos (..), isError)
import Pantry.Manifest
import Pantry.Subscriptions (Location (..))
import System.Directory
  ( createDirectory
  , createFileLink
  , doesPathExist
  , getHomeDirectory
  , getTemporaryDirectory
  , listDirectory
  , pathIsSymbolicLink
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

-- | A file written by hand: comments, blank lines, quoted keys, and
-- components before catalogs.
handWritten :: [Text]
handWritten =
  [ "# My tools."                                       -- 0
  , "components:   # what I use"                        -- 1
  , ""                                                  -- 2
  , "    # Short help pages."                           -- 3
  , "    - staples/tldr   # daily"                      -- 4
  , ""                                                  -- 5
  , "    - tools: [claude-code]  # not Codex yet"       -- 6
  , "      # The team's."                               -- 7
  , "      \"name\": 'team/code-reviewer'"              -- 8
  , "    # Trying this one."                            -- 9
  , "    - {name: team/standup, tools: [codex]} # flow" -- 10
  , "    - name: \"mine/notes\""                        -- 11
  , "      tools:"                                      -- 12
  , "      - codex"                                     -- 13
  , "    # The end of the list."                        -- 14
  , ""                                                  -- 15
  , "\"catalogs\":"                                     -- 16
  , "   'team': {url: \"https://git.example.com/team\", ref: main}" -- 17
  , "   # Mine."                                        -- 18
  , "   mine:"                                          -- 19
  , "       path: ~/code/mine"                          -- 20
  , ""                                                  -- 21
  , "   \"staples\": https://example.com/staples"       -- 22
  , ""                                                  -- 23
  , "# Last."                                           -- 24
  , "format: 1"                                         -- 25
  ]

handWrittenManifest :: Manifest
handWrittenManifest =
  Manifest
    [ ManifestCatalog "mine" (LocalPath "/home/me/code/mine")
    , ManifestCatalog "staples" (GitUrl "https://example.com/staples" Nothing)
    , ManifestCatalog "team" (GitUrl "https://git.example.com/team" (Just "main"))
    ]
    [ comp "staples" "tldr" Nothing
    , comp "team" "code-reviewer" (Just [ClaudeCode])
    , comp "team" "standup" (Just [Codex])
    , comp "mine" "notes" (Just [Codex])
    ]

-- | A component whose position doesn't matter.
comp :: Text -> Text -> Maybe [Tool] -> ManifestComponent
comp catalog entry wanted = ManifestComponent catalog entry wanted (Pos 1 1)

-- | Parse, and set every position to the one 'comp' uses.
parseText :: Text -> Either [Diagnostic] Manifest
parseText t = withoutPos <$> parseManifest "manifest.yaml" "/home/me" (BL.fromStrict (Text.encodeUtf8 t))

withoutPos :: Manifest -> Manifest
withoutPos m = m {manifestComponents = [c {compPos = Pos 1 1} | c <- manifestComponents m]}

addCatalog :: ManifestCatalog -> Manifest -> Manifest
addCatalog c m = m {manifestCatalogs = sortOn mcName (c : manifestCatalogs m)}

addComponent :: ManifestComponent -> Manifest -> Manifest
addComponent c m = m {manifestComponents = manifestComponents m <> [c]}

setComponent :: ManifestComponent -> Manifest -> Manifest
setComponent c m = m {manifestComponents = [if named c x then c else x | x <- manifestComponents m]}
  where
    named a b = (compCatalog a, compEntry a) == (compCatalog b, compEntry b)

dropEntry :: Text -> Manifest -> Manifest
dropEntry entry m = m {manifestComponents = filter ((/= entry) . compEntry) (manifestComponents m)}

-- | Replace this many lines, starting at this index, with others.
splice :: Int -> Int -> [Text] -> [Text] -> [Text]
splice start count new ls = take start ls <> new <> drop (start + count) ls

-- | The edit must give exactly these lines, and they must parse to this
-- manifest.
edits :: (Text -> Maybe Text) -> [Text] -> [Text] -> Manifest -> Expectation
edits edit input output expected = do
  let result = edit (Text.unlines input)
  fmap Text.lines result `shouldBe` Just output
  result `shouldBe` Just (Text.unlines output)
  fmap parseText result `shouldBe` Just (Right expected)

-- | Run 'editManifest' on a file with this text, and return its result and
-- the text afterwards. No other file may be left behind.
editFile :: Text -> (Manifest -> Manifest) -> (Text -> Maybe Text) -> IO (Either [Diagnostic] (), Text)
editFile old change edit = withScratchDir $ \dir -> do
  let path = dir </> "manifest.yaml"
  BS.writeFile path (Text.encodeUtf8 old)
  result <- editManifest path change edit
  listDirectory dir `shouldReturn` ["manifest.yaml"]
  new <- Text.decodeUtf8 <$> BS.readFile path
  pure (result, new)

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

  describe "renderManifestFile" $ do
    it "writes the forms the proposal shows" $
      Text.lines
        ( renderManifestFile
            ( Manifest
                [ ManifestCatalog "mine" (LocalPath "/srv/mine")
                , ManifestCatalog "staples" (GitUrl "https://example.com/staples" Nothing)
                , ManifestCatalog "team" (GitUrl "https://example.com/team" (Just "main"))
                ]
                [comp "staples" "tldr" Nothing, comp "team" "standup" (Just [ClaudeCode, Codex])]
            )
        )
        `shouldBe` [ "format: 1"
                   , "catalogs:"
                   , "  mine:"
                   , "    path: /srv/mine"
                   , "  staples: https://example.com/staples"
                   , "  team:"
                   , "    url: https://example.com/team"
                   , "    ref: main"
                   , "components:"
                   , "  - staples/tldr"
                   , "  - name: team/standup"
                   , "    tools: [claude-code, codex]"
                   ]
    it "writes emptyManifestText for an empty manifest" $ do
      emptyManifestText `shouldBe` "format: 1\ncatalogs: {}\ncomponents: []\n"
      renderManifestFile (Manifest [] []) `shouldBe` emptyManifestText
    describe "reads back as the same manifest" $ do
      let roundTrips m = parseText (renderManifestFile m) `shouldBe` Right m
          at loc = Manifest [ManifestCatalog "c" loc] []
      it "when empty" $ roundTrips (Manifest [] [])
      it "for the hand-written file" $ roundTrips handWrittenManifest
      it "for every tools form" $
        forM_ [Nothing, Just [], Just [Codex], Just [Cursor, ClaudeCode, Codex]] $ \wanted ->
          roundTrips (Manifest [ManifestCatalog "0-a" (LocalPath "/")] [comp "0-a" "1" wanted, comp "0-a" "null" Nothing])
      forM_
        [ "/srv/my catalog", "/a: b", "/a #b", "/a\"b\\c'd", "/tab\tnew\nline\r", "/caf\233/\26085\128512"
        , "/end:", "/ trailing ", "/\DEL\133\8232\65279", "/{a},[b]", "/~/x", "/%TAG"
        ] $ \p -> it ("for the path " <> show p) $ roundTrips (at (LocalPath p))
      forM_ ["main", "v1.0", "- x", "a: b", "a #b", "#1", "true", "1", "?", "@x", "feature/\233", "*a", "&a", "!t", "'q'", "|"] $ \ref ->
        it ("for the ref " <> show ref) $ roundTrips (at (GitUrl "https://example.com/c" (Just ref)))
      forM_ ["https://example.com/a#b", "https://me@example.com:80/a?b=c&d=%20", "file:///srv/a:", "https://[::1]/a"] $ \u ->
        it ("for the URL " <> show u) $ roundTrips (at (GitUrl u Nothing))

  describe "line edits" $ do
    it "start from a file that parses" $
      parseText (Text.unlines handWritten) `shouldBe` Right handWrittenManifest

    describe "appendManifestCatalog" $ do
      it "adds a catalog after the last one, indented like the others" $ do
        let c = ManifestCatalog "extra" (GitUrl "https://example.com/extra" (Just "dev"))
        edits
          (appendManifestCatalog c)
          handWritten
          (splice 23 0 ["   extra:", "       url: https://example.com/extra", "       ref: dev"] handWritten)
          (addCatalog c handWrittenManifest)
      it "gives up on catalogs in flow style" $ do
        let c = ManifestCatalog "b" (LocalPath "/b")
        appendManifestCatalog c "format: 1\ncatalogs: {a: {path: /a}}\ncomponents: []\n" `shouldBe` Nothing
        appendManifestCatalog c "format: 1\ncatalogs:\n  {a: {path: /a}}\ncomponents: []\n" `shouldBe` Nothing

    describe "appendManifestComponent" $ do
      it "adds a component after the last one, indented like the others" $ do
        let c = comp "staples" "review" Nothing
        edits (appendManifestComponent c) handWritten (splice 14 0 ["    - staples/review"] handWritten) (addComponent c handWrittenManifest)
      it "adds a component with tools" $ do
        let c = comp "staples" "review" (Just [ClaudeCode, Cursor])
        edits
          (appendManifestComponent c)
          handWritten
          (splice 14 0 ["    - name: staples/review", "      tools: [claude-code, cursor]"] handWritten)
          (addComponent c handWrittenManifest)
      it "follows a list that isn't indented" $ do
        let input = ["format: 1", "components:", "- a/x", "catalogs:", "  a: {path: /a}"]
            c = comp "a" "y" (Just [Codex])
        edits
          (appendManifestComponent c)
          input
          (splice 3 0 ["- name: a/y", "  tools: [codex]"] input)
          (Manifest [ManifestCatalog "a" (LocalPath "/a")] [comp "a" "x" Nothing, c])
      it "gives up on components in flow style" $ do
        appendManifestComponent (comp "a" "y" Nothing) "format: 1\ncatalogs: {a: {path: /a}}\ncomponents: [a/x]\n" `shouldBe` Nothing
        appendManifestComponent (comp "a" "y" Nothing) "format: 1\ncatalogs: {a: {path: /a}}\ncomponents:\n  [a/x]\n" `shouldBe` Nothing

    it "fill an empty manifest, and empty it again" $ do
      let c = ManifestCatalog "a" (LocalPath "/a")
          input = ["format: 1", "catalogs: {} # where", "components: [ ]  # what", "# end"]
          filled = ["format: 1", "catalogs: # where", "  a:", "    path: /a", "components:  # what", "  - a/x", "# end"]
      edits (\t -> appendManifestCatalog c t >>= appendManifestComponent (comp "a" "x" Nothing)) input filled (Manifest [c] [comp "a" "x" Nothing])
      edits (deleteManifestComponent "a" "x") filled (splice 4 2 ["components: []  # what"] filled) (Manifest [c] [])

    describe "replaceManifestComponent" $ do
      let replaces what c start count new =
            it what $
              edits (replaceManifestComponent c) handWritten (splice start count new handWritten) (setComponent c handWrittenManifest)
      replaces "changes only the tools line, keeping its comment" (comp "team" "code-reviewer" (Just [ClaudeCode, Codex])) 6 1
        ["    - tools: [claude-code, codex]  # not Codex yet"]
      replaces "turns a plain item into a block" (comp "staples" "tldr" (Just [Codex])) 4 1
        ["    - name: staples/tldr   # daily", "      tools: [codex]"]
      replaces "drops the tools, moving the dash to the name" (comp "team" "code-reviewer" Nothing) 6 3
        ["      # The team's.", "    - \"name\": 'team/code-reviewer'"]
      replaces "replaces tools written as a block list" (comp "mine" "notes" (Just [ClaudeCode])) 12 2
        ["      tools: [claude-code]"]
      replaces "drops tools written as a block list" (comp "mine" "notes" Nothing) 12 2 []
      replaces "rewrites an item in flow style, keeping its comment" (comp "team" "standup" (Just [Codex, Cursor])) 10 1
        ["    - name: team/standup # flow", "      tools: [codex, cursor]"]
      replaces "changes nothing when the tools are the same" (comp "staples" "tldr" Nothing) 0 0 []
      it "returns Nothing for a component that isn't listed" $
        replaceManifestComponent (comp "mine" "tldr" Nothing) (Text.unlines handWritten) `shouldBe` Nothing

    describe "deleteManifestComponent" $ do
      let deletes what catalog entry start count =
            it what $
              edits (deleteManifestComponent catalog entry) handWritten (splice start count [] handWritten) (dropEntry entry handWrittenManifest)
      deletes "removes a plain item, keeping the comment above it" "staples" "tldr" 4 1
      deletes "removes a block whose name isn't first" "team" "code-reviewer" 6 3
      deletes "removes an item in flow style" "team" "standup" 10 1
      deletes "removes the last item, keeping the comment below it" "mine" "notes" 11 3
      it "returns Nothing for a component that isn't listed" $
        deleteManifestComponent "mine" "tldr" (Text.unlines handWritten) `shouldBe` Nothing
      -- SPEC GAP: the proposal doesn't say what removing an entry listed
      -- twice does. Leaving a copy would keep the entry wanted, so all go.
      it "removes every copy of an entry listed twice" $ do
        let input = ["format: 1", "catalogs:", "  a: {path: /a}", "components:", "  - a/x", "  - a/y", "  - name: a/x"]
        edits (deleteManifestComponent "a" "x") input (splice 4 3 ["  - a/y"] input) (Manifest [ManifestCatalog "a" (LocalPath "/a")] [comp "a" "y" Nothing])

    it "keep CRLF line ends, and a missing newline at the end" $ do
      let crlf = Text.intercalate "\r\n"
          input = ["format: 1", "catalogs:", "  a: {path: /a}", "components:", "  - a/x"]
          result = appendManifestComponent (comp "a" "y" Nothing) (crlf input)
      result `shouldBe` Just (crlf (input <> ["  - a/y"]))
      fmap parseText result
        `shouldBe` Just (Right (Manifest [ManifestCatalog "a" (LocalPath "/a")] [comp "a" "x" Nothing, comp "a" "y" Nothing]))

  describe "editManifest" $ do
    let review = comp "staples" "review" Nothing
        text' = Text.unlines handWritten
    it "writes the line edit when it reads back as expected" $
      editFile text' (addComponent review) (appendManifestComponent review)
        `shouldReturn` (Right (), Text.unlines (splice 14 0 ["    - staples/review"] handWritten))
    it "rewrites the whole file when the line edit gives up" $ do
      let flow = "format: 1\ncatalogs: {staples: \"https://example.com/staples\"}\ncomponents: [staples/tldr] # mine\n"
          expected = Manifest [ManifestCatalog "staples" (GitUrl "https://example.com/staples" Nothing)] [comp "staples" "tldr" Nothing, review]
      appendManifestComponent review flow `shouldBe` Nothing
      (result, new) <- editFile flow (addComponent review) (appendManifestComponent review)
      result `shouldBe` Right ()
      new `shouldBe` renderManifestFile expected
      parseText new `shouldBe` Right expected
    it "rewrites the whole file when the line edit gives something else" $
      forM_ [const (Just "not: [yaml"), Just, deleteManifestComponent "staples" "tldr"] $ \edit -> do
        (result, new) <- editFile emptyManifestText (addCatalog (ManifestCatalog "a" (LocalPath "/a"))) edit
        result `shouldBe` Right ()
        new `shouldBe` renderManifestFile (Manifest [ManifestCatalog "a" (LocalPath "/a")] [])
    -- SPEC GAP: the next three cases aren't in the spec. Each leaves the
    -- file as it was.
    it "leaves the file alone when nothing changes" $
      editFile text' (dropEntry "ghost") (deleteManifestComponent "staples" "ghost") `shouldReturn` (Right (), text')
    it "refuses a change that makes the manifest invalid" $ do
      let ghost = comp "ghost" "x" Nothing
      (result, new) <- editFile text' (addComponent ghost) (appendManifestComponent ghost)
      either (map diagnosticPos) (const []) result `shouldBe` [Nothing]
      new `shouldBe` text'
    it "returns the problems in an invalid file" $ do
      (result, new) <- editFile "format: 2\n" id Just
      either (map diagnosticPos) (const []) result `shouldBe` [Just (Pos 1 9)]
      new `shouldBe` "format: 2\n"
    it "reports a missing file, and doesn't create it" $
      withScratchDir $ \dir -> do
        result <- editManifest (dir </> "manifest.yaml") (addComponent review) (appendManifestComponent review)
        either length (const 0) result `shouldBe` 1
        listDirectory dir `shouldReturn` []
    -- SPEC GAP: users keep config files in a dotfiles folder and link to
    -- them. The link stays, and the file it points to changes.
    it "writes through a symbolic link" $
      withScratchDir $ \dir -> do
        let link = dir </> "manifest.yaml"
        BS.writeFile (dir </> "real.yaml") (Text.encodeUtf8 text')
        createFileLink (dir </> "real.yaml") link
        editManifest link (dropEntry "tldr") (deleteManifestComponent "staples" "tldr") `shouldReturn` Right ()
        pathIsSymbolicLink link `shouldReturn` True
        BS.readFile (dir </> "real.yaml") `shouldReturn` Text.encodeUtf8 (Text.unlines (splice 4 1 [] handWritten))
