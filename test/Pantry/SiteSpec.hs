-- | Tests for @pantry site@, written blind from docs/cli.md ("pantry site")
-- and docs/design.md ("The browse page"). The exact markup is not
-- specified, so the tests look at the visible text (tags stripped,
-- entities decoded), at attribute values (@href@, @id@), and at the raw
-- page only for escaping and self-containment.
--
-- Fixtures for 'buildSite' are built at runtime in scratch directories.
module Pantry.SiteSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.ByteString.Lazy qualified as BL
import Data.Char (toLower)
import Data.Either (isLeft)
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Catalog (Catalog, parseCatalog)
import Pantry.Cli (versionString)
import Pantry.Site
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , doesFileExist
  , getPermissions
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  , setOwnerExecutable
  , setPermissions
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

-- ---------------------------------------------------------------------
-- Helpers

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-site"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

parseOrFail :: Text -> Catalog
parseOrFail yaml =
  case parseCatalog (BL.fromStrict (Encoding.encodeUtf8 yaml)) of
    Right c -> c
    Left problems -> error ("fixture catalog does not parse: " <> show problems)

-- | Remove @<name ...>...</name>@ blocks, case-insensitively.
removeBlocks :: String -> String -> String
removeBlocks name = go
  where
    go [] = []
    go s@(c : cs)
      | Just rest <- openTag s = ' ' : go (closeAfter rest)
      | otherwise = c : go cs
    openTag ('<' : rest)
      | map toLower (take (length name) rest) == name
      , (n : _) <- drop (length name) rest
      , n `elem` (" >/\t\n\r" :: String) =
          Just rest
    openTag _ = Nothing
    closeAfter [] = []
    closeAfter s@(_ : cs)
      | map toLower (take (length name + 2) s) == "</" <> name = drop 1 (dropWhile (/= '>') s)
      | otherwise = closeAfter cs

withoutScripts :: Text -> Text
withoutScripts = Text.pack . removeBlocks "style" . removeBlocks "script" . Text.unpack

decodeEntities :: Text -> Text
decodeEntities =
  Text.replace "&amp;" "&"
    . Text.replace "&#x27;" "'"
    . Text.replace "&#39;" "'"
    . Text.replace "&quot;" "\""
    . Text.replace "&gt;" ">"
    . Text.replace "&lt;" "<"

stripTags :: String -> String
stripTags [] = []
stripTags ('<' : rest) = ' ' : stripTags (drop 1 (dropWhile (/= '>') rest))
stripTags (c : cs) = c : stripTags cs

-- | Visible text: scripts and styles dropped, tags replaced by a space,
-- entities decoded, whitespace collapsed.
visibleText :: Text -> Text
visibleText =
  normalize . decodeEntities . Text.pack . stripTags . Text.unpack . withoutScripts

normalize :: Text -> Text
normalize = Text.unwords . Text.words

-- | Whether the visible text holds this text (whitespace-normalized).
shows' :: Text -> Text -> Bool
shows' html needle = normalize needle `Text.isInfixOf` visibleText html

-- | Values of an attribute, in document order, with entities decoded.
attrValues :: Text -> Text -> [Text]
attrValues attr html = concatMap (\q -> values q) ['"', '\'']
  where
    clean = withoutScripts html
    values q =
      [ decodeEntities (Text.takeWhile (/= q) piece)
      | piece <- drop 1 (Text.splitOn (" " <> attr <> "=" <> Text.singleton q) clean)
      ]

hrefs, ids :: Text -> [Text]
hrefs = attrValues "href"
ids = attrValues "id"

-- | Every @http://@ or @https://@ string in the raw page.
urlsIn :: Text -> [Text]
urlsIn html =
  [ scheme <> Text.takeWhile (not . (`elem` ("\"'<> \n\t\r)" :: String))) piece
  | scheme <- ["https://", "http://"]
  , piece <- drop 1 (Text.splitOn scheme html)
  ]

-- ---------------------------------------------------------------------
-- Fixtures

commitA :: Text
commitA = "37a77f767cd0a409a746e00bff005f6a9166d218"

repoUrl :: Text
repoUrl = "https://github.com/acme/cat"

-- | A catalog with all kinds of entries. Categories in catalog order:
-- workflow, unused-cat (no entries), explanation. Entries are listed out
-- of name order.
richYaml :: Maybe Text -> Text
richYaml name =
  Text.unlines $
    ["format: 1"]
      <> maybe [] (\n -> ["name: " <> n]) name
      <> [ "categories:"
         , "  workflow: Meaning of the workflow section."
         , "  unused-cat: Meaning of the unused section."
         , "  explanation: Meaning of the explanation section."
         , "components:"
         , "  - name: zeta"
         , "    type: skill"
         , "    category: workflow"
         , "    tags: [tagone-zz, tagtwo-zz]"
         , "    path: components/zeta"
         , "    status: needs-work"
         , "    works_with: [claude-code, codex]"
         , "    invocation: manual"
         , "    description: Unique description zeta."
         , "    use_when: [Use when zeta is needed.]"
         , "    requires: [alpha, plan-one]"
         , "    includes:"
         , "      - {type: hook, name: zeta-hook}"
         , "      - {type: script, name: run.sh}"
         , "    caveats: Zeta caveat text."
         , "    source:"
         , "      license: Apache-2.0"
         , "      repo: https://example.org/upstream"
         , "      path: skills/zeta-up"
         , "      commit: " <> commitA
         , "      name: upstream-zeta-name"
         , "      note: Note about zeta rework."
         , "  - name: alpha"
         , "    type: cli"
         , "    category: workflow"
         , "    path: components/alpha"
         , "    status: ready"
         , "    works_with: [cursor]"
         , "    invocation: auto"
         , "    description: Caf\233 \9731 \26085\26412\35486 for alpha."
         , "  - name: ref-one"
         , "    type: agent"
         , "    category: explanation"
         , "    status: ready"
         , "    works_with: [codex]"
         , "    invocation: auto"
         , "    description: A referenced entry."
         , "    source:"
         , "      license: MIT"
         , "      repo: https://example.com/up"
         , "      path: up/ref-one"
         , "      commit: " <> commitA
         , "  - name: plan-one"
         , "    type: hook"
         , "    category: explanation"
         , "    works_with: []"
         , "    invocation: manual"
         , "    description: A planned entry."
         ]

rich :: Catalog
rich = parseOrFail (richYaml (Just "mycat"))

render :: SiteOptions -> Text
render opts = renderSite opts "mycat" rich

withRepo :: SiteOptions
withRepo = defaultSiteOptions {siteRepoUrl = Just repoUrl}

payload :: Int -> Text
payload n = "<script>alert(" <> Text.pack (show n) <> ")</script> & \"q\" it's"

-- | YAML single-quoted form of a value.
quoted :: Text -> Text
quoted t = "'" <> Text.replace "'" "''" t <> "'"

evil :: Catalog
evil =
  parseOrFail $
    Text.unlines
      [ "format: 1"
      , "categories:"
      , "  workflow: Meaning."
      , "components:"
      , "  - name: evil"
      , "    type: cli"
      , "    category: workflow"
      , "    tags: [" <> quoted (payload 3) <> "]"
      , "    path: components/evil"
      , "    status: needs-work"
      , "    works_with: [codex]"
      , "    invocation: manual"
      , "    description: " <> quoted (payload 1)
      , "    caveats: " <> quoted (payload 2)
      , "    source:"
      , "      license: MIT"
      , "      repo: https://example.com/up"
      , "      path: up/evil"
      , "      commit: " <> commitA
      , "      note: " <> quoted (payload 4)
      ]

-- | 'richYaml' with more entries appended to its components.
richWith :: [Text] -> Catalog
richWith extra = parseOrFail (richYaml (Just "mycat") <> Text.unlines extra)

-- | A referenced entry in the workflow category with this status and
-- these extra lines.
statusEntry :: Text -> Text -> [Text] -> [Text]
statusEntry name status extra =
  [ "  - name: " <> name
  , "    type: agent"
  , "    category: workflow"
  , "    status: " <> status
  , "    works_with: [codex]"
  , "    invocation: auto"
  , "    description: Entry " <> name <> "."
  ]
    <> extra
    <> [ "    source:"
       , "      license: MIT"
       , "      repo: https://example.com/up"
       , "      path: up/" <> name
       , "      commit: " <> commitA
       ]

-- | One hidden entry and one retired entry, neither of which the site shows.
unlistedEntries :: [Text]
unlistedEntries =
  statusEntry "hid-one" "ready" ["    hidden: true"]
    <> statusEntry "ret-one" "retired" ["    replaced_by: alpha"]

-- | One entry of each new status the site shows.
newStatusEntries :: [Text]
newStatusEntries =
  statusEntry "exp-one" "experimental" []
    <> statusEntry "brk-one" "broken" ["    caveats: Fails on start."]
    <> statusEntry "dep-one" "deprecated" ["    replaced_by: alpha"]

emptyCatalog :: Catalog
emptyCatalog =
  parseOrFail "format: 1\ncategories:\n  workflow: Meaning of the workflow section.\ncomponents: []\n"

-- | A catalog directory for 'buildSite': files for the stored entries of
-- 'richYaml'. The directory is named @dirName@ inside the scratch folder.
makeCatalogDir :: FilePath -> FilePath -> Maybe Text -> IO FilePath
makeCatalogDir scratch dirName name = do
  let dir = scratch </> dirName
  createDirectoryIfMissing True (dir </> "components" </> "zeta")
  createDirectoryIfMissing True (dir </> "components" </> "alpha" </> "bin")
  writeUtf8 (dir </> "catalog.yaml") (richYaml name)
  writeUtf8 (dir </> "components" </> "zeta" </> "LICENSE") "MIT License\n"
  writeUtf8 (dir </> "components" </> "zeta" </> "SKILL.md") "---\nname: zeta\ndescription: d\n---\nBody\n"
  writeUtf8 (dir </> "components" </> "alpha" </> "LICENSE") "MIT License\n"
  -- A stored cli needs an executable bin/NAME.
  let program = dir </> "components" </> "alpha" </> "bin" </> "alpha"
  writeUtf8 program "#!/bin/sh\n"
  getPermissions program >>= setPermissions program . setOwnerExecutable True
  pure dir

readUtf8 :: FilePath -> IO Text
readUtf8 path = Encoding.decodeUtf8 <$> ByteString.readFile path

-- ---------------------------------------------------------------------

spec :: Spec
spec = describe "site" $ do
  describe "renderSite: header" $ do
    it "shows the name passed in when the catalog has no name" $ do
      let html = renderSite defaultSiteOptions "fallback-dir" (parseOrFail (richYaml Nothing))
      html `shouldSatisfy` (`shows'` "fallback-dir")

    it "shows the catalog's own name" $
      render defaultSiteOptions `shouldSatisfy` (`shows'` "mycat")

    it "shows the number of entries" $
      -- SPEC GAP: the wording of the count is not specified; this
      -- assumes the number is followed by "entr" ("4 entries").
      render defaultSiteOptions `shouldSatisfy` (`shows'` "4 entr")

    it "shows zero entries for an empty catalog, and no category meaning" $ do
      let html = renderSite defaultSiteOptions "mycat" emptyCatalog
      html `shouldSatisfy` (`shows'` "0 entr")
      -- SPEC GAP: assumes a filter control never prints category meanings.
      html `shouldNotSatisfy` (`shows'` "Meaning of the workflow section.")

    it "shows the follow command only with a repo URL" $ do
      render withRepo `shouldSatisfy` (`shows'` ("pantry catalog add " <> repoUrl))
      render defaultSiteOptions `shouldSatisfy` (not . shows' "pantry catalog add")

  describe "renderSite: entries" $ do
    it "shows every entry's name, with an element id equal to the name" $
      forM_ ["zeta", "alpha", "ref-one", "plan-one"] $ \n -> do
        render defaultSiteOptions `shouldSatisfy` (`shows'` n)
        length (filter (== n) (ids (render defaultSiteOptions))) `shouldBe` 1

    it "shows the install command for stored and referenced entries" $ do
      let html = render defaultSiteOptions
      html `shouldSatisfy` (`shows'` "pantry install mycat/zeta")
      html `shouldSatisfy` (`shows'` "pantry install mycat/alpha")
      html `shouldSatisfy` (`shows'` "pantry install mycat/ref-one")

    it "shows a planned entry as not installable, with no install command" $ do
      let html = render defaultSiteOptions
      html `shouldSatisfy` (`shows'` "planned: not installable yet")
      html `shouldNotSatisfy` (`shows'` "pantry install mycat/plan-one")

    it "uses the name passed in for install commands" $ do
      let html = renderSite defaultSiteOptions "other-name" (parseOrFail (richYaml Nothing))
      html `shouldSatisfy` (`shows'` "pantry install other-name/alpha")

    it "shows type, status, tools, and invocation" $ do
      -- SPEC GAP: labels are not specified; only the values are checked,
      -- and they may also appear in filter controls.
      let html = render defaultSiteOptions
      forM_ ["skill", "cli", "agent", "hook", "ready", "needs-work", "claude-code", "codex", "cursor", "manual", "auto"] $ \w ->
        html `shouldSatisfy` (`shows'` w)

    it "shows description, use_when, tags, and caveats" $ do
      let html = render defaultSiteOptions
      forM_
        [ "Unique description zeta."
        , "Use when zeta is needed."
        , "tagone-zz"
        , "tagtwo-zz"
        , "Zeta caveat text."
        ]
        $ \w -> html `shouldSatisfy` (`shows'` w)

    it "keeps non-ASCII text" $
      render defaultSiteOptions `shouldSatisfy` (`shows'` "Caf\233 \9731 \26085\26412\35486 for alpha.")

    it "shows includes as TYPE NAME" $ do
      let html = render defaultSiteOptions
      html `shouldSatisfy` (`shows'` "hook zeta-hook")
      html `shouldSatisfy` (`shows'` "script run.sh")

    it "shows license, upstream name, and note" $ do
      let html = render defaultSiteOptions
      forM_ ["Apache-2.0", "upstream-zeta-name", "Note about zeta rework."] $ \w ->
        html `shouldSatisfy` (`shows'` w)

    it "renders requires as links to the other entries' anchors" $ do
      let links = hrefs (render defaultSiteOptions)
      links `shouldSatisfy` elem "#alpha"
      links `shouldSatisfy` elem "#plan-one"

  describe "renderSite: statuses and unlisted entries" $ do
    let classes = attrValues "class"
        hasRule status html = (".status-" <> status <> " .stamp{color:") `Text.isInfixOf` html

    it "leaves out hidden and retired entries, and doesn't count them" $ do
      let html = renderSite defaultSiteOptions "mycat" (richWith unlistedEntries)
      forM_ ["hid-one", "ret-one"] $ \n -> do
        html `shouldNotSatisfy` (`shows'` n)
        ids html `shouldSatisfy` notElem n
      html `shouldSatisfy` (`shows'` "4 entries")

    it "leaves the retired status out of the status filter" $ do
      let html = renderSite defaultSiteOptions "mycat" (richWith unlistedEntries)
      attrValues "value" html `shouldSatisfy` notElem "retired"
      classes html `shouldSatisfy` notElem "entry status-retired"

    it "renders a catalog with unlisted entries as if they weren't there" $
      renderSite defaultSiteOptions "mycat" (richWith unlistedEntries) `shouldBe` render defaultSiteOptions

    it "shows a requires naming a hidden entry as text, without a link" $ do
      let extra = statusEntry "needs-hidden" "ready" ["    requires: [hid-one]"] <> statusEntry "hid-one" "ready" ["    hidden: true"]
          html = renderSite defaultSiteOptions "mycat" (richWith extra)
      html `shouldSatisfy` (`shows'` "hid-one")
      hrefs html `shouldSatisfy` notElem "#hid-one"
      ids html `shouldSatisfy` notElem "hid-one"

    it "stamps each shown new status, counts it, and offers it in the filter" $ do
      let html = renderSite defaultSiteOptions "mycat" (richWith newStatusEntries)
      html `shouldSatisfy` (`shows'` "7 entries")
      forM_ ["experimental", "broken", "deprecated"] $ \st -> do
        classes html `shouldSatisfy` elem ("entry status-" <> st)
        attrValues "value" html `shouldSatisfy` elem st
        html `shouldSatisfy` hasRule st

    it "has a stamp rule for every new status" $
      forM_ ["experimental", "broken", "deprecated", "retired"] $ \st ->
        render defaultSiteOptions `shouldSatisfy` hasRule st

  describe "renderSite: categories" $ do
    it "has sections only for categories with entries, with their meanings" $ do
      let html = render defaultSiteOptions
      html `shouldSatisfy` (`shows'` "Meaning of the workflow section.")
      html `shouldSatisfy` (`shows'` "Meaning of the explanation section.")
      -- SPEC GAP: assumes a filter control never prints category meanings.
      html `shouldNotSatisfy` (`shows'` "Meaning of the unused section.")

    it "orders sections as the catalog does, not alphabetically" $ do
      let text = visibleText (render defaultSiteOptions)
          at needle = Text.length (fst (Text.breakOn needle text))
      at "Meaning of the workflow section." `shouldSatisfy` (< at "Meaning of the explanation section.")

    it "sorts entries by name within a category, sections in catalog order" $ do
      let names = ["zeta", "alpha", "ref-one", "plan-one"]
          entryIds = filter (`elem` names) (ids (render defaultSiteOptions))
      -- SPEC GAP: assumes anchors appear in document order, one per entry.
      entryIds `shouldBe` ["alpha", "zeta", "plan-one", "ref-one"]

  describe "renderSite: links" $ do
    it "links a stored entry to URL/tree/main/PATH by default ref" $ do
      hrefs (render withRepo) `shouldSatisfy` elem (repoUrl <> "/tree/main/components/zeta")
      hrefs (render withRepo) `shouldSatisfy` elem (repoUrl <> "/tree/main/components/alpha")

    it "uses a custom ref in stored links" $ do
      let links = hrefs (render withRepo {siteRef = "v1.2"})
      links `shouldSatisfy` elem (repoUrl <> "/tree/v1.2/components/zeta")
      links `shouldSatisfy` notElem (repoUrl <> "/tree/main/components/zeta")

    it "says PATH in this catalog, with no file link, without a repo URL" $ do
      let html = render defaultSiteOptions
      html `shouldSatisfy` (`shows'` "components/zeta in this catalog")
      html `shouldSatisfy` (`shows'` "components/alpha in this catalog")
      filter ("components/" `Text.isInfixOf`) (hrefs html) `shouldBe` []
      filter ("/tree/main/" `Text.isInfixOf`) (hrefs html) `shouldBe` []

    it "does not say 'in this catalog' with a repo URL" $
      render withRepo `shouldNotSatisfy` (`shows'` "in this catalog")

    it "links a source to REPO/tree/COMMIT/PATH, with or without a repo URL" $
      forM_ [defaultSiteOptions, withRepo] $ \opts -> do
        let links = hrefs (render opts)
        links `shouldSatisfy` elem ("https://example.com/up/tree/" <> commitA <> "/up/ref-one")
        links `shouldSatisfy` elem ("https://example.org/upstream/tree/" <> commitA <> "/skills/zeta-up")

    it "shows a source as 'REPO PATH at COMMIT7'" $ do
      let html = render defaultSiteOptions
      html `shouldSatisfy` (`shows'` "https://example.com/up up/ref-one at 37a77f7")
      html `shouldSatisfy` (`shows'` "https://example.org/upstream skills/zeta-up at 37a77f7")
      -- Only the first 7 characters.
      html `shouldNotSatisfy` (`shows'` "37a77f76")

  describe "renderSite: source.repo schemes" $ do
    let withRepoUrl scheme commit =
          parseOrFail $
            Text.unlines $
              [ "format: 1"
              , "categories:"
              , "  workflow: Meaning."
              , "components:"
              , "  - name: up-one"
              , "    type: agent"
              , "    category: workflow"
              ]
                <> ["    status: ready" | commit]
                <> [ "    works_with: [codex]"
              , "    invocation: auto"
              , "    description: Referenced."
              , "    source:"
              , "      license: MIT"
              , "      repo: " <> scheme <> "host.example/team/repo"
              , "      path: up/one"
              ]
                <> ["      commit: " <> commitA | commit]
        page' scheme commit = renderSite defaultSiteOptions "c" (withRepoUrl scheme commit)

    it "links an http repository" $
      hrefs (page' "http://" True)
        `shouldSatisfy` elem ("http://host.example/team/repo/tree/" <> commitA <> "/up/one")

    it "links an https repository" $
      hrefs (page' "https://" True)
        `shouldSatisfy` elem ("https://host.example/team/repo/tree/" <> commitA <> "/up/one")

    forM_ ["git://", "ssh://"] $ \scheme ->
      it ("shows a " <> Text.unpack scheme <> " repository with a commit as text, without a link") $ do
        let html = page' scheme True
        html `shouldSatisfy` (`shows'` (scheme <> "host.example/team/repo up/one at 37a77f7"))
        filter ("host.example" `Text.isInfixOf`) (hrefs html) `shouldBe` []
        html `shouldNotSatisfy` Text.isInfixOf (scheme <> "host.example/team/repo/tree")

    it "shows an https repository without a commit as text, without a link" $ do
      -- A source without a commit is planned: no commit to link to.
      let html = page' "https://" False
      filter ("host.example" `Text.isInfixOf`) (hrefs html) `shouldBe` []
      html `shouldSatisfy` (`shows'` "https://host.example/team/repo")

  describe "renderSite: escaping" $ do
    let html = renderSite defaultSiteOptions "mycat" evil
    it "does not emit raw markup from description, caveats, tags, or note" $
      forM_ [1 .. 4] $ \n -> do
        html `shouldSatisfy` (not . Text.isInfixOf (payload n))
        html `shouldSatisfy` (not . Text.isInfixOf ("<script>alert(" <> Text.pack (show n) <> ")"))

    it "shows the original text of those values" $
      forM_ [1 .. 4] $ \n -> html `shouldSatisfy` (`shows'` payload n)

  describe "renderSite: self-contained and deterministic" $ do
    let pages = [render defaultSiteOptions, render withRepo, render withRepo {siteRef = "v1"}]
    it "loads nothing from the network" $
      forM_ pages $ \html -> do
        html `shouldSatisfy` (not . Text.isInfixOf "<link")
        html `shouldSatisfy` (not . Text.isInfixOf "src=\"http")
        html `shouldSatisfy` (not . Text.isInfixOf "src='http")
        html `shouldSatisfy` (not . Text.isInfixOf "src=\"//")
        html `shouldSatisfy` (not . Text.isInfixOf "@import")
        html `shouldSatisfy` (not . Text.isInfixOf "url(http")
        filter ("//" `Text.isPrefixOf`) (hrefs html) `shouldBe` []

    it "mentions no URL besides the catalog and source links" $
      forM_ pages $ \html -> do
        let allowed = [repoUrl, "https://example.com/up", "https://example.org/upstream"]
            stray = [u | u <- urlsIn html, not (any (`Text.isPrefixOf` u) allowed)]
        stray `shouldBe` []

    it "renders the same text twice" $
      forM_ [defaultSiteOptions, withRepo] $ \opts -> render opts `shouldBe` render opts
    it "renders equal inputs to equal pages" $
      render withRepo `shouldBe` renderSite withRepo "mycat" (parseOrFail (richYaml (Just "mycat")))

    it "names the Pantry version in the footer" $
      render defaultSiteOptions `shouldSatisfy` (`shows'` Text.pack versionString)

    it "has filters that need JavaScript and are hidden without it" $ do
      -- SPEC GAP: the markup is unspecified. This only checks that the
      -- page has some script and some way to hide content without it.
      let html = render defaultSiteOptions
      html `shouldSatisfy` Text.isInfixOf "<script"
      html `shouldSatisfy` (\h -> "<noscript" `Text.isInfixOf` h || "hidden" `Text.isInfixOf` h)

  describe "buildSite" $ do
    it "writes OUT/index.html, creates OUT, and returns the path" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "mycat-dir" (Just "mycat")
        let out = scratch </> "out"
        result <- buildSite defaultSiteOptions dir out
        result `shouldBe` Right (out </> "index.html")
        doesFileExist (out </> "index.html") `shouldReturn` True
        html <- readUtf8 (out </> "index.html")
        forM_ ["zeta", "alpha", "ref-one", "plan-one"] $ \n ->
          html `shouldSatisfy` (`shows'` n)
        html `shouldSatisfy` (`shows'` "Caf\233 \9731 \26085\26412\35486 for alpha.")

    it "uses the catalog's name when it sets one" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "some-dir" (Just "mycat")
        let out = scratch </> "out"
        _ <- buildSite defaultSiteOptions dir out
        html <- readUtf8 (out </> "index.html")
        html `shouldSatisfy` (`shows'` "pantry install mycat/alpha")

    it "uses the directory's name when the catalog sets none" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "some-dir" Nothing
        let out = scratch </> "out"
        _ <- buildSite defaultSiteOptions dir out
        html <- readUtf8 (out </> "index.html")
        html `shouldSatisfy` (`shows'` "pantry install some-dir/alpha")

    it "passes the options to the page" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "mycat-dir" (Just "mycat")
        let out = scratch </> "out"
        _ <- buildSite withRepo {siteRef = "v2"} dir out
        html <- readUtf8 (out </> "index.html")
        hrefs html `shouldSatisfy` elem (repoUrl <> "/tree/v2/components/zeta")

    it "leaves other files in OUT alone and leaves no temporary file" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "mycat-dir" (Just "mycat")
        let out = scratch </> "out"
        createDirectoryIfMissing True (out </> "sub")
        writeUtf8 (out </> "other.txt") "keep me"
        writeUtf8 (out </> "sub" </> "x.txt") "keep me too"
        Right _ <- buildSite defaultSiteOptions dir out
        readUtf8 (out </> "other.txt") `shouldReturn` "keep me"
        readUtf8 (out </> "sub" </> "x.txt") `shouldReturn` "keep me too"
        -- SPEC GAP: the temporary file is assumed to be removed afterwards.
        sort <$> listDirectory out `shouldReturn` ["index.html", "other.txt", "sub"]

    it "overwrites an existing index.html" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "mycat-dir" (Just "mycat")
        let out = scratch </> "out"
        createDirectoryIfMissing True out
        writeUtf8 (out </> "index.html") "old page"
        Right _ <- buildSite defaultSiteOptions dir out
        html <- readUtf8 (out </> "index.html")
        html `shouldSatisfy` (not . Text.isInfixOf "old page")
        html `shouldSatisfy` (`shows'` "zeta")

    it "gives identical bytes when run twice" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "mycat-dir" (Just "mycat")
        Right p1 <- buildSite withRepo dir (scratch </> "out1")
        Right p2 <- buildSite withRepo dir (scratch </> "out2")
        Right p3 <- buildSite withRepo dir (scratch </> "out1")
        b1 <- ByteString.readFile p1
        b2 <- ByteString.readFile p2
        b3 <- ByteString.readFile p3
        b2 `shouldBe` b1
        b3 `shouldBe` b1

    it "returns the problems and writes nothing for an invalid catalog" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "mycat-dir" (Just "mycat")
        -- A stored entry without its LICENSE is a problem.
        removeFile (dir </> "components" </> "alpha" </> "LICENSE")
        let out = scratch </> "out"
        result <- buildSite defaultSiteOptions dir out
        result `shouldSatisfy` either (not . null) (const False)
        doesDirectoryExist out `shouldReturn` False

    it "keeps an existing index.html when the catalog is invalid" $
      withScratch $ \scratch -> do
        dir <- makeCatalogDir scratch "mycat-dir" (Just "mycat")
        removeFile (dir </> "components" </> "zeta" </> "SKILL.md")
        let out = scratch </> "out"
        createDirectoryIfMissing True out
        writeUtf8 (out </> "index.html") "old page"
        result <- buildSite defaultSiteOptions dir out
        result `shouldSatisfy` isLeft
        readUtf8 (out </> "index.html") `shouldReturn` "old page"
        listDirectory out `shouldReturn` ["index.html"]

    it "returns a problem and writes nothing when catalog.yaml is missing" $
      withScratch $ \scratch -> do
        let dir = scratch </> "empty-dir"
            out = scratch </> "out"
        createDirectory dir
        result <- buildSite defaultSiteOptions dir out
        result `shouldSatisfy` either (not . null) (const False)
        doesDirectoryExist out `shouldReturn` False

    it "returns the problems for a malformed catalog.yaml" $
      withScratch $ \scratch -> do
        let dir = scratch </> "bad-dir"
            out = scratch </> "out"
        createDirectory dir
        writeUtf8 (dir </> "catalog.yaml") "format: 1\ncateogry: oops\n"
        result <- buildSite defaultSiteOptions dir out
        result `shouldSatisfy` either (not . null) (const False)
        doesDirectoryExist out `shouldReturn` False
