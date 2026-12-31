-- | The browse page for a catalog: @pantry site@. See docs/cli.md.
module Pantry.Site
  ( SiteOptions (..)
  , defaultSiteOptions
  , renderSite
  , buildSite
  ) where

import Control.Monad (forM_, unless)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Text.Lazy qualified as TL
import Data.Version (showVersion)
import Lucid
import Lucid.Base (makeAttributes)
import Pantry.Catalog
import Pantry.Diagnostic (Diagnostic, errorsOnly)
import Pantry.Entries (isListed, toolText, typeText)
import Pantry.Validate (validateDir)
import Paths_pantry (version)
import System.Directory (canonicalizePath, createDirectoryIfMissing, renameFile)
import System.FilePath (takeFileName, (</>))

-- | The options of @pantry site@, other than the directories.
data SiteOptions = SiteOptions
  { siteRepoUrl :: Maybe Text
  -- ^ @--repo-url@.
  , siteRef :: Text
  -- ^ @--ref@.
  }
  deriving stock (Eq, Show)

-- | No repository URL, and ref @main@.
defaultSiteOptions :: SiteOptions
defaultSiteOptions = SiteOptions Nothing "main"

-- | The whole @index.html@ for a valid catalog. The name is the one the
-- page shows and uses in install commands: the catalog's @name@, or the
-- directory's name when it sets none.
renderSite :: SiteOptions -> Text -> Catalog -> Text
renderSite opts name cat = TL.toStrict (renderText (page opts name cat))

-- | Check the catalog in the first directory and write @index.html@ into
-- the second, creating it when missing. 'Left' holds the catalog's
-- errors, and nothing is written. Warnings don't stop it. 'Right' holds the path written.
buildSite :: SiteOptions -> FilePath -> FilePath -> IO (Either [Diagnostic] FilePath)
buildSite opts dir out = do
  problems <- errorsOnly <$> validateDir dir
  if not (null problems)
    then pure (Left problems)
    else do
      bytes <- BL.fromStrict <$> BS.readFile (dir </> "catalog.yaml")
      case parseCatalog bytes of
        -- validateDir passed, so this doesn't happen.
        Left _ -> pure (Left [])
        Right cat -> do
          dirName <- takeFileName <$> canonicalizePath dir
          let name = maybe (Text.pack dirName) locValue (catalogName cat)
              file = out </> "index.html"
              tmp = file <> ".tmp"
          createDirectoryIfMissing True out
          BS.writeFile tmp (Text.encodeUtf8 (renderSite opts name cat))
          renameFile tmp file
          pure (Right file)

page :: SiteOptions -> Text -> Catalog -> Html ()
page opts name cat = doctypehtml_ $ do
  head_ $ do
    meta_ [charset_ "utf-8"]
    meta_ [name_ "viewport", content_ "width=device-width, initial-scale=1"]
    meta_ [name_ "color-scheme", content_ "light dark"]
    title_ (toHtml (name <> " · Pantry catalog"))
    style_ css
  body_ $ do
    a_ [class_ "skip", href_ "#shelves"] "Skip to the entries"
    header_ [class_ "masthead"] $ do
      p_ [class_ "kicker"] "Pantry catalog"
      h1_ (toHtml name)
      p_ [class_ "count"] (toHtml (countText (length comps)))
      forM_ (siteRepoUrl opts) $ \url -> do
        p_ [class_ "follow-label"] "Follow this catalog"
        pre_ [class_ "command"] (code_ (toHtml ("pantry catalog add " <> url)))
    form_ [class_ "filters", id_ "filters", hidden_ "", role_ "search", onsubmit_ "return false"] $ do
      filterSelect "type" "Type" (uniq (map (typeText . componentType) comps))
      filterSelect "tool" "Tool" (uniq (concatMap (map toolText . componentWorksWith) comps))
      filterSelect "category" "Category" [locValue (categoryName c) | c <- shelves]
      filterSelect "status" "Status" (uniq (map statusText comps))
      div_ [class_ "field search"] $ do
        label_ [for_ "filter-text"] "Search"
        input_ [type_ "search", id_ "filter-text", placeholder_ "name, description, tag"]
    p_ [class_ "empty", id_ "empty", hidden_ "", role_ "status"] "No entries match these filters."
    main_ [id_ "shelves"] $
      forM_ shelves $ \c -> do
        let entries = sortOn (locValue . componentName) [e | e <- comps, locValue (componentCategory e) == locValue (categoryName c)]
            cid = "category-" <> locValue (categoryName c)
        section_ [class_ "shelf", data_ "category" (locValue (categoryName c)), makeAttributes "aria-labelledby" cid] $ do
          div_ [class_ "shelf-head"] $ do
            h2_ [id_ cid] (toHtml (locValue (categoryName c)))
            p_ (toHtml (categoryMeaning c))
          ul_ [class_ "jars"] $ forM_ entries (li_ . entryCard opts name shownNames)
    footer_ [class_ "colophon"] $
      p_ (toHtml ("Built with Pantry " <> Text.pack (showVersion version) <> "."))
    script_ js
  where
    -- Hidden and retired entries are left out, and so are their count
    -- and filter options.
    comps = filter isListed (catalogComponents cat)
    shownNames = map (locValue . componentName) comps
    shelves = [c | c <- catalogCategories cat, any ((== locValue (categoryName c)) . locValue . componentCategory) comps]
    countText 1 = "1 entry"
    countText n = Text.pack (show n) <> " entries"
    uniq = go []
      where
        go _ [] = []
        go seen (x : rest) = if x `elem` seen then go seen rest else x : go (x : seen) rest
    filterSelect :: Text -> Text -> [Text] -> Html ()
    filterSelect key labelText values =
      div_ [class_ "field"] $ do
        label_ [for_ ("filter-" <> key)] (toHtml labelText)
        select_ [id_ ("filter-" <> key), data_ "key" key] $ do
          option_ [value_ ""] "All"
          forM_ values $ \v -> option_ [value_ v] (toHtml v)

-- | One entry. The names are those of the entries on the page: a
-- @requires@ naming another entry links to it only when it's shown.
entryCard :: SiteOptions -> Text -> [Text] -> Component -> Html ()
entryCard opts catName shownNames c =
  article_
    [ class_ ("entry status-" <> statusText c)
    , id_ name
    , data_ "type" (typeText (componentType c))
    , data_ "tool" (Text.unwords (map toolText (componentWorksWith c)))
    , data_ "category" (locValue (componentCategory c))
    , data_ "status" (statusText c)
    , data_ "text" (Text.toLower (Text.unwords ([name, componentDescription c] <> componentTags c <> componentUseWhen c)))
    ]
    $ do
      div_ [class_ "label"] $ do
        h3_ (a_ [href_ ("#" <> name), class_ "anchor"] (toHtml name))
        span_ [class_ "stamp"] (toHtml (statusText c))
      p_ [class_ "meta"] $ do
        span_ (toHtml (typeText (componentType c)))
        span_ [class_ "sep", makeAttributes "aria-hidden" "true"] "·"
        span_ (toHtml (case componentWorksWith c of [] -> "no tools yet" :: Text; ts -> Text.intercalate ", " (map toolText ts)))
        span_ [class_ "sep", makeAttributes "aria-hidden" "true"] "·"
        span_ (toHtml (case componentInvocation c of Manual -> "manual" :: Text; Auto -> "auto"))
      p_ [class_ "description"] (toHtml (componentDescription c))
      dl_ [class_ "details"] $ do
        unless (null (componentUseWhen c)) $
          row "Use when" (ul_ (forM_ (componentUseWhen c) (li_ . toHtml)))
        unless (null (componentTags c)) $
          row "Tags" (ul_ [class_ "tags"] (forM_ (componentTags c) (li_ . toHtml)))
        unless (null (componentRequires c)) $
          row "Requires" (ul_ [class_ "inline"] (forM_ (componentRequires c) (li_ . requiredEntry . locValue)))
        unless (null (componentIncludes c)) $
          row "Includes" (ul_ [class_ "inline"] (forM_ (componentIncludes c) (\i -> li_ (toHtml (includeText i <> " " <> locValue (includeName i))))))
        forM_ (componentCaveats c) (row "Caveats" . toHtml)
        case componentAvailability c of
          Stored {storedPath = p} ->
            row "Stored" $ case siteRepoUrl opts of
              Just url ->
                let href = Text.dropWhileEnd (== '/') url <> "/tree/" <> siteRef opts <> "/" <> Text.pack (locValue p)
                 in a_ [href_ href] (toHtml (Text.pack (locValue p)))
              Nothing -> toHtml (Text.pack (locValue p) <> " in this catalog")
          _ -> pure ()
        forM_ (componentSource c) $ \s -> do
          let commit = case componentAvailability c of
                Stored {storedBase = b} -> commitHashText <$> b
                Referenced {referencedCommit = h} -> Just (commitHashText h)
                Planned -> Nothing
              repo = Text.dropWhileEnd (== '/') (sourceRepo s)
              shown = sourceRepo s <> " " <> sourcePath s <> maybe "" ((" at " <>) . Text.take 7) commit
          -- Only web URLs become links, so no other scheme reaches href.
          let web = any (`Text.isPrefixOf` repo) ["https://", "http://"]
          row "Upstream" $ case commit of
            Just h | web -> a_ [href_ (repo <> "/tree/" <> h <> "/" <> Text.dropWhile (== '/') (sourcePath s))] (toHtml shown)
            _ -> toHtml shown
          forM_ (sourceName s) (row "Upstream name" . toHtml)
          row "License" (toHtml (sourceLicense s))
          forM_ (sourceNote s) (row "Note" . toHtml)
      case componentAvailability c of
        Planned -> p_ [class_ "planned"] "planned: not installable yet"
        _ -> pre_ [class_ "command install"] (code_ (toHtml ("pantry install " <> catName <> "/" <> name)))
  where
    name = locValue (componentName c)
    requiredEntry r
      | r `elem` shownNames = a_ [href_ ("#" <> r)] (toHtml r)
      | otherwise = toHtml r
    row :: Text -> Html () -> Html ()
    row label body = div_ (dt_ (toHtml label) >> dd_ body)
    includeText i = case includeType i of
      IncludeHook -> "hook"
      IncludeScript -> "script"

statusText :: Component -> Text
statusText c = case componentAvailability c of
  Stored {storedStatus = s} -> st s
  Referenced {referencedStatus = s} -> st s
  Planned -> "planned"
  where
    st Experimental = "experimental"
    st Ready = "ready"
    st NeedsWork = "needs-work"
    st Broken = "broken"
    st Deprecated = "deprecated"
    st Retired = "retired"

css :: Text
css =
  Text.unlines
    [ ":root{--paper:#f3ecdd;--card:#fbf7ee;--ink:#231d16;--muted:#6b5f50;--rule:#2a2118;--accent:#b23a1e;--ready:#2f6b3a;--work:#a2620a;--planned:#6b5f50;--experimental:#1d6f7a;--broken:#b0182a;--retired:#8a7f70;--code:#2a2118;--code-ink:#f3ecdd;--shadow:0 1px 0 rgba(35,29,22,.08),0 10px 24px -14px rgba(35,29,22,.35);"
    , "--serif:\"Iowan Old Style\",\"Palatino Linotype\",Palatino,\"Book Antiqua\",Charter,\"Bitstream Charter\",Georgia,serif;--mono:ui-monospace,\"SF Mono\",\"Cascadia Mono\",\"JetBrains Mono\",Menlo,Consolas,\"Liberation Mono\",monospace}"
    , "@media (prefers-color-scheme:dark){:root{--paper:#17130f;--card:#211b15;--ink:#efe6d4;--muted:#a8997f;--rule:#c9b48d;--accent:#ef7a55;--ready:#7cc48a;--work:#e3a64a;--planned:#a8997f;--experimental:#5cc3cf;--broken:#f06a6a;--retired:#7d705c;--code:#0f0c09;--code-ink:#efe6d4;--shadow:0 1px 0 rgba(0,0,0,.4),0 12px 28px -16px rgba(0,0,0,.8)}}"
    , "*{box-sizing:border-box}"
    , "html{background:var(--paper);color:var(--ink);font:17px/1.55 var(--serif);-webkit-text-size-adjust:100%}"
    , "body{margin:0;min-height:100vh;background-image:radial-gradient(rgba(120,90,50,.07) 1px,transparent 1px);background-size:4px 4px}"
    , "a{color:var(--accent);text-underline-offset:.18em;text-decoration-thickness:1px}"
    , "a:hover{text-decoration-thickness:2px}"
    , ":focus-visible{outline:3px solid var(--accent);outline-offset:2px}"
    , ".skip{position:absolute;left:-999px;top:0;background:var(--ink);color:var(--paper);padding:.5rem 1rem}"
    , ".skip:focus{left:1rem;top:1rem;z-index:2}"
    , ".masthead,.filters,main,.empty,.colophon{max-width:72rem;margin:0 auto;padding:0 1.25rem}"
    , ".masthead{padding-top:3.5rem;padding-bottom:2rem;border-bottom:6px double var(--rule);margin-bottom:1.5rem}"
    , ".kicker{font:600 .78rem/1 var(--mono);letter-spacing:.24em;text-transform:uppercase;color:var(--accent);margin:0 0 .9rem}"
    , "h1{font-size:clamp(2.6rem,8vw,5rem);line-height:.95;margin:0;font-weight:700;letter-spacing:-.02em;font-style:italic}"
    , ".count{font:.95rem var(--mono);color:var(--muted);margin:.8rem 0 0}"
    , ".follow-label{margin:1.6rem 0 .4rem;font-size:.95rem;color:var(--muted)}"
    , ".command{margin:0;background:var(--code);color:var(--code-ink);font:.86rem/1.4 var(--mono);padding:.7rem .9rem;border-radius:3px;overflow-x:auto;white-space:pre}"
    , ".masthead .command{display:inline-block;max-width:100%}"
    , ".filters{display:flex;flex-wrap:wrap;gap:.75rem 1rem;align-items:end;margin-bottom:1rem}"
    , ".field{display:flex;flex-direction:column;gap:.25rem;font:.78rem var(--mono);text-transform:uppercase;letter-spacing:.12em;color:var(--muted)}"
    , ".field select,.field input{font:1rem var(--serif);color:var(--ink);background:var(--card);border:1px solid var(--rule);border-radius:3px;padding:.4rem .5rem;min-width:9rem;text-transform:none;letter-spacing:0}"
    , ".search{flex:1 1 14rem}.search input{width:100%}"
    , ".empty{font-style:italic;color:var(--muted)}"
    , ".shelf{margin:2.5rem 0 3rem}"
    , ".shelf-head{display:flex;flex-wrap:wrap;align-items:baseline;gap:.25rem 1rem;margin-bottom:1rem}"
    , ".shelf h2{margin:0;font:700 1.55rem/1.1 var(--serif);text-transform:lowercase;font-variant:small-caps;letter-spacing:.04em}"
    , ".shelf-head p{margin:0;color:var(--muted);font-style:italic}"
    , ".jars{list-style:none;margin:0;padding:0 0 1.1rem;display:grid;grid-template-columns:repeat(auto-fill,minmax(min(100%,21rem),1fr));gap:1.1rem;border-bottom:10px solid var(--rule);box-shadow:0 8px 0 -4px rgba(0,0,0,.12)}"
    , ".entry{position:relative;height:100%;background:var(--card);border:1px solid color-mix(in srgb,var(--rule) 35%,transparent);border-top:5px solid var(--rule);border-radius:4px 4px 10px 10px;padding:1rem 1.1rem 1.1rem;box-shadow:var(--shadow);display:flex;flex-direction:column;gap:.55rem;animation:shelve .5s cubic-bezier(.2,.7,.2,1) both}"
    , ".jars li:nth-child(2) .entry{animation-delay:.06s}.jars li:nth-child(3) .entry{animation-delay:.12s}.jars li:nth-child(4) .entry{animation-delay:.18s}.jars li:nth-child(n+5) .entry{animation-delay:.24s}"
    , "@keyframes shelve{from{transform:translateY(8px)}to{transform:none}}"
    , "@media (prefers-reduced-motion:reduce){.entry{animation:none}}"
    , ".entry:target{outline:3px solid var(--accent);outline-offset:3px}"
    , ".label{display:flex;justify-content:space-between;align-items:start;gap:.75rem}"
    , ".entry h3{margin:0;font:700 1.15rem/1.2 var(--mono);word-break:break-word}"
    , ".anchor{color:inherit;text-decoration:none}.anchor:hover{color:var(--accent)}"
    , ".stamp{flex:none;font:700 .68rem/1 var(--mono);letter-spacing:.14em;text-transform:uppercase;padding:.3rem .45rem;border:2px solid currentColor;border-radius:3px;transform:rotate(-3deg);color:var(--ready)}"
    , ".status-needs-work .stamp{color:var(--work)}.status-planned .stamp{color:var(--planned);border-style:dashed}"
    , ".status-experimental .stamp{color:var(--experimental)}.status-broken .stamp{color:var(--broken)}.status-deprecated .stamp{color:var(--work)}.status-retired .stamp{color:var(--retired)}"
    , ".meta{margin:0;font:.8rem var(--mono);color:var(--muted)}.sep{margin:0 .4rem}"
    , ".description{margin:0;font-size:1.02rem}"
    , ".details{margin:0;display:grid;gap:.35rem;font-size:.92rem}"
    , ".details div{display:grid;grid-template-columns:7.5rem 1fr;gap:.6rem}"
    , ".details dt{font:.72rem/1.9 var(--mono);text-transform:uppercase;letter-spacing:.1em;color:var(--muted)}"
    , ".details dd{margin:0;overflow-wrap:anywhere}"
    , ".details ul{margin:0;padding-left:1.1rem}"
    , ".details ul.inline,.details ul.tags{padding:0;list-style:none;display:flex;flex-wrap:wrap;gap:.3rem .5rem}"
    , ".tags li{font:.78rem var(--mono);border:1px solid color-mix(in srgb,var(--rule) 40%,transparent);border-radius:999px;padding:.05rem .5rem}"
    , ".install{margin-top:auto}"
    , ".planned{margin:auto 0 0;font:italic .9rem var(--serif);color:var(--muted);border-top:1px dashed var(--muted);padding-top:.55rem}"
    , ".colophon{padding-top:1rem;padding-bottom:3rem;color:var(--muted);font:.8rem var(--mono)}"
    , "@media (max-width:30rem){html{font-size:16px}.details div{grid-template-columns:1fr;gap:0}.masthead{padding-top:2.25rem}}"
    , "@media print{.filters,.skip{display:none}.entry{animation:none;box-shadow:none;break-inside:avoid}}"
    ]

js :: Text
js =
  Text.unlines
    [ "(function(){"
    , "var form=document.getElementById('filters');if(!form)return;form.hidden=false;"
    , "var selects=form.querySelectorAll('select'),text=document.getElementById('filter-text'),empty=document.getElementById('empty');"
    , "function apply(){var shown=0,q=text.value.trim().toLowerCase();"
    , "document.querySelectorAll('.entry').forEach(function(e){var ok=true;"
    , "selects.forEach(function(s){var v=s.value,k=s.getAttribute('data-key');if(!v)return;var have=(e.getAttribute('data-'+k)||'').split(' ');if(have.indexOf(v)<0)ok=false;});"
    , "if(q&&(e.getAttribute('data-text')||'').indexOf(q)<0)ok=false;"
    , "e.parentNode.hidden=!ok;if(ok)shown++;});"
    , "document.querySelectorAll('.shelf').forEach(function(s){s.hidden=!s.querySelector('li:not([hidden])');});"
    , "empty.hidden=shown>0;}"
    , "form.addEventListener('input',apply);form.addEventListener('change',apply);"
    , "})();"
    ]
