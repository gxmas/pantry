-- | Fixtures shared by the install and upgrade tests: a scratch scene, git
-- repositories, catalog documents, and drivers for the install functions.
module Pantry.InstallFixtures where


import Control.Exception (bracket)
import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Catalog (Component (..), Tool (..))
import Pantry.Catalogs
import Pantry.Entries
import Pantry.Install
import Pantry.Yaml (Located (..))
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , doesDirectoryExist
  , getTemporaryDirectory
  , listDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import System.Process (readProcess)
import Test.Hspec


-- ---------------------------------------------------------------------
-- Scratch scene

data Sc = Sc
  { scRoot :: FilePath
  , scDirs :: Dirs
  }

withScene :: (Sc -> IO a) -> IO a
withScene action =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-install"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly
    ( \root -> do
        createDirectoryIfMissing True (root </> "home")
        createDirectoryIfMissing True (root </> "config" </> "pantry")
        let sc =
              Sc
                { scRoot = root
                , scDirs =
                    Dirs
                      { dirsSubscriptions = root </> "config" </> "pantry" </> "catalogs.yaml"
                      , dirsState = root </> "state" </> "pantry" </> "catalogs.yaml"
                      , dirsCache = root </> "cache" </> "pantry" </> "catalogs"
                      }
                }
        -- A missing subscriptions file stands for the default catalog,
        -- named staples. Start without it, so tests start with no catalog.
        removeCatalog (scDirs sc) "staples" >>= \case
          Right () -> pure ()
          Left err -> expectationFailure ("fixture could not drop the default catalog: " <> show err)
        action sc
    )

home :: Sc -> FilePath
home sc = scRoot sc </> "home"

-- | Nothing is set, and no tool folder exists yet.
bareEnv :: Sc -> Env
bareEnv sc = Env (home sc) Nothing Nothing Nothing Nothing Nothing

claudeSkills, codexSkills :: Sc -> FilePath
claudeSkills sc = home sc </> ".claude" </> "skills"
codexSkills sc = home sc </> ".agents" </> "skills"

-- | Make @~/.claude@ and @~/.codex@, so both tools are found.
withTools :: Sc -> IO Env
withTools sc = do
  createDirectoryIfMissing True (home sc </> ".claude")
  createDirectoryIfMissing True (home sc </> ".codex")
  pure (bareEnv sc)

-- | Only Claude Code is found.
withClaudeOnly :: Sc -> IO Env
withClaudeOnly sc = do
  createDirectoryIfMissing True (home sc </> ".claude")
  pure (bareEnv sc)

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

readUtf8 :: FilePath -> IO Text
readUtf8 = fmap Encoding.decodeUtf8 . ByteString.readFile

-- | Every file under a folder, as relative paths, sorted.
filesIn :: FilePath -> IO [FilePath]
filesIn root = sort <$> go ""
  where
    go rel = do
      names <- listDirectory (root </> rel)
      concat
        <$> mapM
          ( \n -> do
              let r = if null rel then n else rel </> n
              isDir <- doesDirectoryExist (root </> r)
              if isDir then go r else pure [r]
          )
          names

-- ---------------------------------------------------------------------
-- Git fixtures

git :: FilePath -> [String] -> IO String
git dir args = readProcess "git" (["-C", dir] <> args) ""

commitFiles :: FilePath -> [(FilePath, Text)] -> IO Text
commitFiles dir files = do
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (dir </> dirOf file)
    writeUtf8 (dir </> file) contents
  void (git dir ["add", "-A"])
  void (git dir ["commit", "-q", "-m", "change"])
  Text.strip . Text.pack <$> git dir ["rev-parse", "HEAD"]
  where
    dirOf = reverse . dropWhile (/= '/') . reverse

mkRepo :: Sc -> FilePath -> [(FilePath, Text)] -> IO (FilePath, Text)
mkRepo sc name files = do
  let dir = scRoot sc </> "repos" </> name
  createDirectoryIfMissing True dir
  void (git dir ["init", "-q", "-b", "main"])
  void (git dir ["config", "user.email", "test@example.com"])
  void (git dir ["config", "user.name", "Test"])
  void (git dir ["config", "commit.gpgsign", "false"])
  commit <- commitFiles dir files
  pure (dir, commit)

urlOf :: FilePath -> Text
urlOf dir = "file://" <> Text.pack dir

addUrl :: Sc -> Text -> FilePath -> IO ()
addUrl sc name dir =
  addCatalog (scDirs sc) (AddRequest (urlOf dir) (Just name) Nothing) >>= \case
    Right _ -> pure ()
    Left err -> do
      subs <- readFile (dirsSubscriptions (scDirs sc))
      expectationFailure ("fixture could not be added: " <> show err <> subs)

addPath :: Sc -> Text -> FilePath -> IO ()
addPath sc name dir =
  addCatalog (scDirs sc) (AddRequest (Text.pack dir) (Just name) Nothing) >>= \case
    Right _ -> pure ()
    Left err -> expectationFailure ("fixture could not be added: " <> show err)

-- ---------------------------------------------------------------------
-- Catalog documents

-- | One entry of a catalog document.
data E = E
  { eName :: Text
  , eType :: Text
  , eStatus :: Maybe Text
  , eTools :: [Text]
  , eRequires :: [Text]
  , eCaveats :: Maybe Text
  , ePath :: Maybe Text
  , eSource :: Maybe (Text, Text, Maybe Text)
  -- ^ Repo, path, commit.
  , eReplacedBy :: Maybe Text
  }

stored :: Text -> E
stored n =
  E n "skill" (Just "ready") ["claude-code", "codex"] [] Nothing (Just ("components/" <> n)) Nothing Nothing

-- | A referenced entry: no @path@, a @source.commit@.
referenced :: Text -> Text -> Text -> Text -> E
referenced n repo path commit =
  (stored n) {ePath = Nothing, eSource = Just (repo, path, Just commit)}

planned :: Text -> E
planned n =
  (stored n)
    { ePath = Nothing
    , eStatus = Nothing
    , eSource = Just ("https://example.com/up", "up/" <> n, Nothing)
    }

renderE :: E -> [Text]
renderE e =
  [ "  - name: " <> eName e
  , "    type: " <> eType e
  , "    category: workflow"
  ]
    <> maybe [] (\p -> ["    path: " <> p]) (ePath e)
    <> maybe [] (\s -> ["    status: " <> s]) (eStatus e)
    <> [ "    works_with: [" <> Text.intercalate ", " (eTools e) <> "]"
       , "    invocation: manual"
       , "    description: About " <> eName e <> "."
       ]
    <> [ "    requires: [" <> Text.intercalate ", " (eRequires e) <> "]"
       | not (null (eRequires e))
       ]
    <> maybe [] (\c -> ["    caveats: " <> c]) (eCaveats e)
    <> maybe [] (\r -> ["    replaced_by: " <> r]) (eReplacedBy e)
    <> case eSource e of
      Nothing -> []
      Just (repo, path, commit) ->
        ["    source:", "      license: MIT", "      repo: " <> repo, "      path: " <> path]
          <> maybe [] (\c -> ["      commit: " <> c]) commit

catalogYaml :: [E] -> Text
catalogYaml es =
  Text.unlines $
    [ "format: 1"
    , "categories:"
    , "  workflow: Shape how work flows."
    , "components:"
    ]
      <> concatMap renderE es

skillMd :: Text -> Text
skillMd n = "---\nname: " <> n <> "\ndescription: About " <> n <> ".\n---\nBody of " <> n <> ".\n"

mit, guide :: Text
mit = "MIT License\n"
guide = "# Guide\nStep one.\n"

-- | The files a stored entry needs, unless overridden.
defaultFiles :: E -> [(FilePath, Text)]
defaultFiles e = case ePath e of
  Nothing -> []
  Just p ->
    let base = Text.unpack p
        n = eName e
     in [(base </> "LICENSE", mit)]
          <> if eType e == "skill" then [(base </> "SKILL.md", skillMd n)] else [(base </> "agent.md", "agent\n")]

-- | A catalog repo with these entries and extra files, added as a url
-- catalog. Returns the repo and its commit.
addCat :: Sc -> Text -> [E] -> [(FilePath, Text)] -> IO (FilePath, Text)
addCat sc name es extra = do
  let overridden = map fst extra
      files =
        ("catalog.yaml", catalogYaml es)
          : extra
          <> [f | e <- es, f@(p, _) <- defaultFiles e, p `notElem` overridden]
  (dir, commit) <- mkRepo sc (Text.unpack name <> "-catalog") files
  addUrl sc name dir
  pure (dir, commit)

-- | An upstream repo with a skill nested a few levels deep. The license is
-- only in a folder above the skill. Two commits; entries point at the first.
data Up = Up
  { upDir :: FilePath
  , upC1 :: Text
  }

tidyMd :: Text -> Text
tidyMd rev = "---\nname: tidy\ndescription: About tidy.\n---\nBody of tidy at " <> rev <> ".\n"

mkUpstream :: Sc -> IO Up
mkUpstream sc = do
  (dir, c1) <-
    mkRepo
      sc
      "upstream"
      [ ("README.md", "Upstream.\n")
      , ("vendor/pack/LICENSE", "Pack license\n")
      , ("vendor/pack/skills/tidy/SKILL.md", tidyMd "c1")
      , ("vendor/pack/skills/tidy/notes.md", "Tidy notes c1.\n")
      , ("vendor/pack/skills/tidy/sub/extra.md", "nested\n")
      , ("vendor/pack/skills/noskill/readme.txt", "no skill file\n")
      , ("vendor/pack/skills/mismatch/SKILL.md", "---\nname: other\n---\nBody\n")
      , ("vendor/pack/skills/nameless/SKILL.md", "---\ndescription: No name here.\n---\nBody\n")
      , ("vendor/lone/skills/nolic/SKILL.md", skillMd "nolic")
      , ("vendor/own/LICENSE", "Ancestor license\n")
      , ("vendor/own/skills/owned/SKILL.md", skillMd "owned")
      , ("vendor/own/skills/owned/LICENSE.md", "Own license\n")
      , ("vendor/near/LICENSE", "Far license\n")
      , ("vendor/near/a/LICENSE.md", "Near license\n")
      , ("vendor/near/a/b/near/SKILL.md", skillMd "near")
      ]
  -- The entries point at the first commit; this one is the latest.
  _ <-
    commitFiles
      dir
      [ ("vendor/pack/skills/tidy/SKILL.md", tidyMd "c2")
      , ("vendor/pack/skills/tidy/new.md", "added at c2\n")
      ]
  pure (Up dir c1)

-- | The URL of an upstream repo as written in @source.repo@. SPEC GAP: the
-- catalog format wants a scheme and a host there, and @pantry validate@
-- rejects @file:///path@, so the tests use @file://localhost/path@, which
-- git reads as the same local repository.
upstreamUrl :: FilePath -> Text
upstreamUrl dir = "file://localhost" <> Text.pack dir

-- | The referenced entries of the upstream repo.
upstreamEntries :: Up -> [E]
upstreamEntries up =
  [ ref "tidy" "vendor/pack/skills/tidy"
  , ref "noskill" "vendor/pack/skills/noskill"
  , ref "mismatch" "vendor/pack/skills/mismatch"
  , ref "nameless" "vendor/pack/skills/nameless"
  , ref "nolic" "vendor/lone/skills/nolic"
  , ref "owned" "vendor/own/skills/owned"
  , ref "near" "vendor/near/a/b/near"
  ]
  where
    ref n p = referenced n (upstreamUrl (upDir up)) p (upC1 up)

-- | The catalog @official@, with entries for every check, and its upstream.
data Std = Std
  { stUp :: Up
  , stCommit :: Text
  }

standard :: Sc -> IO Std
standard sc = do
  up <- mkUpstream sc
  let es =
        [ stored "restate"
        , (stored "claude-only") {eTools = ["claude-code"]}
        , (stored "scripty") {eType = "script"}
        , planned "planned-thing"
        , (stored "cursory") {eTools = ["cursor", "claude-code"]}
        , (stored "cursor-only") {eTools = ["cursor"]}
        , (stored "slowish") {eStatus = Just "needs-work", eCaveats = Just "Slow on big repos."}
        , (stored "needy") {eRequires = ["restate"]}
        , (stored "needy2") {eRequires = ["restate", "claude-only"]}
        , stored "nameless-stored"
        ]
          <> upstreamEntries up
      extra =
        [ ("components/restate/refs/guide.md", guide)
        , ("components/nameless-stored/SKILL.md", "---\ndescription: No name here.\n---\nBody\n")
        ]
  (_, commit) <- addCat sc "official" es extra
  pure (Std up commit)

-- ---------------------------------------------------------------------
-- Driving the module

req :: [Text] -> InstallRequest
req names = InstallRequest names Nothing False

onTool :: Tool -> [Text] -> InstallRequest
onTool t names = InstallRequest names (Just t) False

forced :: [Text] -> InstallRequest
forced names = InstallRequest names Nothing True

planOk :: Sc -> Env -> InstallRequest -> IO ([Warning], [PlanItem])
planOk sc env r =
  planInstall (scDirs sc) env r >>= \case
    Right x -> pure x
    Left ps -> fail ("planInstall failed: " <> show ps)

planProblems :: Sc -> Env -> InstallRequest -> IO [InstallProblem]
planProblems sc env r =
  planInstall (scDirs sc) env r >>= \case
    Left ps -> pure ps
    Right (_, items) -> fail ("planInstall succeeded with " <> show (map itemName items))

itemName :: PlanItem -> Text
itemName = locValue . componentName . entryComponent . planEntry

-- | Plan and run an install, expecting both to succeed.
installOk :: Sc -> Env -> InstallRequest -> IO [Installed]
installOk sc env r = do
  (_, items) <- planOk sc env r
  runInstall (scDirs sc) items >>= \case
    Right (xs, _) -> pure xs
    Left ps -> fail ("runInstall failed: " <> show ps)

uninstallOk :: Sc -> UninstallRequest -> IO [Uninstalled]
uninstallOk sc r =
  uninstall (scDirs sc) r >>= \case
    Right (xs, _) -> pure xs
    Left ps -> fail ("uninstall failed: " <> show ps)

uninstallProblems :: Sc -> UninstallRequest -> IO [UninstallProblem]
uninstallProblems sc r =
  uninstall (scDirs sc) r >>= \case
    Left ps -> pure ps
    Right xs -> fail ("uninstall succeeded with " <> show xs)

ureq :: [Text] -> UninstallRequest
ureq names = UninstallRequest names Nothing False

isHex64 :: Text -> Bool
isHex64 h = Text.length h == 64 && Text.all (`elem` ("0123456789abcdef" :: String)) h

-- SHA-256 of the fixture files, computed with @shasum -a 256@.
shaRestateSkill, shaMit, shaGuide, shaTidySkillC1, shaPackLicense, shaTidyNotes, shaNested :: Text
shaRestateSkill = "59353579a66c3d732c2f0a73f83e09cb8a05308e376f96728876681976ec8e41"
shaMit = "267f7a2e19dfa9df99af774520985a0e521925293ea5b7e767ab06969d06bf91"
shaGuide = "b99e782b9f9d11077e3aa3dedf5f895ddbfab9f445dd0dc6f444f660d355fa89"
shaTidySkillC1 = "09afc6f2319b44cfd138473bf50423cf4337abb1b20b667b956ec1cceb45c266"
shaPackLicense = "a9a98d52011f0bd6821e1fb8da47995a4ad31ab33dc7800dbdc6c4434267baf0"
shaTidyNotes = "289f11e5937760d139b76fee69cf9dfe58d0b7f84259a2d1c475ee778b3493c4"
shaNested = "370a8c04b8a65bb4494275eec227f1b694db04c76da6b0b8ae88ed1ab19790a3"

-- | The entry's @Entry@ as @pantry show@ would find it.
entryOf :: Sc -> Text -> IO Entry
entryOf sc name =
  loadEntries (scDirs sc) >>= \case
    Left err -> fail (show err)
    Right (es, _) ->
      case findEntry (map (refName . entryCatalog) es) name es of
        Found e -> pure e
        other -> fail ("not found: " <> show other)

