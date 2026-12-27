-- | Fixtures for the agent tests: agent files, catalogs of stored and
-- referenced agents, and an upstream repository of agent files. They build
-- on "Pantry.InstallFixtures".
module Pantry.AgentFixtures where

import Control.Monad (forM_)
import Crypto.Hash.SHA256 qualified as SHA256
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Pantry.Catalog (Tool (..))
import Pantry.Catalogs
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.Upgrade
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))

-- ---------------------------------------------------------------------
-- Agent files

-- | A Claude Code agent file that sets @name@ and @description@.
agentMd :: Text -> Text
agentMd n =
  "---\nname: " <> n <> "\ndescription: About " <> n <> ".\n---\nInstructions of " <> n <> ".\n"

-- | A Codex agent file that sets the three fields.
agentToml :: Text -> Text
agentToml n =
  Text.unlines
    [ "name = \"" <> n <> "\""
    , "description = \"About " <> n <> ".\""
    , "developer_instructions = \"Instructions of " <> n <> ".\""
    ]

-- | Returns the lowercase hex SHA-256 of the UTF-8 bytes of the text.
shaOfText :: Text -> IO Text
shaOfText t = pure (Text.pack (concatMap hexByte (BS.unpack (SHA256.hash (Text.encodeUtf8 t)))))
  where
    hexByte b = [hexDigits !! fromIntegral (b `div` 16), hexDigits !! fromIntegral (b `mod` 16)]
    hexDigits = "0123456789abcdef"

-- ---------------------------------------------------------------------
-- Entries and catalogs

-- | A stored agent entry for both tools, at @components/NAME@.
agentE :: Text -> E
agentE n = (stored n) {eType = "agent"}

-- | An agent entry with its works_with.
agentFor :: [Text] -> Text -> E
agentFor tools n = (agentE n) {eTools = tools}

-- | A referenced agent entry. The second argument is @source.path@.
refAgent :: Up -> [Text] -> Text -> Text -> E
refAgent up tools n path =
  (referenced n (upstreamUrl (upDir up)) path (upC1 up)) {eType = "agent", eTools = tools}

-- | An entry and its @source.name@, when it sets one.
type AE = (E, Maybe Text)

plainA :: E -> AE
plainA e = (e, Nothing)

-- | An entry with @source.name@.
named :: Text -> E -> AE
named n e = (e, Just n)

catalogYamlA :: [AE] -> Text
catalogYamlA es =
  Text.unlines $
    [ "format: 1"
    , "categories:"
    , "  workflow: Shape how work flows."
    , "components:"
    ]
      <> concatMap one es
  where
    -- The source block is the last in an entry, so its name goes last.
    one (e, sn) = renderE e <> maybe [] (\n -> ["      name: " <> n]) sn

-- | The files of a stored agent: @LICENSE@ and one file per tool.
storedAgentFiles :: Text -> [Tool] -> [(FilePath, Text)]
storedAgentFiles n tools =
  [(base </> "LICENSE", mit)]
    <> [(base </> "agent.md", agentMd n) | ClaudeCode `elem` tools]
    <> [(base </> "agent.toml", agentToml n) | Codex `elem` tools]
  where
    base = "components" </> Text.unpack n

-- | A catalog repository with exactly these files, added as a url catalog.
addRaw :: Sc -> Text -> [AE] -> [(FilePath, Text)] -> IO (FilePath, Text)
addRaw sc name es files = do
  (dir, commit) <- mkRepo sc (Text.unpack name <> "-catalog") (("catalog.yaml", catalogYamlA es) : files)
  addUrl sc name dir
  pure (dir, commit)

-- ---------------------------------------------------------------------
-- Upstream

-- | An upstream repository of agent files. Entries point at the first
-- commit; a second one changes @agents/review-bot.md@ and adds a file.
mkAgentUpstream :: Sc -> IO Up
mkAgentUpstream sc = do
  (dir, c1) <-
    mkRepo
      sc
      "agent-upstream"
      [ ("LICENSE", "Root license\n")
      , ("agents/review-bot.md", agentMd "review-bot")
      , ("agents/review-bot.toml", agentToml "review-bot")
      , ("agents/other.md", agentMd "other")
      , ("agents/notes.txt", "not an agent\n")
      , ("agents/late-frontmatter.md", "# Title\n" <> agentMd "late-frontmatter")
      , ("agents/bad-yaml.md", "---\nname: [oops\ndescription: d\n---\nBody\n")
      , ("agents/unclosed.md", "---\nname: unclosed\ndescription: d\nBody\n")
      , ("agents/no-description.md", "---\nname: no-description\n---\nBody\n")
      , ("agents/bad.toml", "name = \n")
      , ("agents/no-instructions.toml", "name = \"no-instructions\"\ndescription = \"d\"\n")
      , ("agents/shared.md", agentMd "shared")
      , ("crew/LICENSE", "Crew license\n")
      , ("crew/reviewer/agent.md", agentMd "crew-reviewer")
      , ("crew/reviewer/agent.toml", agentToml "crew-reviewer")
      , ("crew/reviewer/notes.md", "Notes the install must not copy.\n")
      , ("crew/reviewer/refs/more.md", "More notes.\n")
      , ("crew/md-only/agent.md", agentMd "md-only-ref")
      , ("crew/toml-only/agent.toml", agentToml "toml-only-ref")
      , ("crew/own/agent.md", agentMd "own-license")
      , ("crew/own/LICENSE.md", "Own license\n")
      , ("crew/near/LICENSE", "Near license\n")
      , ("crew/near/solo.md", agentMd "solo")
      ]
  _ <-
    commitFiles
      dir
      [ ("agents/review-bot.md", agentMd "review-bot" <> "A newer line.\n")
      , ("agents/added.md", agentMd "added")
      ]
  pure (Up dir c1)

-- | An upstream repository with no license file anywhere.
mkBareUpstream :: Sc -> IO Up
mkBareUpstream sc = do
  (dir, c1) <- mkRepo sc "bare-upstream" [("agents/lone.md", agentMd "lone")]
  pure (Up dir c1)

-- | Entries over 'mkAgentUpstream' that install without problems.
goodRefs :: Up -> [AE]
goodRefs up =
  [ named "review-bot" (refAgent up ["claude-code"] "rb-md" "agents/review-bot.md")
  , named "review-bot" (refAgent up ["codex"] "rb-toml" "agents/review-bot.toml")
  , plainA (refAgent up ["claude-code"] "other" "agents/other.md")
  , plainA (refAgent up ["claude-code", "codex"] "crew-reviewer" "crew/reviewer")
  , plainA (refAgent up ["claude-code"] "own-license" "crew/own")
  , plainA (refAgent up ["claude-code"] "solo" "crew/near/solo.md")
  ]

-- | The catalog @official@ with stored agents, referenced agents, and a
-- skill, and the upstream.
data AStd = AStd
  { asUp :: Up
  , asCommit :: Text
  , asRepo :: FilePath
  }

-- ---------------------------------------------------------------------
-- The standard catalog

-- | Entries and files added to the standard agent catalog.
extras :: Up -> Up -> ([AE], [(FilePath, Text)])
extras up bare =
  ( [ plainA ((agentE "needs-reviewer") {eRequires = ["code-reviewer"]})
    , plainA ((agentE "needs-skill") {eRequires = ["restate"]})
    , plainA ((agentFor ["claude-code"] "needs-loose") {eRequires = ["planned-agent", "script-thing"]})
    , plainA ((stored "skill-needs-agent") {eRequires = ["code-reviewer"]})
    , plainA ((planned "planned-agent") {eType = "agent"})
    , plainA ((stored "script-thing") {eType = "script"})
    , plainA (agentFor ["cursor"] "cursor-agent")
    , plainA (refAgent up ["claude-code", "codex"] "md-only-ref" "crew/md-only")
    , plainA (refAgent up ["claude-code", "codex"] "toml-only-ref" "crew/toml-only")
    , plainA (refAgent up ["claude-code"] "nofile" "agents")
    , plainA (refAgent up ["claude-code"] "missing-file" "agents/missing.md")
    , plainA (refAgent up ["claude-code"] "late-frontmatter" "agents/late-frontmatter.md")
    , plainA (refAgent up ["claude-code"] "bad-yaml" "agents/bad-yaml.md")
    , plainA (refAgent up ["claude-code"] "unclosed" "agents/unclosed.md")
    , plainA (refAgent up ["claude-code"] "no-description" "agents/no-description.md")
    , plainA (refAgent up ["codex"] "bad" "agents/bad.toml")
    , plainA (refAgent up ["codex"] "no-instructions" "agents/no-instructions.toml")
    , plainA (refAgent up ["claude-code"] "mismatch-md" "agents/other.md")
    , named "review-bot" (refAgent up ["claude-code"] "other-renamed" "agents/other.md")
    , named "bogus" (refAgent up ["codex"] "wrong-src-name" "agents/review-bot.toml")
    , named "crew-reviewer" (refAgent up ["claude-code", "codex"] "crew-reviewer-2" "crew/reviewer")
    , plainA (refAgent up ["claude-code", "codex"] "crew-x" "crew/reviewer")
    , named "shared" (refAgent up ["claude-code"] "shared" "agents/shared.md")
    , named "shared" (refAgent up ["claude-code"] "shared-two" "agents/shared.md")
    , plainA (refAgent bare ["claude-code"] "lone" "agents/lone.md")
    ]
  , concat
      [ storedAgentFiles "needs-reviewer" [ClaudeCode, Codex]
      , storedAgentFiles "needs-skill" [ClaudeCode, Codex]
      , storedAgentFiles "needs-loose" [ClaudeCode]
      , [ ("components/skill-needs-agent/LICENSE", mit)
        , ("components/skill-needs-agent/SKILL.md", skillMd "skill-needs-agent")
        , ("components/script-thing/LICENSE", mit)
        , ("components/cursor-agent/LICENSE", mit)
        ]
      ]
  )

stdCat :: Sc -> IO AStd
stdCat sc = do
  up <- mkAgentUpstream sc
  bare <- mkBareUpstream sc
  let (es, files) = extras up bare
  (dir, commit) <-
    addRawWith sc up es files
  pure (AStd up commit dir)

-- | 'agentCatalog' over an upstream that is already built.
addRawWith :: Sc -> Up -> [AE] -> [(FilePath, Text)] -> IO (FilePath, Text)
addRawWith sc up es files = do
  let base =
        [ plainA (agentE "code-reviewer")
        , plainA (agentFor ["claude-code"] "md-only")
        , plainA (agentFor ["codex"] "toml-only")
        , plainA (stored "restate")
        ]
      baseFiles =
        storedAgentFiles "code-reviewer" [ClaudeCode, Codex]
          <> storedAgentFiles "md-only" [ClaudeCode]
          <> storedAgentFiles "toml-only" [Codex]
          <> [ ("components/code-reviewer/notes.md", "Notes the install must not copy.\n")
             , ("components/restate/LICENSE", mit)
             , ("components/restate/SKILL.md", skillMd "restate")
             ]
  addRaw sc "official" (base <> goodRefs up <> es) (baseFiles <> files)


-- ---------------------------------------------------------------------
-- Places

claudeAgents, codexAgents :: Sc -> FilePath
claudeAgents sc = home sc </> ".claude" </> "agents"
codexAgents sc = home sc </> ".codex" </> "agents"

-- | The folder an agent goes in for a tool, with both tools at their
-- default places.
agentFolder :: Sc -> Tool -> Text -> FilePath
agentFolder sc tool n = (if tool == Codex then codexAgents sc else claudeAgents sc) </> Text.unpack n

-- ---------------------------------------------------------------------
-- Moving a catalog on

catRepoDir :: Sc -> Text -> FilePath
catRepoDir sc name = scRoot sc </> "repos" </> Text.unpack name <> "-catalog"

-- | Commits files to a catalog's repository and fetches the new commit, as
-- @pantry catalog update@ does. Fails when Pantry kept the old commit.
bumpCat :: Sc -> Text -> [(FilePath, Text)] -> IO Text
bumpCat sc name files = do
  _ <- commitFiles (catRepoDir sc name) files
  updateCatalogs (scDirs sc) [name] >>= \case
    Right [Updated _ _ new] -> pure new
    other -> fail ("catalog update didn't move the catalog: " <> show other)

-- | Replaces the catalog's entries and writes files.
setAgentEntries :: Sc -> [AE] -> [(FilePath, Text)] -> IO Text
setAgentEntries sc es files = bumpCat sc "official" (("catalog.yaml", catalogYamlA es) : files)

-- | Commits files to the upstream repo. Returns the new commit.
commitUp :: Up -> [(FilePath, Text)] -> IO Text
commitUp up = commitFiles (upDir up)

-- | Points every entry of the catalog at a new upstream commit.
repinTo :: Sc -> Up -> Text -> IO Text
repinTo sc up new = do
  yaml <- readUtf8 (catRepoDir sc "official" </> "catalog.yaml")
  bumpCat sc "official" [("catalog.yaml", Text.replace (upC1 up) new yaml)]

-- | Writes files under a folder.
writeAll :: FilePath -> [(FilePath, Text)] -> IO ()
writeAll dir files = forM_ files $ \(f, c) -> do
  createDirectoryIfMissing True (takeDirectory (dir </> f))
  writeUtf8 (dir </> f) c

-- ---------------------------------------------------------------------
-- Drivers

statusesOf :: Sc -> IO [InstallStatus]
statusesOf sc = installStatus (scDirs sc) >>= either (fail . show) pure

statusFor :: Sc -> Text -> Tool -> IO (Update, [FileChange])
statusFor sc name tool = do
  ss <- statusesOf sc
  case [ (statusUpdate s, statusChanges s)
       | s <- ss
       , let i = statusInstall s
       , installedCatalog i <> "/" <> installedEntry i == name
       , installedTool i == Just tool
       ] of
    [x] -> pure x
    xs -> fail ("expected one status for " <> show name <> ", got " <> show xs)

upgradeAll :: Sc -> [Text] -> IO ([UpgradeNote], [Installed])
upgradeAll sc names = do
  planUpgrade (scDirs sc) (UpgradeRequest names False) >>= \case
    Left ps -> fail ("planUpgrade failed: " <> show ps)
    Right (notes, items) ->
      runUpgrade (scDirs sc) items >>= \case
        Right (xs, _) -> pure (notes, xs)
        Left ps -> fail ("runUpgrade failed: " <> show ps)

upgradeProblemsOf :: Sc -> [Text] -> Bool -> IO [UpgradeProblem]
upgradeProblemsOf sc names force =
  planUpgrade (scDirs sc) (UpgradeRequest names force) >>= \case
    Left ps -> pure ps
    Right (_, items) -> fail ("planUpgrade succeeded with " <> show (length items) <> " items")

-- | The files of a folder with their contents.
folderContents :: FilePath -> IO (Map.Map FilePath Text)
folderContents dir = do
  fs <- filesIn dir
  Map.fromList <$> mapM (\f -> (,) f <$> readUtf8 (dir </> f)) fs
