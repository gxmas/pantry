-- | Tests for installing and uninstalling agents, written from
-- docs/installs.md ("Where installs go", "What Pantry copies", "Checks
-- before Pantry installs", "The install record"), docs/cli.md ("pantry
-- install"), docs/catalog-format.md ("Agent files"), and the haddocks of
-- "Pantry.Install", not from any implementation.
--
-- Scenes are real git repositories in a scratch directory, as in
-- "Pantry.InstallSpec". A stored agent can't hold a file its tool doesn't
-- load, because @pantry validate@ refuses the catalog, so the install
-- checks on agent files are exercised through referenced agents.
--
-- Where the docs are silent or disagree, a test carries a @SPEC GAP:@
-- comment that says what it assumes.
module Pantry.InstallAgentSpec (spec) where

import Control.Monad (forM_, void)
import Data.Either (isLeft)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.AgentFixtures
import Pantry.Agent (AgentProblem (..))
import Pantry.Catalog (ComponentType (..), Tool (..))
import Pantry.Catalogs
import Pantry.Install
import Pantry.InstallFixtures
import System.Directory
  ( createDirectoryIfMissing
  , createFileLink
  , doesDirectoryExist
  , doesFileExist
  , doesPathExist
  )
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

-- ---------------------------------------------------------------------
-- The catalog under test

q :: Text -> Text
q = ("official/" <>)

probs :: Sc -> Env -> [Text] -> IO [InstallProblem]
probs sc env names = planProblems sc env (req (map q names))

-- | Nothing was installed.
nothingInstalled :: Sc -> IO ()
nothingInstalled sc = do
  doesPathExist (claudeAgents sc) `shouldReturn` False
  doesPathExist (codexAgents sc) `shouldReturn` False
  readInstalls (scDirs sc) `shouldReturn` []

badFiles :: [InstallProblem] -> [(Text, Tool, AgentProblem)]
badFiles ps = [(n, t, why) | BadAgentFile n _ t why <- ps]

mismatches :: [InstallProblem] -> [(Text, Text, Text)]
mismatches ps = [(n, found, wanted) | AgentNameMismatch n _ found wanted <- ps]

-- ---------------------------------------------------------------------

spec :: Spec
spec = do
  toolFoldersSpec
  placementSpec
  contentsSpec
  licenseSpec
  checksSpec
  referencedChecksSpec
  requiresSpec
  foldersSpec
  renderSpec
  recordSpec
  uninstallSpec

toolFoldersSpec :: Spec
toolFoldersSpec = describe "toolFolders: where agents go" $ do
  it "puts Claude Code's agents in ~/.claude/agents" $
    withScene $ \sc -> do
      void (withClaudeOnly sc)
      (fs, _) <- toolFolders (bareEnv sc)
      map folderAgents fs `shouldBe` [home sc </> ".claude" </> "agents"]

  it "puts Codex's agents in ~/.codex/agents, and its skills in ~/.agents/skills" $
    withScene $ \sc -> do
      createDirectoryIfMissing True (home sc </> ".codex")
      (fs, _) <- toolFolders (bareEnv sc)
      map folderAgents fs `shouldBe` [home sc </> ".codex" </> "agents"]
      map folderSkills fs `shouldBe` [home sc </> ".agents" </> "skills"]

  it "uses $CLAUDE_CONFIG_DIR/agents when CLAUDE_CONFIG_DIR is set" $
    withScene $ \sc -> do
      let cfg = scRoot sc </> "claude-cfg"
      createDirectoryIfMissing True cfg
      createDirectoryIfMissing True (home sc </> ".claude")
      (fs, _) <- toolFolders (bareEnv sc) {envClaudeConfigDir = Just cfg}
      fs `shouldBe` [ToolFolder ClaudeCode (cfg </> "skills") (cfg </> "agents") (cfg </> "skills") Nothing]

  it "uses $CODEX_HOME/agents when CODEX_HOME is set, leaving skills in ~/.agents/skills" $
    withScene $ \sc -> do
      let ch = scRoot sc </> "codex-home"
      createDirectoryIfMissing True ch
      (fs, _) <- toolFolders (bareEnv sc) {envCodexHome = Just ch}
      fs `shouldBe` [ToolFolder Codex (home sc </> ".agents" </> "skills") (ch </> "agents") (ch </> "pantry" </> "hooks") (Just (ch </> "hooks.json"))]

  it "ignores ~/.codex/agents when CODEX_HOME is set and exists" $
    withScene $ \sc -> do
      let ch = scRoot sc </> "codex-home"
      createDirectoryIfMissing True ch
      createDirectoryIfMissing True (home sc </> ".codex")
      (fs, _) <- toolFolders (bareEnv sc) {envCodexHome = Just ch}
      map folderAgents fs `shouldBe` [ch </> "agents"]

  it "puts agents in $CODEX_HOME/agents even when only ~/.codex exists" $
    withScene $ \sc -> do
      -- SPEC GAP: Pantry installs when "$CODEX_HOME or ~/.codex exists",
      -- and puts agents in "$CODEX_HOME/agents/ ... when CODEX_HOME isn't
      -- set" is the fallback, so a set variable names the folder even
      -- when that folder is missing.
      let ch = scRoot sc </> "codex-home-missing"
      createDirectoryIfMissing True (home sc </> ".codex")
      (fs, _) <- toolFolders (bareEnv sc) {envCodexHome = Just ch}
      map folderAgents fs `shouldBe` [ch </> "agents"]

  it "doesn't need the agents folder to exist" $
    withScene $ \sc -> do
      void (withTools sc)
      doesPathExist (claudeAgents sc) `shouldReturn` False
      (fs, _) <- toolFolders (bareEnv sc)
      length fs `shouldBe` 2
      doesPathExist (claudeAgents sc) `shouldReturn` False

placementSpec :: Spec
placementSpec = describe "where an agent installs" $ do
  it "plans one folder per tool, named after the entry, in the agents folders" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      (_, items) <- planOk sc env (req ["official/code-reviewer"])
      case items of
        [item] -> do
          planTools item `shouldBe` [ClaudeCode, Codex]
          planFolders item
            `shouldBe` [claudeAgents sc </> "code-reviewer", codexAgents sc </> "code-reviewer"]
        other -> expectationFailure ("expected one item, got " <> show (length other))

  it "plans only the tools in works_with" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      (_, items) <- planOk sc env (req ["official/md-only", "official/toml-only"])
      [(itemName i, planTools i, planFolders i) | i <- items]
        `shouldMatchList` [ ("md-only", [ClaudeCode], [claudeAgents sc </> "md-only"])
                          , ("toml-only", [Codex], [codexAgents sc </> "toml-only"])
                          ]

  it "installs into $CLAUDE_CONFIG_DIR/agents/NAME" $
    withScene $ \sc -> do
      void (stdCat sc)
      let cfg = scRoot sc </> "claude-cfg"
      createDirectoryIfMissing True cfg
      let env = (bareEnv sc) {envClaudeConfigDir = Just cfg}
      _ <- installOk sc env (req ["official/code-reviewer"])
      filesIn (cfg </> "agents" </> "code-reviewer") `shouldReturn` ["LICENSE", "agent.md"]
      doesPathExist (home sc </> ".claude") `shouldReturn` False

  it "installs into $CODEX_HOME/agents/NAME" $
    withScene $ \sc -> do
      void (stdCat sc)
      let ch = scRoot sc </> "codex-home"
      createDirectoryIfMissing True ch
      let env = (bareEnv sc) {envCodexHome = Just ch}
      _ <- installOk sc env (req ["official/code-reviewer"])
      filesIn (ch </> "agents" </> "code-reviewer") `shouldReturn` ["LICENSE", "agent.toml"]
      doesPathExist (home sc </> ".codex") `shouldReturn` False
      doesPathExist (home sc </> ".agents" </> "skills" </> "code-reviewer") `shouldReturn` False

  it "creates the agents folder when it is missing" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      doesDirectoryExist (claudeAgents sc) `shouldReturn` False
      _ <- installOk sc env (req ["official/code-reviewer"])
      doesFileExist (claudeAgents sc </> "code-reviewer" </> "agent.md") `shouldReturn` True

  it "keeps skills and agents in their own folders" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer", "official/restate"])
      filesIn (claudeSkills sc </> "restate") `shouldReturn` ["LICENSE", "SKILL.md"]
      doesPathExist (claudeSkills sc </> "code-reviewer") `shouldReturn` False
      doesPathExist (claudeAgents sc </> "restate") `shouldReturn` False

  it "--tool installs into that tool only" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (onTool Codex ["official/code-reviewer"])
      doesPathExist (claudeAgents sc) `shouldReturn` False
      filesIn (codexAgents sc </> "code-reviewer") `shouldReturn` ["LICENSE", "agent.toml"]

  it "reports DoesntWorkWith for --tool with a tool the agent doesn't list" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      planProblems sc env (onTool Codex ["official/md-only"])
        `shouldReturn` [DoesntWorkWith "official/md-only" Codex]

  it "installs nothing for an agent that works only with a tool Pantry didn't find" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      probs sc env ["toml-only"] `shouldReturn` [NoTool "official/toml-only"]
      nothingInstalled sc

  it "reports NoTool for an agent that works only with cursor" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      probs sc env ["cursor-agent"] `shouldReturn` [NoTool "official/cursor-agent"]

contentsSpec :: Spec
contentsSpec = describe "what an agent's folder holds" $ do
  it "holds only the tool's agent file and LICENSE for a stored agent, unchanged" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      folderContents (agentFolder sc ClaudeCode "code-reviewer")
        `shouldReturn` Map.fromList [("LICENSE", mit), ("agent.md", agentMd "code-reviewer")]
      folderContents (agentFolder sc Codex "code-reviewer")
        `shouldReturn` Map.fromList [("LICENSE", mit), ("agent.toml", agentToml "code-reviewer")]

  it "copies nothing else from the entry's folder, such as other files" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      doesPathExist (agentFolder sc ClaudeCode "code-reviewer" </> "notes.md") `shouldReturn` False
      doesPathExist (agentFolder sc Codex "code-reviewer" </> "notes.md") `shouldReturn` False

  it "doesn't copy the other tool's file into a tool's folder" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      doesPathExist (agentFolder sc ClaudeCode "code-reviewer" </> "agent.toml") `shouldReturn` False
      doesPathExist (agentFolder sc Codex "code-reviewer" </> "agent.md") `shouldReturn` False

  it "installs a referenced agent folder's file for each tool, and nothing else" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/crew-reviewer"])
      folderContents (agentFolder sc ClaudeCode "crew-reviewer")
        `shouldReturn` Map.fromList [("LICENSE", "Crew license\n"), ("agent.md", agentMd "crew-reviewer")]
      folderContents (agentFolder sc Codex "crew-reviewer")
        `shouldReturn` Map.fromList [("LICENSE", "Crew license\n"), ("agent.toml", agentToml "crew-reviewer")]

  it "installs a single upstream .md file as agent.md, only its name changing" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/other"])
      folderContents (agentFolder sc ClaudeCode "other")
        `shouldReturn` Map.fromList [("LICENSE", "Root license\n"), ("agent.md", agentMd "other")]
      doesPathExist (codexAgents sc </> "other") `shouldReturn` False

  it "installs a single upstream .toml file as agent.toml" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/rb-toml"])
      folderContents (agentFolder sc Codex "rb-toml")
        `shouldReturn` Map.fromList [("LICENSE", "Root license\n"), ("agent.toml", agentToml "review-bot")]
      doesPathExist (claudeAgents sc </> "rb-toml") `shouldReturn` False

  it "installs under the entry's name, not the upstream file's name or source.name" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      filesIn (claudeAgents sc) `shouldReturn` ["rb-md/LICENSE", "rb-md/agent.md"]

  it "fetches the commit the entry names, not the newest upstream commit" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      readUtf8 (agentFolder sc ClaudeCode "rb-md" </> "agent.md") `shouldReturn` agentMd "review-bot"

  it "installs a single-file agent through the sources cache a second time" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      _ <- uninstallOk sc (ureq ["official/rb-md"])
      _ <- installOk sc env (req ["official/rb-md"])
      readUtf8 (agentFolder sc ClaudeCode "rb-md" </> "agent.md") `shouldReturn` agentMd "review-bot"

licenseSpec :: Spec
licenseSpec = describe "an agent's license" $ do
  it "copies the license of the folder that holds the agent file, as LICENSE" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/own-license"])
      -- SPEC GAP: the folder's license is LICENSE.md, and "Pantry copies
      -- the license file as LICENSE", so the folder holds agent.md and
      -- LICENSE only.
      folderContents (agentFolder sc ClaudeCode "own-license")
        `shouldReturn` Map.fromList [("LICENSE", "Own license\n"), ("agent.md", agentMd "own-license")]

  it "copies the nearest license above a single file, not a farther one" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/solo"])
      readUtf8 (agentFolder sc ClaudeCode "solo" </> "LICENSE") `shouldReturn` "Near license\n"

  it "copies the license from the repository's root for a single file in a folder" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      readUtf8 (agentFolder sc ClaudeCode "rb-md" </> "LICENSE") `shouldReturn` "Root license\n"

  it "copies the nearest license above a referenced folder" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/crew-reviewer"])
      readUtf8 (agentFolder sc ClaudeCode "crew-reviewer" </> "LICENSE") `shouldReturn` "Crew license\n"

  it "reports NoLicense, with source.path, when there is none up to the root" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      probs sc env ["lone"] `shouldReturn` [NoLicense "official/lone" "agents/lone.md"]
      nothingInstalled sc

  it "doesn't install an agent without a license, for any entry of the command" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      ps <- probs sc env ["lone", "code-reviewer"]
      ps `shouldBe` [NoLicense "official/lone" "agents/lone.md"]
      nothingInstalled sc

  it "records LICENSE among the installed files" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      [i] <- installOk sc env (req ["official/own-license"])
      Map.keys (installedFiles i) `shouldBe` ["LICENSE", "agent.md"]

-- ---------------------------------------------------------------------
-- Checks

checksSpec :: Spec
checksSpec = describe "checks that apply to every agent" $ do
  it "reports IsPlanned for a planned agent" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      probs sc env ["planned-agent"] `shouldReturn` [IsPlanned "official/planned-agent"]

  it "reports NotInstallable, with the type, for an entry that isn't a skill or an agent" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      probs sc env ["script-thing"] `shouldReturn` [NotInstallable "official/script-thing" Script]

  it "reports CantInstallInto for --tool cursor" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      planProblems sc env (onTool Cursor ["official/code-reviewer"])
        `shouldReturn` [CantInstallInto Cursor]

  it "reports a missing agent.toml for Codex, and none for Claude Code" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      ps <- probs sc env ["md-only-ref"]
      ps `shouldSatisfy` \xs -> [(n, f, t) | NoAgentFile n f t <- xs] == [("official/md-only-ref", "agent.toml", Codex)]
      length ps `shouldBe` 1
      nothingInstalled sc

  it "reports a missing agent.md for Claude Code, and none for Codex" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      probs sc env ["toml-only-ref"]
        `shouldReturn` [NoAgentFile "official/toml-only-ref" "agent.md" ClaudeCode]

  it "doesn't need the missing tool's file when --tool names the other tool" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (onTool ClaudeCode ["official/md-only-ref"])
      filesIn (agentFolder sc ClaudeCode "md-only-ref") `shouldReturn` ["LICENSE", "agent.md"]
      planProblems sc env (onTool Codex ["official/md-only-ref"])
        `shouldReturn` [NoAgentFile "official/md-only-ref" "agent.toml" Codex]

  it "doesn't need the missing file for a tool Pantry didn't find" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/md-only-ref"])
      filesIn (agentFolder sc ClaudeCode "md-only-ref") `shouldReturn` ["LICENSE", "agent.md"]

  it "reports NoAgentFile for an upstream folder with no agent file" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      probs sc env ["nofile"] `shouldReturn` [NoAgentFile "official/nofile" "agent.md" ClaudeCode]

  it "fails for a single file that isn't in the upstream repository" $
    withScene $ \sc -> do
      -- SPEC GAP: the docs don't say which problem this is, only that
      -- Pantry installs nothing.
      void (stdCat sc)
      env <- withClaudeOnly sc
      r <- planInstall (scDirs sc) env (req ["official/missing-file"])
      r `shouldSatisfy` isLeft
      nothingInstalled sc

  it "reports every problem of every entry together, and installs nothing" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      ps <- probs sc env ["planned-agent", "script-thing", "nofile", "code-reviewer", "mismatch-md"]
      [p | p <- ps, not (isMismatch p)]
        `shouldMatchList` [ IsPlanned "official/planned-agent"
                          , NotInstallable "official/script-thing" Script
                          , NoAgentFile "official/nofile" "agent.md" ClaudeCode
                          ]
      mismatches ps `shouldBe` [("official/mismatch-md", "other", "mismatch-md")]
      nothingInstalled sc
  where
    isMismatch = \case
      AgentNameMismatch {} -> True
      _ -> False

referencedChecksSpec :: Spec
referencedChecksSpec = describe "checks on a referenced agent's files" $ do
  describe "a file its tool doesn't load" $ do
    let bad' name = withScene $ \sc -> do
          void (stdCat sc)
          env <- withTools sc
          probs sc env [name]
    it "frontmatter not on the first line" $
      bad' "late-frontmatter"
        >>= (`shouldSatisfy` ((== [("official/late-frontmatter", ClaudeCode, FrontmatterNotFirst)]) . badFiles))
    it "unclosed frontmatter" $
      -- SPEC GAP: the haddock of FrontmatterNotFirst says it covers "no
      -- closing one".
      bad' "unclosed"
        >>= (`shouldSatisfy` ((== [("official/unclosed", ClaudeCode, FrontmatterNotFirst)]) . badFiles))
    it "frontmatter that isn't valid YAML" $
      bad' "bad-yaml"
        >>= (`shouldSatisfy` ((== [("official/bad-yaml", ClaudeCode, FrontmatterInvalid)]) . badFiles))
    it "a missing description" $
      bad' "no-description"
        >>= (`shouldSatisfy` ((== [("official/no-description", ClaudeCode, MissingField "description")]) . badFiles))
    it "invalid TOML, with the parser's message" $
      bad' "bad" >>= \ps -> case badFiles ps of
        [("official/bad", Codex, TomlInvalid m)] -> m `shouldSatisfy` (not . Text.null)
        other -> expectationFailure ("unexpected: " <> show other)
    it "a missing developer_instructions" $
      bad' "no-instructions"
        >>= (`shouldSatisfy` ((== [("official/no-instructions", Codex, MissingField "developer_instructions")]) . badFiles))
    it "reports only that problem, not a name mismatch too" $
      bad' "bad-yaml" >>= \ps -> do
        length ps `shouldBe` 1
        mismatches ps `shouldBe` []

  it "installs nothing when a file is bad, even for other entries" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      void (probs sc env ["bad-yaml", "code-reviewer"])
      nothingInstalled sc

  it "reports the file's tool only for the tool being installed into" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      -- An entry that lists both tools, with a good agent.md and a good
      -- agent.toml, installs; --tool narrows without adding problems.
      _ <- installOk sc env (onTool Codex ["official/crew-reviewer"])
      filesIn (agentFolder sc Codex "crew-reviewer") `shouldReturn` ["LICENSE", "agent.toml"]

  describe "the name inside the file" $ do
    it "must equal the entry's name when source.name isn't set" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withClaudeOnly sc
        ps <- probs sc env ["mismatch-md"]
        mismatches ps `shouldBe` [("official/mismatch-md", "other", "mismatch-md")]
        length ps `shouldBe` 1

    it "is accepted when it equals the entry's name" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/other"])
        doesFileExist (agentFolder sc ClaudeCode "other" </> "agent.md") `shouldReturn` True

    it "must equal source.name when it is set, and is accepted then" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withTools sc
        _ <- installOk sc env (req ["official/rb-md", "official/rb-toml"])
        doesFileExist (agentFolder sc ClaudeCode "rb-md" </> "agent.md") `shouldReturn` True
        doesFileExist (agentFolder sc Codex "rb-toml" </> "agent.toml") `shouldReturn` True

    it "is a mismatch against source.name even when it equals the entry's name" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withClaudeOnly sc
        -- The file sets "other", the entry is "other-renamed", and
        -- source.name says "review-bot".
        ps <- probs sc env ["other-renamed"]
        mismatches ps `shouldBe` [("official/other-renamed", "other", "review-bot")]

    it "is a mismatch when source.name is set to a name the file doesn't have" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withTools sc
        ps <- probs sc env ["wrong-src-name"]
        mismatches ps `shouldBe` [("official/wrong-src-name", "review-bot", "bogus")]

    it "uses source.name, not the entry's name, as the expected name" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withClaudeOnly sc
        -- The entry crew-reviewer-2 would match nothing; source.name
        -- "crew-reviewer" matches both files.
        _ <- installOk sc env (req ["official/crew-reviewer-2"])
        doesFileExist (agentFolder sc ClaudeCode "crew-reviewer-2" </> "agent.md") `shouldReturn` True

    it "is checked in every file the install uses, naming the file" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withTools sc
        ps <- probs sc env ["crew-x"]
        [(n, f, found, want) | AgentNameMismatch n f found want <- ps]
          `shouldMatchList` [ ("official/crew-x", "agent.md", "crew-reviewer", "crew-x")
                            , ("official/crew-x", "agent.toml", "crew-reviewer", "crew-x")
                            ]

    it "is checked only for the tool being installed into" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withTools sc
        ps <- planProblems sc env (onTool Codex ["official/crew-x"])
        [f | AgentNameMismatch _ f _ _ <- ps] `shouldBe` ["agent.toml"]

    it "installs nothing for any entry when one name is wrong" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withClaudeOnly sc
        _ <- probs sc env ["mismatch-md", "code-reviewer"]
        nothingInstalled sc

    it "two entries with the same source.name install under their own names" $
      withScene $ \sc -> do
        void (stdCat sc)
        env <- withClaudeOnly sc
        _ <- installOk sc env (req ["official/shared", "official/shared-two"])
        filesIn (claudeAgents sc)
          `shouldReturn` ["shared-two/LICENSE", "shared-two/agent.md", "shared/LICENSE", "shared/agent.md"]

  describe "symlinks" $ do
    let linked links = \sc -> do
          (dir, commit) <-
            agLinkedRepo
              sc
              "agent-links"
              [ ("LICENSE", mit)
              , ("agents/real/agent.md", agentMd "linky")
              , ("agents/other.md", agentMd "linky")
              ]
              links
          void (addRaw sc "official" [plainA (refAgent (Up dir commit) ["claude-code"] "linky" "agents/real")] [])
    it "reports HasSymlink for a symlink in the upstream folder" $
      withScene $ \sc -> do
        linked [("agents/real/extra.md", "agent.md")] sc
        env <- withClaudeOnly sc
        probs sc env ["linky"] `shouldReturn` [HasSymlink "official/linky" "extra.md"]
        nothingInstalled sc

    it "reports HasSymlink when agent.md itself is a symlink" $
      withScene $ \sc -> do
        (dir, commit) <-
          agLinkedRepo
            sc
            "agent-links-2"
            [("LICENSE", mit), ("agents/real/target.md", agentMd "linky")]
            [("agents/real/agent.md", "target.md")]
        void (addRaw sc "official" [plainA (refAgent (Up dir commit) ["claude-code"] "linky" "agents/real")] [])
        env <- withClaudeOnly sc
        ps <- probs sc env ["linky"]
        ps `shouldSatisfy` \xs -> not (null [() | HasSymlink "official/linky" _ <- xs])
        nothingInstalled sc

    it "reports HasSymlink when source.path is a symlink to a file" $
      withScene $ \sc -> do
        (dir, commit) <-
          agLinkedRepo
            sc
            "agent-links-3"
            [("LICENSE", mit), ("agents/real.md", agentMd "linky")]
            [("agents/alias.md", "real.md")]
        void (addRaw sc "official" [plainA (refAgent (Up dir commit) ["claude-code"] "linky" "agents/alias.md")] [])
        env <- withClaudeOnly sc
        ps <- probs sc env ["linky"]
        ps `shouldSatisfy` \xs -> not (null [() | HasSymlink "official/linky" _ <- xs])
        nothingInstalled sc

    it "reports HasSymlink when source.path goes through a symlinked folder" $
      withScene $ \sc -> do
        (dir, commit) <-
          agLinkedRepo
            sc
            "agent-links-4"
            [("LICENSE", mit), ("real/linky/agent.md", agentMd "linky")]
            [("agents", "real")]
        void (addRaw sc "official" [plainA (refAgent (Up dir commit) ["claude-code"] "linky" "agents/linky")] [])
        env <- withClaudeOnly sc
        probs sc env ["linky"] `shouldReturn` [HasSymlink "official/linky" "agents/linky"]
        nothingInstalled sc

-- | A repo like 'mkRepo', then symlinks @(link, target)@ committed on top.
agLinkedRepo :: Sc -> FilePath -> [(FilePath, Text)] -> [(FilePath, FilePath)] -> IO (FilePath, Text)
agLinkedRepo sc name files links = do
  (dir, _) <- mkRepo sc name files
  forM_ links $ \(link, target) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> link))
    createFileLink target (dir </> link)
  void (git dir ["add", "-A"])
  void (git dir ["commit", "-q", "-m", "links"])
  commit <- Text.strip . Text.pack <$> git dir ["rev-parse", "HEAD"]
  pure (dir, commit)

-- ---------------------------------------------------------------------

requiresSpec :: Spec
requiresSpec = describe "requires on an agent" $ do
  it "reports MissingRequires when the required agent isn't installed" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      probs sc env ["needs-reviewer"]
        `shouldReturn` [MissingRequires "official/needs-reviewer" (Just ClaudeCode) ["code-reviewer"]]
      nothingInstalled sc

  it "reports one problem per tool when both tools lack the required entry" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      probs sc env ["needs-reviewer"]
        >>= (`shouldMatchList`
              [ MissingRequires "official/needs-reviewer" (Just ClaudeCode) ["code-reviewer"]
              , MissingRequires "official/needs-reviewer" (Just Codex) ["code-reviewer"]
              ])

  it "is satisfied by the required entry named in the same command" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/needs-reviewer", "official/code-reviewer"])
      filesIn (agentFolder sc ClaudeCode "needs-reviewer") `shouldReturn` ["LICENSE", "agent.md"]
      filesIn (agentFolder sc Codex "needs-reviewer") `shouldReturn` ["LICENSE", "agent.toml"]

  it "is satisfied by the required entry installed earlier for the same tool" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- installOk sc env (req ["official/needs-reviewer"])
      doesFileExist (agentFolder sc Codex "needs-reviewer" </> "agent.toml") `shouldReturn` True

  it "isn't satisfied for a tool the required entry isn't installed for" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (onTool ClaudeCode ["official/code-reviewer"])
      probs sc env ["needs-reviewer"]
        `shouldReturn` [MissingRequires "official/needs-reviewer" (Just Codex) ["code-reviewer"]]

  it "is satisfied by a skill the agent requires, once installed for the tool" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      probs sc env ["needs-skill"]
        `shouldReturn` [MissingRequires "official/needs-skill" (Just ClaudeCode) ["restate"]]
      _ <- installOk sc env (req ["official/restate"])
      _ <- installOk sc env (req ["official/needs-skill"])
      doesFileExist (agentFolder sc ClaudeCode "needs-skill" </> "agent.md") `shouldReturn` True

  it "doesn't count required entries that are planned or aren't skills or agents" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/needs-loose"])
      doesFileExist (agentFolder sc ClaudeCode "needs-loose" </> "agent.md") `shouldReturn` True

  it "applies to a skill that requires an agent" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      probs sc env ["skill-needs-agent"]
        `shouldReturn` [MissingRequires "official/skill-needs-agent" (Just ClaudeCode) ["code-reviewer"]]
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- installOk sc env (req ["official/skill-needs-agent"])
      doesFileExist (claudeSkills sc </> "skill-needs-agent" </> "SKILL.md") `shouldReturn` True

foldersSpec :: Spec
foldersSpec = describe "the target folder of an agent" $ do
  it "reports FolderNotOurs for a folder Pantry didn't install" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      let folder = agentFolder sc ClaudeCode "code-reviewer"
      createDirectoryIfMissing True folder
      writeUtf8 (folder </> "mine.md") "mine\n"
      probs sc env ["code-reviewer"] `shouldReturn` [FolderNotOurs folder]
      readUtf8 (folder </> "mine.md") `shouldReturn` "mine\n"

  it "--force replaces a folder Pantry didn't install, leaving only the agent's files" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      let folder = agentFolder sc ClaudeCode "code-reviewer"
      createDirectoryIfMissing True folder
      writeUtf8 (folder </> "mine.md") "mine\n"
      _ <- installOk sc env (forced ["official/code-reviewer"])
      filesIn folder `shouldReturn` ["LICENSE", "agent.md"]

  it "reports FolderChanged when an installed agent's file was edited" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      let folder = agentFolder sc ClaudeCode "code-reviewer"
      writeUtf8 (folder </> "agent.md") "edited\n"
      probs sc env ["code-reviewer"] `shouldReturn` [FolderChanged folder]
      _ <- installOk sc env (forced ["official/code-reviewer"])
      readUtf8 (folder </> "agent.md") `shouldReturn` agentMd "code-reviewer"

  it "reports FolderChanged when a file was added to an installed agent's folder" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      let folder = agentFolder sc ClaudeCode "code-reviewer"
      writeUtf8 (folder </> "extra.md") "extra\n"
      probs sc env ["code-reviewer"] `shouldReturn` [FolderChanged folder]

  it "installs over an unchanged install of the same agent" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- installOk sc env (req ["official/code-reviewer"])
      filesIn (agentFolder sc ClaudeCode "code-reviewer") `shouldReturn` ["LICENSE", "agent.md"]
      length <$> readInstalls (scDirs sc) `shouldReturn` 1

  it "reports OtherCatalogFolder for an agent of the same name from another catalog" $
    withScene $ \sc -> do
      void (stdCat sc)
      void (addRaw sc "second" [plainA (agentFor ["claude-code"] "code-reviewer")] (storedAgentFiles "code-reviewer" [ClaudeCode]))
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      planProblems sc env (req ["second/code-reviewer"])
        `shouldReturn` [OtherCatalogFolder (agentFolder sc ClaudeCode "code-reviewer") "official/code-reviewer"]

  it "installs neither of two agents with one name from different catalogs" $
    withScene $ \sc -> do
      void (stdCat sc)
      void (addRaw sc "second" [plainA (agentFor ["claude-code"] "code-reviewer")] (storedAgentFiles "code-reviewer" [ClaudeCode]))
      env <- withClaudeOnly sc
      ps <- planProblems sc env (req ["official/code-reviewer", "second/code-reviewer"])
      ps `shouldSatisfy` (not . null)
      nothingInstalled sc

  it "installs the agent once when it is named twice" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      (_, items) <- planOk sc env (req ["code-reviewer", "official/code-reviewer"])
      map itemName items `shouldBe` ["code-reviewer"]

  it "doesn't treat a skill folder of the same name as the agent's folder" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      let skillFolder = claudeSkills sc </> "code-reviewer"
      createDirectoryIfMissing True skillFolder
      writeUtf8 (skillFolder </> "SKILL.md") "mine\n"
      _ <- installOk sc env (req ["official/code-reviewer"])
      readUtf8 (skillFolder </> "SKILL.md") `shouldReturn` "mine\n"

-- ---------------------------------------------------------------------

renderSpec :: Spec
renderSpec = describe "renderPlan for agents" $ do
  let plan sc env names = renderPlan . snd <$> planOk sc env (req names)

  it "renders a stored agent like a stored skill, with the agents folders" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withTools sc
      out <- plan sc env ["official/code-reviewer"]
      out
        `shouldBe` Text.unlines
          [ "install official/code-reviewer"
          , "  from: the catalog official at " <> Text.take 7 (asCommit std) <> ", components/code-reviewer"
          , "  into: " <> Text.pack (claudeAgents sc </> "code-reviewer") <> " (claude-code)"
          , "        " <> Text.pack (codexAgents sc </> "code-reviewer") <> " (codex)"
          ]

  it "adds an agent name line when source.name differs from the entry's name" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withClaudeOnly sc
      out <- plan sc env ["official/rb-md"]
      -- SPEC GAP: the line is indented like the others, and follows the
      -- into lines.
      out
        `shouldBe` Text.unlines
          [ "install official/rb-md"
          , "  from: " <> upstreamUrl (upDir (asUp std)) <> " agents/review-bot.md at " <> Text.take 7 (upC1 (asUp std))
          , "  into: " <> Text.pack (claudeAgents sc </> "rb-md") <> " (claude-code)"
          , "  agent name: review-bot"
          ]

  it "shows the agent name for a Codex single file too" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      out <- plan sc env ["official/rb-toml"]
      out `shouldSatisfy` Text.isInfixOf "  agent name: review-bot\n"

  it "shows the agent name for a folder whose entry sets source.name" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      out <- plan sc env ["official/crew-reviewer-2"]
      out `shouldSatisfy` Text.isInfixOf "agent name: crew-reviewer"

  it "has no agent name line when the entry sets no source.name" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      out <- plan sc env ["official/other", "official/code-reviewer", "official/crew-reviewer"]
      out `shouldSatisfy` (not . Text.isInfixOf "agent name:")

  it "has no agent name line for a source.name equal to the entry's name" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      out <- plan sc env ["official/shared"]
      -- The entry shared has source.name shared.
      out `shouldSatisfy` (not . Text.isInfixOf "agent name:")

  it "puts the agent name line in the entry's own block" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      out <- plan sc env ["official/code-reviewer", "official/rb-md"]
      let (earlier, later) = Text.breakOn "install official/rb-md" out
      earlier `shouldSatisfy` (not . Text.isInfixOf "agent name:")
      later `shouldSatisfy` Text.isInfixOf "agent name: review-bot"

-- ---------------------------------------------------------------------

recordSpec :: Spec
recordSpec = describe "the install record of an agent" $ do
  it "records type agent, one install per tool, with hashes of the installed files" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withTools sc
      installed <- installOk sc env (req ["official/code-reviewer"])
      md5 <- shaOfText (agentMd "code-reviewer")
      toml <- shaOfText (agentToml "code-reviewer")
      installed
        `shouldMatchList` [ Installed
                              "code-reviewer"
                              "official"
                              (Just (asCommit std))
                              (Just ClaudeCode)
                              (claudeAgents sc </> "code-reviewer")
                              (Map.fromList [("LICENSE", shaMit), ("agent.md", md5)])
                              Nothing
                              Agent
                              Nothing
                              Nothing
                              Nothing
                          , Installed
                              "code-reviewer"
                              "official"
                              (Just (asCommit std))
                              (Just Codex)
                              (codexAgents sc </> "code-reviewer")
                              (Map.fromList [("LICENSE", shaMit), ("agent.toml", toml)])
                              Nothing
                              Agent
                              Nothing
                              Nothing
                              Nothing
                          ]

  it "records the source commit of a referenced agent" $
    withScene $ \sc -> do
      std <- stdCat sc
      env <- withClaudeOnly sc
      [i] <- installOk sc env (req ["official/rb-md"])
      installedSourceCommit i `shouldBe` Just (upC1 (asUp std))
      installedType i `shouldBe` Agent
      Map.keys (installedFiles i) `shouldBe` ["LICENSE", "agent.md"]

  it "records type skill for a skill" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      installed <- installOk sc env (req ["official/restate"])
      map installedType installed `shouldBe` [Skill]

  it "reads back what runInstall returned" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      installed <- installOk sc env (req ["official/code-reviewer", "official/restate", "official/rb-md"])
      readInstalls (scDirs sc) >>= (`shouldMatchList` installed)

  it "writes type: agent to the install record file" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      record <- readUtf8 (installRecordFile (scDirs sc))
      record `shouldSatisfy` Text.isInfixOf "type: agent"
      record `shouldSatisfy` (not . Text.isInfixOf "type: skill")

  it "writes type: skill for a skill" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/restate"])
      record <- readUtf8 (installRecordFile (scDirs sc))
      record `shouldSatisfy` Text.isInfixOf "type: skill"

  it "reads a record written by hand with type: agent" $
    withScene $ \sc -> do
      let hash = Text.replicate 64 "a"
      writeRecord sc
        [ "  - entry: reviewer"
        , "    type: agent"
        , "    catalog: official"
        , "    tool: codex"
        , "    folder: /home/you/.codex/agents/reviewer"
        , "    files:"
        , "      LICENSE: " <> hash
        , "      agent.toml: " <> hash
        ]
      readInstalls (scDirs sc)
        `shouldReturn` [ Installed
                           "reviewer"
                           "official"
                           Nothing
                           (Just Codex)
                           "/home/you/.codex/agents/reviewer"
                           (Map.fromList [("LICENSE", hash), ("agent.toml", hash)])
                           Nothing
                           Agent
                           Nothing
                           Nothing
                           Nothing
                       ]

  it "reads a record without type as a skill" $
    withScene $ \sc -> do
      let hash = Text.replicate 64 "b"
      writeRecord sc
        [ "  - entry: restate"
        , "    catalog: official"
        , "    tool: claude-code"
        , "    folder: /home/you/.claude/skills/restate"
        , "    files:"
        , "      SKILL.md: " <> hash
        ]
      map installedType <$> readInstalls (scDirs sc) `shouldReturn` [Skill]

  it "reads each record's own type when the record mixes them" $
    withScene $ \sc -> do
      let hash = Text.replicate 64 "c"
      writeRecord sc
        [ "  - entry: old"
        , "    catalog: official"
        , "    tool: claude-code"
        , "    folder: /home/you/.claude/skills/old"
        , "    files:"
        , "      SKILL.md: " <> hash
        , "  - entry: new"
        , "    type: agent"
        , "    catalog: official"
        , "    tool: claude-code"
        , "    folder: /home/you/.claude/agents/new"
        , "    files:"
        , "      agent.md: " <> hash
        , "  - entry: newer"
        , "    type: skill"
        , "    catalog: official"
        , "    tool: claude-code"
        , "    folder: /home/you/.claude/skills/newer"
        , "    files:"
        , "      SKILL.md: " <> hash
        ]
      map (\i -> (installedEntry i, installedType i)) <$> readInstalls (scDirs sc)
        `shouldReturn` [("old", Skill), ("new", Agent), ("newer", Skill)]

  it "keeps a record without type as a skill after another install rewrites the file" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      let hash = Text.replicate 64 "d"
      writeRecord sc
        [ "  - entry: old"
        , "    catalog: elsewhere"
        , "    tool: claude-code"
        , "    folder: /home/you/.claude/skills/old"
        , "    files:"
        , "      SKILL.md: " <> hash
        ]
      _ <- installOk sc env (req ["official/code-reviewer"])
      is <- readInstalls (scDirs sc)
      [(installedEntry i, installedType i) | i <- is]
        `shouldMatchList` [("old", Skill), ("code-reviewer", Agent)]

writeRecord :: Sc -> [Text] -> IO ()
writeRecord sc entries = do
  createDirectoryIfMissing True (takeDirectory (installRecordFile (scDirs sc)))
  writeUtf8 (installRecordFile (scDirs sc)) (Text.unlines (["format: 1", "installs:"] <> entries))

-- ---------------------------------------------------------------------

uninstallSpec :: Spec
uninstallSpec = describe "uninstall of an agent" $ do
  it "removes the agent's folder in every tool and its records" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      uninstallOk sc (ureq ["official/code-reviewer"]) >>= \case
        [Uninstalled n tools _] -> do
          n `shouldBe` "official/code-reviewer"
          tools `shouldMatchList` [ClaudeCode, Codex]
        other -> expectationFailure ("unexpected: " <> show other)
      doesPathExist (agentFolder sc ClaudeCode "code-reviewer") `shouldReturn` False
      doesPathExist (agentFolder sc Codex "code-reviewer") `shouldReturn` False
      readInstalls (scDirs sc) `shouldReturn` []

  it "removes a single-file agent's folder" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/rb-md"])
      _ <- uninstallOk sc (ureq ["rb-md"])
      doesPathExist (agentFolder sc ClaudeCode "rb-md") `shouldReturn` False

  it "--tool removes only that tool's folder and record" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withTools sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      _ <- uninstallOk sc (UninstallRequest ["official/code-reviewer"] (Just Codex) False)
      doesPathExist (agentFolder sc Codex "code-reviewer") `shouldReturn` False
      filesIn (agentFolder sc ClaudeCode "code-reviewer") `shouldReturn` ["LICENSE", "agent.md"]
      map installedTool <$> readInstalls (scDirs sc) `shouldReturn` [Just ClaudeCode]

  it "removes only what it installed, leaving other agents in the folder" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      let mine = claudeAgents sc </> "mine.md"
      writeUtf8 mine "---\nname: mine\ndescription: d\n---\n"
      _ <- uninstallOk sc (ureq ["code-reviewer"])
      doesFileExist mine `shouldReturn` True

  it "doesn't delete a folder whose agent file was edited, and lists the change" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      let folder = agentFolder sc ClaudeCode "code-reviewer"
      writeUtf8 (folder </> "agent.md") "edited\n"
      uninstallProblems sc (ureq ["code-reviewer"])
        `shouldReturn` [FolderDiffers folder [FileChanged "agent.md"]]
      doesFileExist (folder </> "agent.md") `shouldReturn` True
      length <$> readInstalls (scDirs sc) `shouldReturn` 1

  it "lists a changed file and an added file, sorted by path" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      let folder = agentFolder sc ClaudeCode "code-reviewer"
      writeUtf8 (folder </> "added.md") "x\n"
      writeUtf8 (folder </> "LICENSE") "changed license\n"
      uninstallProblems sc (ureq ["code-reviewer"])
        `shouldReturn` [FolderDiffers folder [FileChanged "LICENSE", FileAdded "added.md"]]

  it "--force deletes the folder anyway" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      let folder = agentFolder sc ClaudeCode "code-reviewer"
      writeUtf8 (folder </> "agent.md") "edited\n"
      _ <- uninstallOk sc (UninstallRequest ["code-reviewer"] Nothing True)
      doesPathExist folder `shouldReturn` False

  it "works after the catalog was removed" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer"])
      removeCatalog (scDirs sc) "official" `shouldReturn` Right ()
      r <- uninstallOk sc (ureq ["official/code-reviewer"])
      r `shouldBe` [Uninstalled "official/code-reviewer" [ClaudeCode] Nothing]
      doesPathExist (agentFolder sc ClaudeCode "code-reviewer") `shouldReturn` False

  it "uninstalling an agent leaves a skill of the same entry set alone" $
    withScene $ \sc -> do
      void (stdCat sc)
      env <- withClaudeOnly sc
      _ <- installOk sc env (req ["official/code-reviewer", "official/restate"])
      _ <- uninstallOk sc (ureq ["code-reviewer"])
      doesFileExist (claudeSkills sc </> "restate" </> "SKILL.md") `shouldReturn` True
      map installedEntry <$> readInstalls (scDirs sc) `shouldReturn` ["restate"]
