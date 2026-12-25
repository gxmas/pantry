-- | Tests for the @pantry validate@ rules on agents, written from
-- docs/catalog-format.md ("Entry fields", "Agent files") and
-- docs/write-a-catalog.md ("Add an agent"): the files of a stored agent
-- match its @works_with@, each loads in its tool, its @name@ is the
-- entry's, and a referenced agent whose @source.path@ names a file has the
-- one matching tool.
--
-- Fixtures are built at runtime in scratch directories. Only whether a
-- problem is reported is checked, never its message.
module Pantry.ValidateAgentSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Validate (validateDir)
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , createDirectoryLink
  , createFileLink
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tempDir <- getTemporaryDirectory
        (file, handle) <- openTempFile tempDir "pantry-validate-agent"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

mit :: Text
mit = "MIT License\n"

agentMd, agentToml :: Text -> Text
agentMd n = "---\nname: " <> n <> "\ndescription: About " <> n <> ".\n---\nBody.\n"
agentToml n =
  Text.unlines
    ["name = \"" <> n <> "\"", "description = \"d\"", "developer_instructions = \"i\""]

-- | A stored agent entry at @components/NAME@ with this @works_with@.
stored :: Text -> [Text] -> Text
stored name tools =
  Text.unlines
    [ "  - name: " <> name
    , "    type: agent"
    , "    category: workflow"
    , "    path: components/" <> name
    , "    status: ready"
    , "    works_with: [" <> Text.intercalate ", " tools <> "]"
    , "    invocation: manual"
    , "    description: About " <> name <> "."
    ]

-- | A referenced entry of this type, with this @source.path@.
referenced :: Text -> Text -> Text -> [Text] -> Text
referenced ty name path tools =
  Text.unlines
    [ "  - name: " <> name
    , "    type: " <> ty
    , "    category: workflow"
    , "    status: ready"
    , "    works_with: [" <> Text.intercalate ", " tools <> "]"
    , "    invocation: manual"
    , "    description: About " <> name <> "."
    , "    source:"
    , "      license: MIT"
    , "      repo: https://example.com/up"
    , "      path: " <> path
    , "      commit: 37a77f767cd0a409a746e00bff005f6a9166d218"
    ]

-- | Builds a catalog with these entry blocks and files, runs @setup@ on
-- its directory, and returns whether validation reported a problem.
validateWith :: [Text] -> [(FilePath, Text)] -> (FilePath -> IO ()) -> IO Bool
validateWith blocks files setup = withScratch $ \dir -> do
  writeUtf8 (dir </> "catalog.yaml") $
    Text.unlines $
      ["format: 1", "categories:", "  workflow: Shape how work flows.", "components:"]
        <> concatMap Text.lines blocks
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> file))
    writeUtf8 (dir </> file) contents
  setup dir
  not . null <$> validateDir dir

hasProblems :: [Text] -> [(FilePath, Text)] -> IO Bool
hasProblems blocks files = validateWith blocks files (const (pure ()))

-- | The files of agent @foo@: a license and the given agent files.
foo :: [(FilePath, Text)] -> [(FilePath, Text)]
foo files = ("components/foo/LICENSE", mit) : [("components/foo" </> f, c) | (f, c) <- files]

okMd, okToml :: (FilePath, Text)
okMd = ("agent.md", agentMd "foo")
okToml = ("agent.toml", agentToml "foo")

bad :: Text -> Text
bad n = "---\nname: " <> n <> "\n---\nBody\n"

spec :: Spec
spec = describe "validate: agents" $ do
  storedValid
  storedFilesMatchWorksWith
  storedFilesLoad
  storedNames
  storedLicenseAndSymlinks
  referencedWorksWith

storedValid :: Spec
storedValid = describe "valid stored agents" $ do
  it "both tools, with both files" $
    hasProblems [stored "foo" ["claude-code", "codex"]] (foo [okMd, okToml]) `shouldReturn` False

  it "Claude Code only, with agent.md" $
    hasProblems [stored "foo" ["claude-code"]] (foo [okMd]) `shouldReturn` False

  it "Codex only, with agent.toml" $
    hasProblems [stored "foo" ["codex"]] (foo [okToml]) `shouldReturn` False

  it "a quoted name in each file" $
    hasProblems
      [stored "foo" ["claude-code", "codex"]]
      (foo [("agent.md", "---\nname: \"foo\"\ndescription: d\n---\n"), ("agent.toml", agentToml "foo")])
      `shouldReturn` False

  it "extra fields in each file" $
    hasProblems
      [stored "foo" ["claude-code", "codex"]]
      ( foo
          [ ("agent.md", "---\nname: foo\ndescription: d\nmodel: sonnet\n---\nBody\n")
          , ("agent.toml", agentToml "foo" <> "model = \"gpt-5\"\n")
          ]
      )
      `shouldReturn` False

  it "works_with that also lists cursor, which has no file" $
    -- SPEC GAP: only claude-code and codex have agent files, so cursor in
    -- works_with asks for none.
    hasProblems [stored "foo" ["claude-code", "cursor"]] (foo [okMd]) `shouldReturn` False

  it "an extra file that isn't an agent file" $
    -- SPEC GAP: "agent.md is there exactly when ..." says nothing about
    -- other files, so they aren't a problem.
    hasProblems [stored "foo" ["claude-code"]] (foo [okMd, ("notes.md", "Notes.\n")]) `shouldReturn` False

  it "a name with digits and hyphens" $
    hasProblems
      [stored "code-reviewer-2" ["claude-code"]]
      [ ("components/code-reviewer-2/LICENSE", mit)
      , ("components/code-reviewer-2/agent.md", agentMd "code-reviewer-2")
      ]
      `shouldReturn` False

storedFilesMatchWorksWith :: Spec
storedFilesMatchWorksWith = describe "agent files match works_with, both ways" $ do
  it "reports a missing agent.md when works_with lists claude-code" $
    hasProblems [stored "foo" ["claude-code"]] (foo [("notes.md", "x\n")]) `shouldReturn` True

  it "reports a missing agent.toml when works_with lists codex" $
    hasProblems [stored "foo" ["codex"]] (foo [("notes.md", "x\n")]) `shouldReturn` True

  it "reports a missing agent.toml when both tools are listed and only agent.md exists" $
    hasProblems [stored "foo" ["claude-code", "codex"]] (foo [okMd]) `shouldReturn` True

  it "reports a missing agent.md when both tools are listed and only agent.toml exists" $
    hasProblems [stored "foo" ["claude-code", "codex"]] (foo [okToml]) `shouldReturn` True

  it "reports an agent.toml that works_with doesn't ask for" $
    hasProblems [stored "foo" ["claude-code"]] (foo [okMd, okToml]) `shouldReturn` True

  it "reports an agent.md that works_with doesn't ask for" $
    hasProblems [stored "foo" ["codex"]] (foo [okMd, okToml]) `shouldReturn` True

  it "reports an agent.md when works_with lists only codex, even without agent.toml" $
    hasProblems [stored "foo" ["codex"]] (foo [okMd]) `shouldReturn` True

  it "reports a folder with a license and no agent file at all" $
    hasProblems [stored "foo" ["claude-code", "codex"]] (foo []) `shouldReturn` True

  it "doesn't count a folder named agent.md as the file" $
    hasProblems
      [stored "foo" ["claude-code"]]
      (foo [("agent.md/inner.txt", "x\n")])
      `shouldReturn` True

  it "doesn't accept the file under another name" $
    hasProblems [stored "foo" ["claude-code"]] (foo [("foo.md", agentMd "foo")]) `shouldReturn` True

storedFilesLoad :: Spec
storedFilesLoad = describe "each agent file must load in its tool" $ do
  let claude content = hasProblems [stored "foo" ["claude-code"]] (foo [("agent.md", content)])
      codex content = hasProblems [stored "foo" ["codex"]] (foo [("agent.toml", content)])

  describe "agent.md" $ do
    it "frontmatter not on the first line" $
      claude ("\n" <> agentMd "foo") `shouldReturn` True
    it "no frontmatter" $
      claude "# Foo\nJust text.\n" `shouldReturn` True
    it "an empty file" $
      claude "" `shouldReturn` True
    it "unclosed frontmatter" $
      claude "---\nname: foo\ndescription: d\nBody\n" `shouldReturn` True
    it "invalid YAML in the frontmatter" $
      claude "---\nname: [oops\ndescription: d\n---\nBody\n" `shouldReturn` True
    it "no name" $
      claude "---\ndescription: d\n---\nBody\n" `shouldReturn` True
    it "no description" $
      claude (bad "foo") `shouldReturn` True
    it "an empty description" $
      claude "---\nname: foo\ndescription: \"\"\n---\nBody\n" `shouldReturn` True
    it "a description that isn't a string" $
      claude "---\nname: foo\ndescription: [a]\n---\nBody\n" `shouldReturn` True

  describe "agent.toml" $ do
    it "invalid TOML" $
      codex "name = \n" `shouldReturn` True
    it "an empty file" $
      codex "" `shouldReturn` True
    it "no name" $
      codex "description = \"d\"\ndeveloper_instructions = \"i\"\n" `shouldReturn` True
    it "no description" $
      codex "name = \"foo\"\ndeveloper_instructions = \"i\"\n" `shouldReturn` True
    it "no developer_instructions" $
      codex "name = \"foo\"\ndescription = \"d\"\n" `shouldReturn` True
    it "an empty developer_instructions" $
      codex "name = \"foo\"\ndescription = \"d\"\ndeveloper_instructions = \"\"\n" `shouldReturn` True
    it "a developer_instructions that isn't a string" $
      codex "name = \"foo\"\ndescription = \"d\"\ndeveloper_instructions = 5\n" `shouldReturn` True
    it "a Claude Code file named agent.toml" $
      codex (agentMd "foo") `shouldReturn` True

  it "checks both files when both are listed, and one is bad" $
    hasProblems
      [stored "foo" ["claude-code", "codex"]]
      (foo [okMd, ("agent.toml", "name = \"foo\"\n")])
      `shouldReturn` True

storedNames :: Spec
storedNames = describe "the name in each file equals the entry's" $ do
  it "reports an agent.md that sets another name" $
    hasProblems [stored "foo" ["claude-code"]] (foo [("agent.md", agentMd "bar")]) `shouldReturn` True

  it "reports an agent.toml that sets another name" $
    hasProblems [stored "foo" ["codex"]] (foo [("agent.toml", agentToml "bar")]) `shouldReturn` True

  it "reports a mismatch in agent.toml even when agent.md is right" $
    hasProblems
      [stored "foo" ["claude-code", "codex"]]
      (foo [okMd, ("agent.toml", agentToml "bar")])
      `shouldReturn` True

  it "reports a mismatch in agent.md even when agent.toml is right" $
    hasProblems
      [stored "foo" ["claude-code", "codex"]]
      (foo [("agent.md", agentMd "bar"), okToml])
      `shouldReturn` True

  it "compares names exactly, so a different case is a mismatch" $
    hasProblems [stored "foo" ["claude-code"]] (foo [("agent.md", agentMd "Foo")]) `shouldReturn` True

  it "reports a name that only has extra characters" $
    hasProblems [stored "foo" ["codex"]] (foo [("agent.toml", agentToml "foo-2")]) `shouldReturn` True

  it "reports a stored agent whose file sets the name of another entry" $
    hasProblems
      [stored "foo" ["claude-code"], stored "bar" ["claude-code"]]
      ( foo [okMd]
          <> [ ("components/bar/LICENSE", mit)
             , ("components/bar/agent.md", agentMd "foo")
             ]
      )
      `shouldReturn` True

storedLicenseAndSymlinks :: Spec
storedLicenseAndSymlinks = describe "LICENSE and symlinks, as for other stored entries" $ do
  it "reports a stored agent with no LICENSE" $
    hasProblems [stored "foo" ["claude-code"]] [("components/foo/agent.md", agentMd "foo")]
      `shouldReturn` True

  it "doesn't accept a license in the catalog's root instead" $
    -- SPEC GAP: "It must hold a LICENSE file" names the entry's folder.
    hasProblems
      [stored "foo" ["claude-code"]]
      [("LICENSE", mit), ("components/foo/agent.md", agentMd "foo")]
      `shouldReturn` True

  it "reports a symlink inside the agent's folder" $
    validateWith
      [stored "foo" ["claude-code"]]
      (foo [okMd])
      (\dir -> createFileLink "agent.md" (dir </> "components" </> "foo" </> "link.md"))
      `shouldReturn` True

  it "reports an agent.md that is a symlink" $
    validateWith
      [stored "foo" ["claude-code"]]
      ( [ ("components/foo/LICENSE", mit)
        , ("elsewhere/agent.md", agentMd "foo")
        ]
      )
      (\dir -> createFileLink (".." </> ".." </> "elsewhere" </> "agent.md") (dir </> "components" </> "foo" </> "agent.md"))
      `shouldReturn` True

  it "reports a LICENSE that is a symlink" $
    validateWith
      [stored "foo" ["claude-code"]]
      [("components/foo/agent.md", agentMd "foo"), ("elsewhere/LICENSE", mit)]
      (\dir -> createFileLink (".." </> ".." </> "elsewhere" </> "LICENSE") (dir </> "components" </> "foo" </> "LICENSE"))
      `shouldReturn` True

  it "reports a symlinked subfolder in the agent's folder" $
    validateWith
      [stored "foo" ["claude-code"]]
      (foo [okMd] <> [("elsewhere/x.txt", "x\n")])
      (\dir -> createDirectoryLink (".." </> ".." </> "elsewhere") (dir </> "components" </> "foo" </> "sub"))
      `shouldReturn` True

referencedWorksWith :: Spec
referencedWorksWith = describe "a referenced agent whose source.path names a file" $ do
  let agent = referenced "agent"
      check name path tools = hasProblems [agent name path tools] []

  describe "a .md file is a Claude Code agent" $ do
    it "accepts works_with [claude-code]" $
      check "foo" "agents/review-bot.md" ["claude-code"] `shouldReturn` False
    it "rejects works_with [codex]" $
      check "foo" "agents/review-bot.md" ["codex"] `shouldReturn` True
    it "rejects works_with [claude-code, codex]" $
      check "foo" "agents/review-bot.md" ["claude-code", "codex"] `shouldReturn` True
    it "rejects works_with [codex, claude-code]" $
      check "foo" "agents/review-bot.md" ["codex", "claude-code"] `shouldReturn` True
    it "rejects works_with [claude-code, cursor]" $
      -- SPEC GAP: "works_with must be exactly that tool", so cursor can't
      -- be listed too.
      check "foo" "agents/review-bot.md" ["claude-code", "cursor"] `shouldReturn` True
    it "rejects works_with [cursor]" $
      check "foo" "agents/review-bot.md" ["cursor"] `shouldReturn` True
    it "applies to a file in the repository's root" $
      check "foo" "review-bot.md" ["codex"] `shouldReturn` True

  describe "a .toml file is a Codex agent" $ do
    it "accepts works_with [codex]" $
      check "foo" "agents/review-bot.toml" ["codex"] `shouldReturn` False
    it "rejects works_with [claude-code]" $
      check "foo" "agents/review-bot.toml" ["claude-code"] `shouldReturn` True
    it "rejects works_with [claude-code, codex]" $
      check "foo" "agents/review-bot.toml" ["claude-code", "codex"] `shouldReturn` True
    it "rejects works_with [codex, claude-code]" $
      check "foo" "agents/review-bot.toml" ["codex", "claude-code"] `shouldReturn` True
    it "rejects works_with [codex, cursor]" $
      check "foo" "agents/review-bot.toml" ["codex", "cursor"] `shouldReturn` True

  describe "a path that names a folder" $ do
    it "accepts both tools" $
      check "foo" "agents/crew" ["claude-code", "codex"] `shouldReturn` False
    it "accepts claude-code only" $
      check "foo" "agents/crew" ["claude-code"] `shouldReturn` False
    it "accepts codex only" $
      check "foo" "agents/crew" ["codex"] `shouldReturn` False
    it "accepts the repository's root" $
      check "foo" "." ["claude-code", "codex"] `shouldReturn` False

  describe "the rule is only for agents" $ do
    it "a referenced skill may name a .md path with both tools" $
      -- SPEC GAP: the rule is "For a referenced agent".
      hasProblems [referenced "skill" "foo" "skills/foo.md" ["claude-code", "codex"]] [] `shouldReturn` False

  it "doesn't look at the upstream file, which validate can't fetch" $
    check "foo" "agents/does-not-exist.md" ["claude-code"] `shouldReturn` False

  it "doesn't require a name in the catalog to match the upstream file's name" $
    -- The name inside the file is checked when someone installs.
    hasProblems [agent "foo" "agents/review-bot.md" ["claude-code"] <> "      name: review-bot\n"] []
      `shouldReturn` False
