-- | Tests for "Pantry.Agent", written from docs/catalog-format.md ("Agent
-- files"), docs/cli.md ("pantry install", the list of reasons), and the
-- haddocks of the module, not from the implementation.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.AgentSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Agent
import Pantry.AgentFixtures (agentMd, agentToml)
import Pantry.Catalog (Tool (..))
import Test.Hspec

md :: [Text] -> Text
md = Text.unlines

spec :: Spec
spec = do
  agentFileSpec
  agentFileToolSpec
  markdownSpec
  tomlSpec
  problemTextSpec

agentFileSpec :: Spec
agentFileSpec = describe "agentFile" $ do
  it "is agent.md for Claude Code" $ agentFile ClaudeCode `shouldBe` Just "agent.md"
  it "is agent.toml for Codex" $ agentFile Codex `shouldBe` Just "agent.toml"
  it "is Nothing for Cursor, which Pantry can't install into" $
    agentFile Cursor `shouldBe` Nothing

agentFileToolSpec :: Spec
agentFileToolSpec = describe "agentFileTool" $ do
  it "reads .md as Claude Code" $ agentFileTool "agent.md" `shouldBe` Just ClaudeCode
  it "reads .toml as Codex" $ agentFileTool "agent.toml" `shouldBe` Just Codex
  it "looks at the extension of a path with folders" $ do
    agentFileTool "agents/review-bot.md" `shouldBe` Just ClaudeCode
    agentFileTool "a.b/c/review-bot.toml" `shouldBe` Just Codex
  it "reads the last extension of a name with several" $ do
    agentFileTool "agent.md.toml" `shouldBe` Just Codex
    agentFileTool "agent.toml.md" `shouldBe` Just ClaudeCode
  it "is Nothing for any other extension" $ do
    agentFileTool "agent.txt" `shouldBe` Nothing
    agentFileTool "agent.yaml" `shouldBe` Nothing
    agentFileTool "agent.md.bak" `shouldBe` Nothing
    agentFileTool "agent.tomlx" `shouldBe` Nothing
  it "is Nothing for a path with no extension, such as a folder" $ do
    agentFileTool "agents/review-bot" `shouldBe` Nothing
    agentFileTool "." `shouldBe` Nothing
    agentFileTool "" `shouldBe` Nothing
  it "is Nothing when only a folder's name has the extension" $
    agentFileTool "agents.md/review-bot" `shouldBe` Nothing

-- ---------------------------------------------------------------------

markdownSpec :: Spec
markdownSpec = describe "readAgent ClaudeCode" $ do
  let read' = readAgent ClaudeCode

  describe "valid files" $ do
    it "returns the name of a file with name and description" $
      read' (agentMd "foo") `shouldBe` Right "foo"

    it "returns the name when the body is empty" $
      read' "---\nname: foo\ndescription: d\n---\n" `shouldBe` Right "foo"

    it "returns the name when nothing follows the closing line, not even a newline" $
      read' "---\nname: foo\ndescription: d\n---" `shouldBe` Right "foo"

    it "accepts more fields than the two" $
      read' "---\nname: foo\ndescription: d\ntools: Read, Grep\nmodel: sonnet\n---\nBody\n"
        `shouldBe` Right "foo"

    it "accepts the fields in either order" $
      read' "---\ndescription: d\nname: foo\n---\nBody\n" `shouldBe` Right "foo"

    it "reads quoted values as YAML does" $
      read' "---\nname: \"foo\"\ndescription: 'a: b'\n---\nBody\n" `shouldBe` Right "foo"

    it "accepts a multi-line description" $
      read' "---\nname: foo\ndescription: >\n  first\n  second\n---\nBody\n" `shouldBe` Right "foo"

    it "returns a name with non-ASCII characters" $
      read' "---\nname: caf\233\ndescription: d\n---\nBody\n" `shouldBe` Right "caf\233"

    it "ignores a --- line in the body" $
      read' "---\nname: foo\ndescription: d\n---\nBody\n---\nmore\n" `shouldBe` Right "foo"

    it "only reads the frontmatter, not a name line in the body" $
      read' "---\ndescription: d\n---\nname: foo\n" `shouldBe` Left (MissingField "name")

  describe "frontmatter that doesn't start on the first line" $ do
    it "an empty file" $ read' "" `shouldBe` Left FrontmatterNotFirst
    it "a file with no frontmatter" $
      read' "# Agent\nJust text.\n" `shouldBe` Left FrontmatterNotFirst
    it "a blank line before the first ---" $
      read' "\n---\nname: foo\ndescription: d\n---\nBody\n" `shouldBe` Left FrontmatterNotFirst
    it "a comment line before the first ---" $
      read' "# Title\n---\nname: foo\ndescription: d\n---\nBody\n" `shouldBe` Left FrontmatterNotFirst
    it "a Codex file given to Claude Code" $
      read' (agentToml "foo") `shouldBe` Left FrontmatterNotFirst
    it "a first line that only starts with ---" $
      -- SPEC GAP: the docs say the frontmatter is "between --- lines", so
      -- the fence line is exactly ---.
      read' "----\nname: foo\ndescription: d\n----\nBody\n" `shouldBe` Left FrontmatterNotFirst

  describe "unclosed frontmatter" $ do
    it "no closing --- line" $
      -- SPEC GAP: the haddock of 'FrontmatterNotFirst' says it covers a
      -- file that "has no closing one".
      read' "---\nname: foo\ndescription: d\nBody\n" `shouldBe` Left FrontmatterNotFirst
    it "only the opening line" $
      read' "---\n" `shouldBe` Left FrontmatterNotFirst
    it "only the opening line, without a newline" $
      read' "---" `shouldBe` Left FrontmatterNotFirst

  describe "frontmatter that isn't valid YAML" $ do
    it "an unclosed flow sequence" $
      read' "---\nname: [oops\ndescription: d\n---\nBody\n" `shouldBe` Left FrontmatterInvalid
    it "an unclosed double quote" $
      read' "---\nname: \"foo\ndescription: d\n---\nBody\n" `shouldBe` Left FrontmatterInvalid

  describe "missing fields" $ do
    it "no name" $
      read' "---\ndescription: d\n---\nBody\n" `shouldBe` Left (MissingField "name")
    it "no description" $
      read' "---\nname: foo\n---\nBody\n" `shouldBe` Left (MissingField "description")
    it "neither: name is reported first" $
      read' "---\ntools: Read\n---\nBody\n" `shouldBe` Left (MissingField "name")
    it "empty frontmatter" $
      -- SPEC GAP: an empty frontmatter is valid YAML with no fields, so the
      -- first field is the one missing.
      read' "---\n---\nBody\n" `shouldBe` Left (MissingField "name")
    it "a name that is spelled with another case" $
      read' "---\nName: foo\ndescription: d\n---\nBody\n" `shouldBe` Left (MissingField "name")

  describe "fields that are empty or not strings" $ do
    it "an empty quoted name" $
      read' "---\nname: \"\"\ndescription: d\n---\nBody\n" `shouldBe` Left (MissingField "name")
    it "a name with no value" $
      read' "---\nname:\ndescription: d\n---\nBody\n" `shouldBe` Left (MissingField "name")
    it "an empty quoted description" $
      read' "---\nname: foo\ndescription: \"\"\n---\nBody\n" `shouldBe` Left (MissingField "description")
    it "a description with no value" $
      read' "---\nname: foo\ndescription:\n---\nBody\n" `shouldBe` Left (MissingField "description")
    it "a name that is a list" $
      read' "---\nname: [a, b]\ndescription: d\n---\nBody\n" `shouldBe` Left (MissingField "name")
    it "a description that is a mapping" $
      read' "---\nname: foo\ndescription: {a: b}\n---\nBody\n" `shouldBe` Left (MissingField "description")
    it "a name that is a number" $
      -- SPEC GAP: "A field that isn't a string counts as missing." A bare
      -- 123 is a YAML number.
      read' "---\nname: 123\ndescription: d\n---\nBody\n" `shouldBe` Left (MissingField "name")
    it "a description that is a boolean" $
      -- SPEC GAP: as above, a bare true is a YAML boolean.
      read' "---\nname: foo\ndescription: true\n---\nBody\n" `shouldBe` Left (MissingField "description")

  describe "which problem comes first" $ do
    it "a bad first line beats a missing field" $
      read' "name: foo\n" `shouldBe` Left FrontmatterNotFirst
    it "invalid YAML beats a missing field" $
      read' "---\nname: [oops\n---\nBody\n" `shouldBe` Left FrontmatterInvalid
    it "a missing name beats a missing description" $
      read' (md ["---", "other: x", "---"]) `shouldBe` Left (MissingField "name")

  it "is deterministic: the same file gives the same answer" $
    read' (agentMd "foo") `shouldBe` read' (agentMd "foo")

tomlSpec :: Spec
tomlSpec = describe "readAgent Codex" $ do
  let read' = readAgent Codex
      full = md ["name = \"foo\"", "description = \"d\"", "developer_instructions = \"i\""]

  describe "valid files" $ do
    it "returns the name of a file with the three fields" $
      read' (agentToml "foo") `shouldBe` Right "foo"

    it "accepts the fields in any order" $
      read' (md ["developer_instructions = \"i\"", "description = \"d\"", "name = \"foo\""])
        `shouldBe` Right "foo"

    it "accepts more fields" $
      read' (full <> "model = \"gpt-5\"\n\n[mcp_servers.x]\ncommand = \"y\"\n") `shouldBe` Right "foo"

    it "accepts multi-line instructions" $
      read' (md ["name = \"foo\"", "description = \"d\"", "developer_instructions = \"\"\"", "Line one.", "Line two.", "\"\"\""])
        `shouldBe` Right "foo"

    it "accepts literal strings" $
      read' (md ["name = 'foo'", "description = 'd'", "developer_instructions = 'i'"])
        `shouldBe` Right "foo"

    it "returns a name with non-ASCII characters" $
      read' (md ["name = \"caf\233\"", "description = \"d\"", "developer_instructions = \"i\""])
        `shouldBe` Right "caf\233"

  describe "invalid TOML" $ do
    it "a key with no value, with the parser's message" $
      case read' "name = \n" of
        Left (TomlInvalid message) -> message `shouldSatisfy` (not . Text.null)
        other -> expectationFailure ("expected TomlInvalid, got " <> show other)
    it "an unclosed string" $
      read' "name = \"foo\ndescription = \"d\"\n" `shouldSatisfy` isTomlInvalid
    it "a duplicate key" $
      read' (full <> "name = \"bar\"\n") `shouldSatisfy` isTomlInvalid
    it "an unquoted string value" $
      read' "name = foo\n" `shouldSatisfy` isTomlInvalid
    it "a Claude Code file given to Codex" $
      read' (agentMd "foo") `shouldSatisfy` isTomlInvalid

  describe "missing fields" $ do
    it "an empty file has no name" $
      read' "" `shouldBe` Left (MissingField "name")
    it "no name" $
      read' (md ["description = \"d\"", "developer_instructions = \"i\""]) `shouldBe` Left (MissingField "name")
    it "no description" $
      read' (md ["name = \"foo\"", "developer_instructions = \"i\""]) `shouldBe` Left (MissingField "description")
    it "no developer_instructions" $
      read' (md ["name = \"foo\"", "description = \"d\""]) `shouldBe` Left (MissingField "developer_instructions")
    it "a field that is only in a table is missing at the top" $
      read' (md ["[agent]", "name = \"foo\"", "description = \"d\"", "developer_instructions = \"i\""])
        `shouldBe` Left (MissingField "name")

  describe "fields that are empty or not strings" $ do
    it "an empty name" $
      read' (md ["name = \"\"", "description = \"d\"", "developer_instructions = \"i\""])
        `shouldBe` Left (MissingField "name")
    it "an empty description" $
      read' (md ["name = \"foo\"", "description = \"\"", "developer_instructions = \"i\""])
        `shouldBe` Left (MissingField "description")
    it "empty developer_instructions" $
      read' (md ["name = \"foo\"", "description = \"d\"", "developer_instructions = \"\""])
        `shouldBe` Left (MissingField "developer_instructions")
    it "a number for the name" $
      read' (md ["name = 3", "description = \"d\"", "developer_instructions = \"i\""])
        `shouldBe` Left (MissingField "name")
    it "an array for the description" $
      read' (md ["name = \"foo\"", "description = [\"d\"]", "developer_instructions = \"i\""])
        `shouldBe` Left (MissingField "description")
    it "a boolean for developer_instructions" $
      read' (md ["name = \"foo\"", "description = \"d\"", "developer_instructions = true"])
        `shouldBe` Left (MissingField "developer_instructions")

  describe "which problem comes first" $ do
    it "a syntax error beats a missing field" $
      read' "name = \"foo\"\ndescription = \n" `shouldSatisfy` isTomlInvalid
    it "name beats description" $
      read' (md ["developer_instructions = \"i\""]) `shouldBe` Left (MissingField "name")
    it "description beats developer_instructions" $
      read' (md ["name = \"foo\""]) `shouldBe` Left (MissingField "description")
    it "a bad name beats a missing description" $
      read' (md ["name = \"\""]) `shouldBe` Left (MissingField "name")
  where
    isTomlInvalid = \case
      Left (TomlInvalid _) -> True
      _ -> False

problemTextSpec :: Spec
problemTextSpec = describe "agentProblemText" $ do
  it "says the frontmatter isn't on the first line" $
    agentProblemText FrontmatterNotFirst `shouldBe` "its frontmatter doesn't start on the first line"
  it "says the frontmatter isn't valid YAML" $
    agentProblemText FrontmatterInvalid `shouldBe` "its frontmatter isn't valid YAML"
  it "says it isn't valid TOML, with the message" $
    agentProblemText (TomlInvalid "line 1: boom") `shouldBe` "it isn't valid TOML: line 1: boom"
  it "says which field is missing" $ do
    agentProblemText (MissingField "name") `shouldBe` "it has no name"
    agentProblemText (MissingField "description") `shouldBe` "it has no description"
    agentProblemText (MissingField "developer_instructions") `shouldBe` "it has no developer_instructions"
