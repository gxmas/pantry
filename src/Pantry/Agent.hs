-- | Reading agent files the way Claude Code and Codex read them. See
-- docs/catalog-format.md, "Agent files".
module Pantry.Agent
  ( agentFile
  , agentFileTool
  , AgentProblem (..)
  , readAgent
  , agentProblemText
  , toolLabel
  ) where

import Data.ByteString.Lazy qualified as BL
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Pantry.Catalog (Tool (..))
import Data.YAML qualified as Y
import Pantry.Yaml (field)
import System.FilePath (takeExtension)
import Toml qualified

-- | Returns the file a tool reads an agent from: @agent.md@ for Claude
-- Code, @agent.toml@ for Codex. 'Nothing' for Cursor, which Pantry can't
-- install into.
agentFile :: Tool -> Maybe FilePath
agentFile = \case
  ClaudeCode -> Just "agent.md"
  Codex -> Just "agent.toml"
  Cursor -> Nothing

-- | Returns the tool a single agent file is for, from its extension:
-- @.md@ for Claude Code, @.toml@ for Codex. 'Nothing' for any other
-- extension.
agentFileTool :: FilePath -> Maybe Tool
agentFileTool path = case takeExtension path of
  ".md" -> Just ClaudeCode
  ".toml" -> Just Codex
  _ -> Nothing

-- | Why a tool wouldn't load an agent file.
data AgentProblem
  = -- | @agent.md@ doesn't start with a @---@ line, or has no closing one.
    FrontmatterNotFirst
  | FrontmatterInvalid
  | -- | The parser's message.
    TomlInvalid Text
  | -- | The field is missing, or isn't a string.
    MissingField Text
  deriving stock (Eq, Show)

-- | Reads an agent file as the tool does, and returns the @name@ it sets.
-- Checks the syntax first, then @name@, @description@, and, for Codex,
-- @developer_instructions@. 'Left' with the first problem found.
readAgent :: Tool -> Text -> Either AgentProblem Text
readAgent tool contents = case tool of
  Codex -> readToml
  _ -> readMarkdown
  where
    readMarkdown = case Text.lines contents of
      first : rest
        | isFence first
        , (front, _ : _) <- break isFence rest ->
            -- The core schema, as the tool's YAML parser uses: @name: 123@
            -- is a number, not a string. An empty frontmatter has no fields.
            case Y.decodeNode' Y.coreSchemaResolver False False (BL.fromStrict (Text.encodeUtf8 (Text.unlines front))) of
              Right [Y.Doc root] -> fields root
              Right [] -> Left (MissingField "name")
              _ -> Left FrontmatterInvalid
      _ -> Left FrontmatterNotFirst
    fields root = do
      let str key = case field key root of
            Just (Y.Scalar _ (Y.SStr t)) -> nonEmpty (Text.strip t)
            _ -> Nothing
      name <- required "name" (str "name")
      _ <- required "description" (str "description")
      pure name
    readToml = case Toml.parse contents of
      Left err -> Left (TomlInvalid (Text.strip (Text.pack err)))
      Right (Toml.MkTable table) -> do
        let str key = case Map.lookup key table of
              Just (_, Toml.Text' _ t) -> nonEmpty (Text.strip t)
              _ -> Nothing
        name <- required "name" (str "name")
        _ <- required "description" (str "description")
        _ <- required "developer_instructions" (str "developer_instructions")
        pure name
    required key = maybe (Left (MissingField key)) Right
    isFence l = Text.stripEnd l == "---"
    nonEmpty t = if Text.null t then Nothing else Just t

-- | Renders the reason, such as @it has no description@.
agentProblemText :: AgentProblem -> Text
agentProblemText = \case
  FrontmatterNotFirst -> "its frontmatter doesn't start on the first line"
  FrontmatterInvalid -> "its frontmatter isn't valid YAML"
  TomlInvalid m -> "it isn't valid TOML: " <> m
  MissingField f -> "it has no " <> f

-- | Returns the tool's name as people write it: @Claude Code@, @Codex@,
-- or @Cursor@.
toolLabel :: Tool -> Text
toolLabel = \case
  ClaudeCode -> "Claude Code"
  Codex -> "Codex"
  Cursor -> "Cursor"
