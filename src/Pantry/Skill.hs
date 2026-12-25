-- | Reading a skill's @SKILL.md@.
module Pantry.Skill
  ( skillName
  ) where

import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Pantry.Yaml (decodeDocument, field, scalarText)

-- | The @name@ set in the frontmatter of a @SKILL.md@, if any. Like
-- Claude Code, this reads frontmatter only when the file's first line is
-- @---@, up to the next line that is @---@. Frontmatter that isn't valid
-- YAML sets no name.
skillName :: Text -> Maybe Text
skillName contents = case Text.lines contents of
  first : rest
    | isFence first
    , (front, _ : _) <- break isFence rest ->
        either (const Nothing) Just (decodeDocument "SKILL.md" (BL.fromStrict (Text.encodeUtf8 (Text.unlines front))))
          >>= field "name"
          >>= scalarText
          >>= nonEmpty . Text.strip
  _ -> Nothing
  where
    isFence l = Text.stripEnd l == "---"
    nonEmpty t = if Text.null t then Nothing else Just t
