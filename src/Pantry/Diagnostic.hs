-- | Problems found in a catalog, with where they are.
module Pantry.Diagnostic
  ( Diagnostic (..)
  , Pos (..)
  , renderDiagnostic
  ) where

import Data.Text (Text)
import Data.Text qualified as Text

-- | A position in a file. Line and column both start at 1.
data Pos = Pos
  { posLine :: Int
  , posColumn :: Int
  }
  deriving stock (Eq, Ord, Show)

-- | One problem. 'diagnosticPos' is 'Nothing' when the problem has no
-- place in the file, such as a missing file.
data Diagnostic = Diagnostic
  { diagnosticFile :: FilePath
  , diagnosticPos :: Maybe Pos
  , diagnosticMessage :: Text
  }
  deriving stock (Eq, Show)

-- | @file:line:column: error: message@, or @file: error: message@ with
-- no position.
renderDiagnostic :: Diagnostic -> Text
renderDiagnostic (Diagnostic file pos message) =
  Text.concat [Text.pack file, location, ": error: ", message]
  where
    location = case pos of
      Nothing -> ""
      Just (Pos line column) -> Text.pack (":" <> show line <> ":" <> show column)
