{-# LANGUAGE PatternSynonyms #-}

-- | Problems found in a catalog, with where they are.
module Pantry.Diagnostic
  ( Diagnostic (MkDiagnostic, Diagnostic, diagnosticFile, diagnosticPos, diagnosticMessage, diagnosticSeverity)
  , Severity (..)
  , Pos (..)
  , isError
  , errorsOnly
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

-- | How bad a problem is. Only an 'Error' makes a catalog invalid.
data Severity = Error | Warning
  deriving stock (Eq, Ord, Show)

-- | One problem. 'diagnosticPos' is 'Nothing' when the problem has no
-- place in the file, such as a missing file.
data Diagnostic = MkDiagnostic
  { diagnosticFile :: FilePath
  , diagnosticPos :: Maybe Pos
  , diagnosticMessage :: Text
  , diagnosticSeverity :: Severity
  }
  deriving stock (Eq, Show)

-- | An error. Use 'MkDiagnostic' to build a warning.
pattern Diagnostic :: FilePath -> Maybe Pos -> Text -> Diagnostic
pattern Diagnostic file pos message = MkDiagnostic file pos message Error

-- | Whether the problem is an 'Error'.
isError :: Diagnostic -> Bool
isError d = diagnosticSeverity d == Error

-- | Keep the errors, dropping the warnings.
errorsOnly :: [Diagnostic] -> [Diagnostic]
errorsOnly = filter isError

-- | @file:line:column: error: message@, or @file: error: message@ with
-- no position. A warning says @warning:@ in place of @error:@.
renderDiagnostic :: Diagnostic -> Text
renderDiagnostic (MkDiagnostic file pos message severity) =
  Text.concat [Text.pack file, location, ": ", label, ": ", message]
  where
    location = case pos of
      Nothing -> ""
      Just (Pos line column) -> Text.pack (":" <> show line <> ":" <> show column)
    label = case severity of
      Error -> "error"
      Warning -> "warning"
