-- | Check a catalog directory against the catalog format.
module Pantry.Validate
  ( validateDir
  ) where

import Pantry.Diagnostic (Diagnostic)

-- | Read @catalog.yaml@ in the given directory and return every problem
-- found, sorted by position. An empty list means the catalog is valid.
validateDir :: FilePath -> IO [Diagnostic]
validateDir = error "Pantry.Validate.validateDir: not implemented yet"
