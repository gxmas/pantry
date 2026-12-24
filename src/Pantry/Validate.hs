-- | Check a catalog directory against the catalog format.
module Pantry.Validate
  ( validateDir
  ) where

import Control.Exception (IOException, try)
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog
import Pantry.Diagnostic (Diagnostic (..), Pos)
import System.Directory (doesDirectoryExist, doesFileExist)
import System.FilePath (isAbsolute, splitDirectories, (</>))

-- | Read @catalog.yaml@ in the given directory and return every problem
-- found, sorted by position. An empty list means the catalog is valid.
validateDir :: FilePath -> IO [Diagnostic]
validateDir dir = do
  let file = dir </> "catalog.yaml"
      diagnostic (pos, message) = Diagnostic file pos message
  contents <- try (BL.readFile file)
  problems <- case contents of
    Left (_ :: IOException) -> pure [(Nothing, "cannot read catalog.yaml")]
    Right bytes -> case parseCatalog bytes of
      Left parseProblems -> pure parseProblems
      Right cat -> (checkCatalog cat <>) <$> checkFiles dir cat
  pure (map diagnostic (sortOn fst problems))

type Problem = (Maybe Pos, Text)

at :: Located a -> Text -> Problem
at l message = (Just (locPos l), message)

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

-- | Checks that span entries.
checkCatalog :: Catalog -> [Problem]
checkCatalog cat = duplicateNames <> unknownCategories <> unknownRequires
  where
    components = catalogComponents cat
    names = Set.fromList (map (locValue . componentName) components)
    categories = Set.fromList (map locValue (catalogCategories cat))

    duplicateNames = go Set.empty (map componentName components)
      where
        go _ [] = []
        go seen (n : rest)
          | locValue n `Set.member` seen =
              at n ("duplicate component name " <> quoted (locValue n)) : go seen rest
          | otherwise = go (Set.insert (locValue n) seen) rest

    unknownCategories =
      [ at c ("unknown category " <> quoted (locValue c) <> ", not listed in categories")
      | c <- map componentCategory components
      , locValue c `Set.notMember` categories
      ]

    unknownRequires =
      [ at r ("requires " <> quoted (locValue r) <> ", which is not in this catalog")
      | r <- concatMap componentRequires components
      , locValue r `Set.notMember` names
      ]

-- | Checks that read the disk: each stored entry's path.
checkFiles :: FilePath -> Catalog -> IO [Problem]
checkFiles dir cat = concat <$> traverse check (catalogComponents cat)
  where
    check c = case componentAvailability c of
      Stored {storedPath = path}
        | escapes (locValue path) ->
            pure [at path ("path " <> quoted (Text.pack (locValue path)) <> " must stay inside the catalog directory")]
        | otherwise -> do
            let target = dir </> locValue path
            exists <- doesDirectoryExist target
            hasLicense <- doesFileExist (target </> "LICENSE")
            pure $
              if not exists
                then [at path ("path " <> quoted (Text.pack (locValue path)) <> " is not a directory in the catalog")]
                else
                  [ at path ("path " <> quoted (Text.pack (locValue path)) <> " has a source but no LICENSE file")
                  | Just _ <- [componentSource c]
                  , not hasLicense
                  ]
      _ -> pure []

-- | True when a relative path is absolute or climbs above its start.
escapes :: FilePath -> Bool
escapes path = isAbsolute path || any (< 0) (scanl step 0 (splitDirectories path))
  where
    step :: Int -> FilePath -> Int
    step depth ".." = depth - 1
    step depth "." = depth
    step depth _ = depth + 1
