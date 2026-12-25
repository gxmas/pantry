-- | Check a catalog directory against the catalog format.
module Pantry.Validate
  ( validateDir
  ) where

import Control.Exception (IOException, try)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (isPrefixOf, sortOn)
import Data.Maybe (mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog
import Data.Text.Encoding qualified as Text
import Pantry.Diagnostic (Diagnostic (..), Pos)
import Pantry.Skill (skillName)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, listDirectory, pathIsSymbolicLink)
import System.FilePath (isAbsolute, splitDirectories, (</>))

-- | Read @catalog.yaml@ in the given directory and return every problem
-- found, sorted by position. An empty list means the catalog is valid.
validateDir :: FilePath -> IO [Diagnostic]
validateDir dir = do
  let file = dir </> "catalog.yaml"
      diagnostic (pos, message) = Diagnostic file pos message
  found <- doesFileExist file
  contents <- try (readStrict file)
  problems <- case contents of
    Left (err :: IOException)
      | not found -> pure [(Nothing, "no catalog.yaml here; pass the catalog's directory, e.g. pantry validate path/to/catalog")]
      | otherwise -> pure [(Nothing, "cannot read catalog.yaml: " <> Text.pack (show err))]
    Right bytes -> do
      let shape = either id (const []) (parseCatalog bytes)
      rest <- case outlineCatalog bytes of
        Nothing -> pure []
        Just outline -> (checkEntries outline <>) <$> checkFiles dir outline
      pure (shape <> rest)
  pure (map diagnostic (sortOn fst problems))

type Problem = (Maybe Pos, Text)

at :: Located a -> Text -> Problem
at l message = (Just (locPos l), message)

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

-- | Checks that span entries.
checkEntries :: Outline -> [Problem]
checkEntries outline = duplicateNames <> unknownCategories <> unknownRequires
  where
    entries = outlineEntries outline
    entryNames = mapMaybe entryName entries
    names = Set.fromList (map locValue entryNames)

    duplicateNames = go Set.empty entryNames
      where
        go _ [] = []
        go seen (n : rest)
          | locValue n `Set.member` seen =
              at n ("duplicate component name " <> quoted (locValue n)) : go seen rest
          | otherwise = go (Set.insert (locValue n) seen) rest

    unknownCategories = case outlineCategories outline of
      Nothing -> []
      Just known ->
        [ at c ("unknown category " <> quoted (locValue c) <> ", not listed in categories")
        | c <- mapMaybe entryCategory entries
        , locValue c `notElem` known
        ]

    unknownRequires =
      [ at r ("requires " <> quoted (locValue r) <> ", which is not in this catalog")
      | r <- concatMap entryRequires entries
      , locValue r `Set.notMember` names
      ]

-- | Checks that read the disk: each stored entry's path.
checkFiles :: FilePath -> Outline -> IO [Problem]
checkFiles dir outline = do
  root <- canonicalizePath dir
  concat <$> traverse (check root) (outlineEntries outline)
  where
    check root e = case entryPath e of
      Nothing -> pure []
      Just path
        | escapes (locValue path) -> pure [at path (shown path <> " must stay inside the catalog directory")]
        | otherwise -> do
            let target = dir </> locValue path
            exists <- doesDirectoryExist target
            if not exists
              then pure [at path (shown path <> " is not a directory in the catalog")]
              else do
                inside <- isInside root target
                if not inside
                  then pure [at path (shown path <> " is a symlink that leads outside the catalog directory")]
                  else do
                    outward <- outwardLinks root target
                    hasLicense <- doesFileExist (target </> "LICENSE")
                    skill <- if entryType e == Just "skill" then checkSkill e path target else pure []
                    pure $
                      [ at path (shown path <> " contains " <> quoted (Text.pack link) <> ", a symlink that leads outside the catalog directory")
                      | link <- outward
                      ]
                        <> [at path (shown path <> " has no LICENSE file") | not hasLicense]
                        <> skill
    -- A skill's folder holds SKILL.md, and the name it sets, if any, is
    -- the entry's name: both tools use that name as the command.
    checkSkill e path target = do
      let file = target </> "SKILL.md"
      exists <- doesFileExist file
      if not exists
        then pure [at path (shown path <> " has no SKILL.md, which a skill needs")]
        else do
          contents <- Text.decodeUtf8Lenient <$> BS.readFile file
          pure $ case (skillName contents, entryName e) of
            (Just set, Just name)
              | set /= locValue name ->
                  [at name ("SKILL.md in " <> shown path <> " sets name " <> quoted set <> "; it must match the entry's name " <> quoted (locValue name))]
            _ -> []
    shown p = "path " <> quoted (Text.pack (locValue p))

-- | True when the path, with symlinks resolved, is the root or under it.
-- The root must already be canonical.
isInside :: FilePath -> FilePath -> IO Bool
isInside root path = do
  real <- canonicalizePath path
  pure (splitDirectories root `isPrefixOf` splitDirectories real)

-- | Symlinks under a directory whose targets resolve outside the root,
-- relative to that directory. Doesn't descend into symlinked directories.
outwardLinks :: FilePath -> FilePath -> IO [FilePath]
outwardLinks root top = go ""
  where
    go rel = do
      names <- listDirectory (top </> rel)
      concat <$> traverse (visit . (rel </>)) names
    visit rel = do
      let full = top </> rel
      link <- pathIsSymbolicLink full
      if link
        then do
          inside <- isInside root full
          pure [rel | not inside]
        else do
          isDir <- doesDirectoryExist full
          if isDir then go rel else pure []

-- | True when a relative path is absolute or climbs above its start.
escapes :: FilePath -> Bool
escapes path = isAbsolute path || any (< 0) (scanl step 0 (splitDirectories path))
  where
    step :: Int -> FilePath -> Int
    step depth ".." = depth - 1
    step depth "." = depth
    step depth _ = depth + 1

-- | Read a whole file and close it, so a later write to it never finds
-- it still open.
readStrict :: FilePath -> IO BL.ByteString
readStrict path = BL.fromStrict <$> BS.readFile path
