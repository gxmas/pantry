-- | Check a catalog directory against the catalog format.
module Pantry.Validate
  ( validateDir
  ) where

import Control.Exception (IOException, try)
import Control.Monad (filterM)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (isPrefixOf, sort, sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Catalog
import Data.Text.Encoding qualified as Text
import Pantry.Diagnostic (Diagnostic (..), Pos, Severity (..))
import Pantry.Agent (agentFile, agentProblemText, readAgent, toolLabel)
import Pantry.Hook (hookProblemText, leftOutParts, readHooks)
import Pantry.Skill (skillName)
import System.Directory (canonicalizePath, doesDirectoryExist, doesFileExist, executable, getPermissions, listDirectory, pathIsSymbolicLink)
import System.FilePath (isAbsolute, splitDirectories, (</>))

-- | Read @catalog.yaml@ in the given directory and return every problem
-- found, sorted by position. An empty list means the catalog is valid.
validateDir :: FilePath -> IO [Diagnostic]
validateDir dir = do
  let file = dir </> "catalog.yaml"
      diagnostic (pos, severity, message) = MkDiagnostic file pos message severity
      tag severity = map (\(pos, message) -> (pos, severity, message))
  found <- doesFileExist file
  contents <- try (readStrict file)
  (problems, warnings) <- case contents of
    Left (err :: IOException)
      | not found -> pure ([(Nothing, "no catalog.yaml here; pass the catalog's directory, e.g. pantry validate path/to/catalog")], [])
      | otherwise -> pure ([(Nothing, "cannot read catalog.yaml: " <> Text.pack (show err))], [])
    Right bytes -> do
      let shape = either id (const []) (parseCatalog bytes)
      case outlineCatalog bytes of
        Nothing -> pure (shape, [])
        Just outline -> do
          files <- checkFiles dir outline
          pure (shape <> checkEntries outline <> files, entryWarnings outline)
  let tagged = tag Error problems <> tag Warning warnings
  pure (map diagnostic (sortOn (\(pos, _, _) -> pos) tagged))

type Problem = (Maybe Pos, Text)

at :: Located a -> Text -> Problem
at l message = (Just (locPos l), message)

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

-- | The status of an entry that can be installed. A planned entry has
-- none; the parser reports one that sets it.
statusOf :: EntryOutline -> Maybe Status
statusOf e
  | entryPlanned e = Nothing
  | otherwise = locValue <$> entryStatus e

-- | Checks that span entries.
checkEntries :: Outline -> [Problem]
checkEntries outline =
  duplicateNames <> unknownCategories <> unknownRequires <> concatMap statusRules entries <> retiredRequires
  where
    entries = outlineEntries outline
    entryNames = mapMaybe entryName entries
    names = Set.fromList (map locValue entryNames)

    retired = Set.fromList [locValue n | e <- entries, statusOf e == Just Retired, Just n <- [entryName e]]

    statusRules e =
      [ at s "broken entries need caveats saying what's broken"
      | Just s <- [entryStatus e]
      , statusOf e == Just Broken
      , null (entryCaveats e)
      ]
        <> [ at s "deprecated and retired entries need replaced_by or caveats"
           | Just s <- [entryStatus e]
           , statusOf e `elem` [Just Deprecated, Just Retired]
           , null (entryReplacedBy e)
           , null (entryCaveats e)
           ]
        <> case entryReplacedBy e of
          Nothing -> []
          Just r
            | entryPlanned e || maybe False (`notElem` [Deprecated, Retired]) (statusOf e) ->
                [at r "replaced_by is only allowed on deprecated and retired entries"]
            | Just (locValue r) == (locValue <$> entryName e) -> [at r "replaced_by names the entry itself"]
            | locValue r `Set.notMember` names ->
                [at r ("replaced_by " <> quoted (locValue r) <> ", which is not in this catalog")]
            | otherwise -> []

    -- Install refuses a retired entry, so an entry that requires one could
    -- never be installed.
    retiredRequires =
      [ at r ("requires " <> quoted (locValue r) <> ", which is retired")
      | e <- entries
      , statusOf e /= Just Retired
      , r <- entryRequires e
      , locValue r `Set.member` retired
      ]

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

-- | Warnings about entries. They don't make the catalog invalid.
entryWarnings :: Outline -> [Problem]
entryWarnings outline =
  -- Install refuses a broken entry without --force, so an entry that
  -- requires one can't be installed without it either.
  [ at r ("requires " <> quoted (locValue r) <> ", which is broken")
  | e <- entries
  , statusOf e /= Just Broken
  , r <- entryRequires e
  , locValue r `Set.member` broken
  ]
    <> [ at s ("summary is longer than " <> Text.pack (show summaryLimit) <> " characters")
       | e <- entries
       , Just s <- [entrySummary e]
       , Text.length (locValue s) > summaryLimit
       ]
  where
    entries = outlineEntries outline
    broken = Set.fromList [locValue n | e <- entries, statusOf e == Just Broken, Just n <- [entryName e]]

-- | The longest @summary@ that doesn't draw a warning.
summaryLimit :: Int
summaryLimit = 60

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
                    links <- symlinksUnder target
                    hasLicense <- doesFileExist (target </> "LICENSE")
                    skill <- case entryType e of
                      Just "skill" -> checkSkill e path target
                      Just "agent" -> checkAgent e path target
                      Just "hook" -> checkHook e path target
                      Just "cli" -> checkCli e path target
                      _ -> pure []
                    pure $
                      [ at path (shown path <> " contains " <> quoted (Text.pack link) <> ", a symlink; install doesn't copy symlinks")
                      | link <- links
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
    -- An agent's folder holds the file of each tool in works_with and no
    -- other, and each file is one its tool loads, named after the entry.
    checkAgent e path target = concat <$> mapM one [ClaudeCode, Codex]
      where
        listed tool = toolName tool `elem` fromMaybe [] (entryWorksWith e)
        one tool = case agentFile tool of
          Nothing -> pure []
          Just file -> do
            exists <- doesFileExist (target </> file)
            case (exists, listed tool) of
              (False, True) -> pure [at path (shown path <> " has no " <> Text.pack file <> ", which works_with " <> toolName tool <> " needs")]
              (True, False) -> pure [at path (shown path <> " has " <> Text.pack file <> ", but works_with doesn't list " <> toolName tool)]
              (False, False) -> pure []
              (True, True) -> do
                contents <- Text.decodeUtf8Lenient <$> BS.readFile (target </> file)
                pure $ case (readAgent tool contents, entryName e) of
                  (Left why, _) ->
                    [at path (Text.pack file <> " in " <> shown path <> " isn't an agent " <> toolLabel tool <> " loads: " <> agentProblemText why)]
                  (Right set, Just name)
                    | set /= locValue name ->
                        [at name (Text.pack file <> " in " <> shown path <> " sets name " <> quoted set <> "; it must match the entry's name " <> quoted (locValue name))]
                  _ -> []
    -- A hook's folder holds hooks/hooks.json, which each tool in
    -- works_with runs, and none of the parts Claude Code would load as
    -- more than a hook.
    checkHook e path target = do
      parts <- filterM (present target) leftOutParts
      let partProblems =
            [ at path (shown path <> " has " <> Text.pack part <> ", which Claude Code would load as more than a hook")
            | part <- parts
            ]
          file = target </> "hooks" </> "hooks.json"
      exists <- doesFileExist file
      fileProblems <-
        if not exists
          then pure [at path (shown path <> " has no hooks/hooks.json, which a hook needs")]
          else do
            bytes <- BS.readFile file
            pure
              [ at path ("hooks/hooks.json in " <> shown path <> " isn't a hook " <> toolLabel tool <> " runs: " <> hookProblemText why)
              | tool <- [ClaudeCode, Codex]
              , toolName tool `elem` fromMaybe [] (entryWorksWith e)
              , Left why <- [readHooks tool bytes]
              ]
      pure (partProblems <> fileProblems)
    -- A CLI's folder holds bin/NAME, a file its owner can run.
    checkCli e path target = case entryName e of
      Nothing -> pure []
      Just name -> do
        let program = "bin/" <> Text.unpack (locValue name)
            file = target </> program
        exists <- doesFileExist file
        if not exists
          then pure [at path (shown path <> " has no " <> Text.pack program <> ", which a cli needs")]
          else do
            runnable <- executable <$> getPermissions file
            pure [at path (Text.pack program <> " in " <> shown path <> " isn't executable; run chmod +x on it and commit it") | not runnable]
    present target part = case reverse part of
      '/' : folder -> doesDirectoryExist (target </> reverse folder)
      _ -> doesFileExist (target </> part)
    shown p = "path " <> quoted (Text.pack (locValue p))

-- | True when the path, with symlinks resolved, is the root or under it.
-- The root must already be canonical.
isInside :: FilePath -> FilePath -> IO Bool
isInside root path = do
  real <- canonicalizePath path
  pure (splitDirectories root `isPrefixOf` splitDirectories real)

-- | Every symlink under a directory, relative to it. Doesn't follow
-- them.
symlinksUnder :: FilePath -> IO [FilePath]
symlinksUnder top = sort <$> go ""
  where
    go rel = do
      names <- listDirectory (top </> rel)
      concat <$> traverse (visit . (rel </>)) names
    visit rel = do
      let full = top </> rel
      link <- pathIsSymbolicLink full
      if link
        then pure [rel]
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
