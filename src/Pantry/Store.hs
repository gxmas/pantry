-- | Commands for a catalog's maintainers: @pantry store@, @pantry drift@,
-- and @pantry watch@. See docs/cli.md.
module Pantry.Store
  ( MaintainProblem (..)

    -- * Store
  , StoreResult (..)
  , store
  , addPathLine

    -- * Drift
  , Drift (..)
  , drift

    -- * Watch
  , Moved (..)
  , watch
  ) where

import Control.Exception (IOException, SomeException, displayException, try)
import Control.Monad (forM, forM_, unless)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Either (lefts)
import Data.List (find, nub, sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Pantry.Agent (agentFile)
import Pantry.Catalog
import Pantry.Catalogs (CatalogError (GitFailed, GitMissing), Dirs)
import Pantry.Diagnostic (Diagnostic (..), Pos (..), errorsOnly)
import Pantry.Entries (CatalogRef (..), Entry (..))
import Pantry.Git qualified as Git
import Pantry.Install
  ( InstallProblem (..)
  , Origin (..)
  , agentSource
  , copyHookTree
  , copyTree
  , findLicense
  , hexHash
  , isUnder
  , listTree
  , locateSource
  , symlinksIn
  , sourcesCache
  )
import Pantry.Validate (validateDir)
import System.Directory
  ( canonicalizePath
  , copyFile
  , createDirectory
  , createDirectoryIfMissing
  , doesFileExist
  , doesPathExist
  , removePathForcibly
  , renameDirectory
  , renameFile
  )
import System.FilePath (joinPath, splitDirectories, takeDirectory, takeFileName, (</>))

-- | Why @store@, @drift@, or @watch@ stops, or skips an entry. Entry names
-- are bare, as in @catalog.yaml@.
data MaintainProblem
  = -- | The catalog fails the checks of @pantry validate@: the catalog
    -- file's path, and the errors. Warnings don't stop it.
    CatalogProblems FilePath [Diagnostic]
  | -- | No entry has this name: the name, and the catalog file's path.
    NoSuchEntry Text FilePath
  | -- | @store@ was given a stored entry: the name, and its @path@.
    AlreadyStored Text FilePath
  | -- | @store@ was given a planned entry.
    NothingToCopy Text
  | -- | @store@'s target folder exists, as @components/ENTRY@.
    FolderExists FilePath
  | -- | @drift@ was given a referenced or planned entry.
    NotStored Text
  | -- | @drift@ or @watch@ was given an entry without @source.commit@.
    NoSourceCommit Text
  | -- | @watch@ found @source.commit@ isn't on the default branch: the
    -- name, and @source.repo@.
    NotOnDefaultBranch Text Text
  | -- | Fetching or copying upstream failed, as for @pantry install@:
    -- 'Pantry.Install.FetchFailed', 'Pantry.Install.HasSymlink',
    -- 'Pantry.Install.NoLicense', or 'Pantry.Install.CopyFailed'.
    SourceFailed InstallProblem
  | -- | @store@ copied the files but couldn't add the @path@ line: the
    -- name, and the folder as @components/ENTRY@.
    PathNotAdded Text FilePath
  deriving stock (Eq, Show)

-- | What @store@ did.
data StoreResult = StoreResult
  { storeEntry :: Text
  , storeFolder :: FilePath
  -- ^ @components/ENTRY@, relative to the catalog directory.
  , storeFrom :: Text
  -- ^ @REPO PATH at COMMIT@, with the first 7 characters of the commit.
  }
  deriving stock (Eq, Show)

-- | Copies a referenced entry of the catalog in the directory into
-- @components/ENTRY@ and adds @path: components/ENTRY@ to the entry in
-- @catalog.yaml@. Copies the files @pantry install@ takes from upstream,
-- plus @LICENSE@. Fetches upstream into 'Pantry.Install.sourcesCache'
-- when the commit isn't there.
--
-- Changes nothing when it returns 'Left', except for 'PathNotAdded',
-- where the copy stays and @catalog.yaml@ is unchanged.
store :: Dirs -> FilePath -> Text -> IO (Either MaintainProblem StoreResult)
store dirs dir name = withCatalog dir $ \catalogFile ref cat -> do
  case findComponent name cat of
    Nothing -> pure (Left (NoSuchEntry name catalogFile))
    Just c -> case (componentAvailability c, componentSource c) of
      (Stored {storedPath = p}, _) -> pure (Left (AlreadyStored name (locValue p)))
      (Referenced {referencedCommit = h}, Just src) -> do
        let rel = "components/" <> Text.unpack name
            dest = dir </> "components" </> Text.unpack name
        taken <- doesPathExist dest
        if taken
          then pure (Left (FolderExists rel))
          else do
            copied <- copyFromUpstream dirs (Entry ref c) dest
            case copied of
              Left problem -> pure (Left problem)
              Right () -> do
                added <- addPath catalogFile c rel
                case added of
                  PathAdded -> pure (Right (StoreResult name rel (sourceRepo src <> " " <> sourcePath src <> " at " <> Text.take 7 (commitHashText h))))
                  NoSafeLine -> pure (Left (PathNotAdded name rel))
                  RolledBack ds -> removePathForcibly dest >> pure (Left (CatalogProblems catalogFile ds))
      _ -> pure (Left (NothingToCopy name))

-- | Returns @catalog.yaml@'s text with @path: PATH@ added right after the
-- @type@ line of the entry whose @name@ value sits at the position, with
-- the same indentation as @type@. Every other byte stays. 'Nothing' when
-- the entry isn't in block style, such as @{name: x, ...}@, or has no
-- @type@ line in block style.
addPathLine :: Text -> Pos -> FilePath -> Maybe Text
addPathLine text (Pos nameLine nameColumn) path = do
  let ls = Text.splitOn "\n" text
  nameText <- nth (nameLine - 1) ls
  let before = Text.take (nameColumn - 1) nameText
      key = Text.stripEnd before
  -- The name must be a block-style key: "name:" after spaces and an
  -- optional "- ", with nothing else before it on the line.
  keyText <- Text.stripSuffix "name:" key
  keyColumn <- itemIndent keyText
  let indentOf l = Text.length (Text.takeWhile (== ' ') l)
      ignorable l = let t = Text.strip l in Text.null t || "#" `Text.isPrefixOf` t
      -- The lines of the entry: back to its "- " line, and forward until
      -- a line that sits left of the keys.
      startLine = findStart (nameLine - 1)
      findStart i
        | itemStarts i = i
        | i <= 0 = i
        | otherwise = case nth (i - 1) ls of
            Just l | ignorable l || indentOf l >= keyColumn || itemStartsText l -> findStart (i - 1)
            _ -> i
      itemStarts i = case nth i ls of
        Just l -> isJust (Text.stripPrefix "- " (Text.drop (keyColumn - 2) l)) && Text.all (== ' ') (Text.take (keyColumn - 2) l)
        Nothing -> False
      endLine = length (takeWhile inside (drop (nameLine) ls)) + nameLine
      inside l = ignorable l || (indentOf l >= keyColumn && not (itemStartsText l))
      itemStartsText l = indentOf l == keyColumn - 2 && "- " `Text.isPrefixOf` Text.drop (keyColumn - 2) l
      isTypeLine l = case Text.stripPrefix "type:" (Text.drop keyColumn l) of
        Just rest -> (Text.all (== ' ') (Text.take keyColumn l) || itemStartsText l) && plainScalar rest
        Nothing -> False
      plainScalar rest = let v = Text.strip (stripCr rest) in not (Text.null v) && not (Text.any (`elem` ("{}[]" :: String)) (Text.take 1 v))
      stripCr = Text.dropWhileEnd (== '\r')
  typeIndex <- find (\i -> maybe False isTypeLine (nth i ls)) [startLine .. endLine - 1]
  typeText' <- nth typeIndex ls
  let cr = if "\r" `Text.isSuffixOf` typeText' then "\r" else ""
      newLine = Text.replicate keyColumn " " <> "path: " <> Text.pack path <> cr
  pure (Text.intercalate "\n" (take (typeIndex + 1) ls <> [newLine] <> drop (typeIndex + 1) ls))
  where
    nth i xs = if i < 0 then Nothing else case drop i xs of
      x : _ -> Just x
      [] -> Nothing
    -- The column where the entry's keys start, from the text before
    -- "name:": spaces, or spaces then "- ".
    itemIndent t
      | Text.all (== ' ') t = Just (Text.length t)
      | Just spaces <- Text.stripSuffix "- " t, Text.all (== ' ') spaces = Just (Text.length t)
      | otherwise = Nothing

-- | One stored entry compared with upstream at its @source.commit@.
data Drift = Drift
  { driftEntry :: Text
  , driftFiles :: Int
  -- ^ How many files differ. 0 when the copy matches.
  , driftDiff :: Text
  -- ^ The differences in the form of @git diff@, upstream as the old
  -- side. Empty when the copy matches.
  }
  deriving stock (Eq, Show)

-- | Compares stored entries of the catalog in the directory with the
-- files @pantry store@ would copy from upstream at their
-- @source.commit@. With a name, returns that entry alone. Without one,
-- returns every stored entry that has a @source.commit@, sorted by name.
-- Fetches upstream into 'Pantry.Install.sourcesCache' when the commit
-- isn't there. Writes nothing in the catalog directory.
drift :: Dirs -> FilePath -> Maybe Text -> IO (Either MaintainProblem [Drift])
drift dirs dir wanted = withCatalog dir $ \catalogFile ref cat -> do
  let comps = catalogComponents cat
      comparable c = case (componentAvailability c, componentSource c) of
        (Stored {storedPath = p, storedBase = Just h}, Just src) -> Just (c, locValue p, h, src)
        _ -> Nothing
  case wanted of
    Just name -> case findComponent name cat of
      Nothing -> pure (Left (NoSuchEntry name catalogFile))
      Just c -> case componentAvailability c of
        Stored {} -> case comparable c of
          Just t -> fmap (: []) <$> compareOne ref t
          Nothing -> pure (Left (NoSourceCommit name))
        _ -> pure (Left (NotStored name))
    Nothing -> do
      let targets = sortOn (\(c, _, _, _) -> locValue (componentName c)) (mapMaybe comparable comps)
      sequenceA <$> mapM (compareOne ref) targets
  where
    compareOne ref (c, path, h, src) = do
      let name = locValue (componentName c)
          asReferenced = c {componentAvailability = Referenced h Ready}
      workDir <- freshDir (sourcesCache dirs </> "drift")
      let upstream = workDir </> "upstream"
      copied <- copyFromUpstream dirs (Entry ref asReferenced) upstream
      result <- case copied of
        Left problem -> pure (Left problem)
        Right () -> do
          let label = sourceRepo src <> " " <> sourcePath src <> " at " <> Text.take 7 (commitHashText h)
          diffs <- diffTrees upstream (dir </> path) label (posixPath path)
          pure $ case diffs of
            Left err -> Left (SourceFailed (FetchFailed name (gitProblem err)))
            Right ds -> Right (Drift name (length ds) (Text.concat ds))
      removePathForcibly workDir
      pure result

-- | An entry whose upstream has commits that change @source.path@ since
-- @source.commit@.
data Moved = Moved
  { movedEntry :: Text
  , movedPath :: Text
  -- ^ @source.path@.
  , movedCount :: Int
  , movedOld :: Text
  -- ^ @source.commit@, in full.
  , movedNew :: Text
  -- ^ The latest commit on the default branch that changes the path, in
  -- full.
  }
  deriving stock (Eq, Show)

-- | Checks entries of the catalog in the directory for upstream commits
-- on the default branch that change @source.path@ since @source.commit@.
-- With a name, checks that entry alone. Without one, checks every entry
-- with a @source.commit@. Fetches each upstream repository's history
-- once, into 'Pantry.Install.sourcesCache'. Writes nothing in the catalog
-- directory.
--
-- 'Left' holds a problem found before fetching. 'Right' holds the moved
-- entries, sorted by name, and a problem for each entry Pantry couldn't
-- check.
watch :: Dirs -> FilePath -> Maybe Text -> IO (Either MaintainProblem ([Moved], [MaintainProblem]))
watch dirs dir wanted = withCatalog dir $ \catalogFile _ cat -> do
  let pinned c = case (componentAvailability c, componentSource c) of
        (Stored {storedBase = Just h}, Just src) -> Just (c, h, src)
        (Referenced {referencedCommit = h}, Just src) -> Just (c, h, src)
        _ -> Nothing
  targets <- pure $ case wanted of
    Just name -> case findComponent name cat of
      Nothing -> Left (NoSuchEntry name catalogFile)
      Just c -> maybe (Left (NoSourceCommit name)) (Right . (: [])) (pinned c)
    Nothing -> Right (mapMaybe pinned (catalogComponents cat))
  case targets of
    Left problem -> pure (Left problem)
    Right ts -> do
      let repos = nub [sourceRepo src | (_, _, src) <- ts]
      heads <- fmap Map.fromList . forM repos $ \repo -> do
        let cache = sourcesCache dirs </> "history" </> Text.unpack (Text.take 16 (hexHash (Text.encodeUtf8 repo)))
        createDirectoryIfMissing True (takeDirectory cache)
        latest <- Git.fetchHistory cache repo
        pure (repo, (cache, latest))
      checked <- forM ts $ \(c, h, src) -> do
        let name = locValue (componentName c)
            commit = commitHashText h
        case Map.lookup (sourceRepo src) heads of
          Just (_, Left err) -> pure (Left (SourceFailed (FetchFailed name (gitProblem err))))
          Just (cache, Right latest) -> do
            known <- Git.revParse cache commit
            onBranch <- case known of
              Left _ -> pure (Right False)
              Right _ -> Git.isAncestor cache commit latest
            case onBranch of
              Left err -> pure (Left (SourceFailed (FetchFailed name (gitProblem err))))
              Right False -> pure (Left (NotOnDefaultBranch name (sourceRepo src)))
              Right True -> do
                changes <- Git.commitsChanging cache commit latest (normalPath (sourcePath src))
                pure $ case changes of
                  Left err -> Left (SourceFailed (FetchFailed name (gitProblem err)))
                  Right [] -> Right Nothing
                  Right cs@(newest : _) -> Right (Just (Moved name (sourcePath src) (length cs) commit newest))
          Nothing -> pure (Right Nothing)
      let moved = sortOn movedEntry [m | Right (Just m) <- checked]
      pure (Right (moved, lefts checked))

-- Helpers -------------------------------------------------------------------

-- | Runs the checks of @pantry validate@ on the catalog in the directory,
-- then the action with the catalog file's path, a reference for
-- install's helpers, and the catalog.
withCatalog :: FilePath -> (FilePath -> CatalogRef -> Catalog -> IO (Either MaintainProblem a)) -> IO (Either MaintainProblem a)
withCatalog dir action = do
  let catalogFile = dir </> "catalog.yaml"
  problems <- errorsOnly <$> validateDir dir
  if not (null problems)
    then pure (Left (CatalogProblems catalogFile problems))
    else do
      bytes <- BL.fromStrict <$> BS.readFile catalogFile
      case parseCatalog bytes of
        Left errs -> pure (Left (CatalogProblems catalogFile [Diagnostic catalogFile pos m | (pos, m) <- errs]))
        Right cat -> do
          dirName <- takeFileName <$> canonicalizePath dir
          let name = maybe (Text.pack dirName) locValue (catalogName cat)
          action catalogFile (CatalogRef name Nothing dir) cat

findComponent :: Text -> Catalog -> Maybe Component
findComponent name cat = find ((== name) . locValue . componentName) (catalogComponents cat)

-- | Copies the files @pantry install@ takes from upstream for a
-- referenced entry into a new folder, plus @LICENSE@. Copies into a
-- temporary folder beside it first, and leaves nothing on failure.
copyFromUpstream :: Dirs -> Entry -> FilePath -> IO (Either MaintainProblem ())
copyFromUpstream dirs entry@(Entry ref c) dest = do
  located <- locateSource dirs entry
  case located of
    Left problem -> pure (Left (SourceFailed problem))
    Right origin -> do
      -- Never copy what a link points to, as for pantry install.
      inside <- isUnder (sourceTop origin) (fromMaybe (sourceFolder origin) (sourceFile origin))
      links <- if inside then symlinksIn (sourceFolder origin) else pure [Text.unpack sourceLabel]
      license <- findLicense origin
      case (links, license) of
        (link : _, _) -> pure (Left (SourceFailed (HasSymlink qname link)))
        (_, Nothing) -> pure (Left (SourceFailed (NoLicense qname sourceLabel)))
        (_, Just (licensePath, _)) -> do
          let staging = takeDirectory dest </> ("." <> takeFileName dest <> ".pantry-staging")
          removePathForcibly staging
          createDirectoryIfMissing True (takeDirectory dest)
          result <- try $ do
            case componentType c of
              Agent -> do
                createDirectory staging
                forM_ (componentWorksWith c) $ \tool ->
                  case (,) <$> agentFile tool <*> agentSource origin tool of
                    Just (file, from) -> do
                      exists <- doesFileExist from
                      if exists then copyFile from (staging </> file) else pure ()
                    Nothing -> pure ()
              Hook -> copyHookTree (sourceFolder origin) staging
              _ -> copyTree (sourceFolder origin) staging
            hasLicense <- doesFileExist (staging </> "LICENSE")
            unless hasLicense (copyFile licensePath (staging </> "LICENSE"))
            renameDirectory staging dest
          case result of
            Right () -> pure (Right ())
            Left (e :: SomeException) -> do
              removePathForcibly staging
              pure (Left (SourceFailed (CopyFailed qname (Text.pack (displayException e)))))
  where
    qname = refName ref <> "/" <> locValue (componentName c)
    sourceLabel = maybe "" sourcePath (componentSource c)

data PathAdded = PathAdded | NoSafeLine | RolledBack [Diagnostic]

-- | Adds the @path@ line to the entry in the catalog file, through a
-- temporary file. Reads the file again, and puts the old one back when
-- the entry doesn't parse as stored.
addPath :: FilePath -> Component -> FilePath -> IO PathAdded
addPath catalogFile c rel = do
  old <- BS.readFile catalogFile
  case Text.decodeUtf8' old of
    Left _ -> pure NoSafeLine
    Right text -> case addPathLine text (locPos (componentName c)) rel of
      Nothing -> pure NoSafeLine
      Just new -> do
        writeAtomically catalogFile (Text.encodeUtf8 new)
        let name = locValue (componentName c)
            restore ds = writeAtomically catalogFile old >> pure (RolledBack ds)
        case parseCatalog (BL.fromStrict (Text.encodeUtf8 new)) of
          Left errs -> restore [Diagnostic catalogFile pos m | (pos, m) <- errs]
          Right cat -> case componentAvailability <$> findComponent name cat of
            Just Stored {storedPath = p} | locValue p == rel -> pure PathAdded
            _ -> restore [Diagnostic catalogFile Nothing (name <> " isn't stored after adding its path")]

writeAtomically :: FilePath -> BS.ByteString -> IO ()
writeAtomically file bytes = do
  let staging = file <> ".pantry-staging"
  BS.writeFile staging bytes
  renameFile staging file

-- | A new empty folder inside the given one.
freshDir :: FilePath -> IO FilePath
freshDir parent = do
  createDirectoryIfMissing True parent
  let go :: Int -> IO FilePath
      go n = do
        let candidate = parent </> show n
        made <- try (createDirectory candidate)
        case made of
          Right () -> pure candidate
          Left (_ :: IOException) -> go (n + 1)
  go 0

-- | One diff per file that differs between upstream's files and the
-- copy, sorted by path, with headers that name upstream and the copy.
diffTrees :: FilePath -> FilePath -> Text -> Text -> IO (Either Git.GitError [Text])
diffTrees upstream copy label copyPath = do
  old <- map fst . filter (not . snd) <$> listTree True upstream
  new <- map fst . filter (not . snd) <$> listTree True copy
  let paths = Map.toAscList (Map.fromListWith (<>) ([(p, [True]) | p <- old] <> [(p, [False]) | p <- new]))
  results <- forM paths $ \(rel, sides) -> do
    let inOld = True `elem` sides
        inNew = False `elem` sides
        oldPath = if inOld then upstream </> rel else "/dev/null"
        newPath = if inNew then copy </> rel else "/dev/null"
    same <-
      if inOld && inNew
        then (==) <$> BS.readFile oldPath <*> BS.readFile newPath
        else pure False
    if same
      then pure (Right Nothing)
      else fmap (Just . relabel rel inOld inNew) <$> Git.diffFiles oldPath newPath
  pure (mapMaybe id <$> sequenceA results)
  where
    relabel rel inOld inNew out =
      let relText = posixPath rel
          oldHeader = if inOld then "--- a/" <> relText <> " (" <> label <> ")" else "--- /dev/null"
          newHeader = if inNew then "+++ b/" <> copyPath <> "/" <> relText else "+++ /dev/null"
          body = drop 1 (dropWhile (not . ("+++ " `Text.isPrefixOf`)) (Text.lines out))
       in if any ("+++ " `Text.isPrefixOf`) (Text.lines out)
            then Text.unlines (oldHeader : newHeader : body)
            else "Binary files a/" <> relText <> " and b/" <> copyPath <> "/" <> relText <> " differ\n"

-- | A path with @/@ between its parts, as @catalog.yaml@ writes paths.
posixPath :: FilePath -> Text
posixPath = Text.intercalate "/" . map Text.pack . filter (/= ".") . splitDirectories

-- | @source.path@ without leading or trailing @/@ or @.@ parts: empty for
-- the repository's root.
normalPath :: Text -> FilePath
normalPath p = joinPath [d | d <- splitDirectories (Text.unpack (Text.dropAround (== '/') p)), d /= "."]

gitProblem :: Git.GitError -> CatalogError
gitProblem = \case
  Git.GitNotFound -> GitMissing
  Git.GitError m -> GitFailed m
