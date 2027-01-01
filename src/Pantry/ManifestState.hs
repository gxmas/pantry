-- | The record of which installs came from the user's manifest:
-- @manifest-installs.yaml@, beside @installed.yaml@. It is a file of its
-- own because Pantry 0.7.0 and earlier treat an @installed.yaml@ holding
-- an unknown field as empty, and rewrite it without the user's other
-- installs.
--
-- A record can outlive its install. Readers compare the records with
-- 'Pantry.Install.readInstalls'.
module Pantry.ManifestState
  ( Managed (..)
  , managedFile
  , readManaged
  , writeManaged
  , addManaged
  , removeManagedFolders
  ) where

import Control.Exception (IOException, try)
import Control.Monad (unless)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (ord)
import Data.List (sort)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Numeric (showHex)
import Pantry.Catalogs (Dirs (..))
import Pantry.Yaml (Decode, Node, decodeDocument, list, optional, required, runDecode, text, withFields, withFormat)
import System.Directory (createDirectoryIfMissing, renameFile)
import System.FilePath (takeDirectory, (</>))

-- | One install that came from the manifest.
data Managed = Managed
  { managedFolder :: FilePath
  -- ^ Identifies the install. A folder holds one install. Compared as
  -- written, so pass 'Pantry.Install.installedFolder' unchanged.
  , managedCatalog :: Text
  -- ^ The catalog's local name, as in 'Pantry.Install.Installed'.
  , managedEntry :: Text
  }
  deriving stock (Eq, Ord, Show)

-- | @manifest-installs.yaml@, beside the state file.
managedFile :: Dirs -> FilePath
managedFile dirs = takeDirectory (dirsState dirs) </> "manifest-installs.yaml"

-- | Returns every record. Empty when the file is missing or can't be
-- read.
readManaged :: Dirs -> IO [Managed]
readManaged dirs = either unreadable parse <$> try (BS.readFile (managedFile dirs))
  where
    unreadable :: IOException -> [Managed]
    unreadable _ = []
    parse bytes = either (const []) id $ do
      root <- decodeDocument "manifest installs" (BL.fromStrict bytes)
      runDecode $ withFields "manifest installs" ["format", "installs"] root $ \fs ->
        withFormat fs (fromMaybe [] <$> optional "installs" (list managed) fs)
    managed :: Text -> Node -> Decode Managed
    managed key node =
      withFields key ["folder", "catalog", "entry"] node $ \fs ->
        Managed
          <$> required "folder" (\k n -> Text.unpack <$> text k n) fs
          <*> required "catalog" text fs
          <*> required "entry" text fs

-- | Replaces the whole file with these records, sorted. It writes a file
-- beside it and renames it over the old one, so a crash never leaves half
-- a file.
writeManaged :: Dirs -> [Managed] -> IO ()
writeManaged dirs records = do
  let path = managedFile dirs
      tmp = path <> ".tmp"
  createDirectoryIfMissing True (takeDirectory path)
  -- UTF-8 whatever the locale, since that is how it is read.
  BS.writeFile tmp (Text.encodeUtf8 (render (sort records)))
  renameFile tmp path

-- | Adds records. Each replaces any earlier record of the same folder.
-- When that changes nothing, the file isn't written.
addManaged :: Dirs -> [Managed] -> IO ()
addManaged dirs new = modifyManaged dirs $ \old ->
  Map.elems (Map.fromList [(managedFolder m, m) | m <- old <> new])

-- | Removes the records of these folders. When there are none, the file
-- isn't written.
removeManagedFolders :: Dirs -> [FilePath] -> IO ()
removeManagedFolders dirs folders =
  modifyManaged dirs (filter ((`notElem` folders) . managedFolder))

modifyManaged :: Dirs -> ([Managed] -> [Managed]) -> IO ()
modifyManaged dirs f = do
  old <- readManaged dirs
  let new = f old
  unless (new == old) (writeManaged dirs new)

render :: [Managed] -> Text
render [] = "format: 1\ninstalls: []\n"
render records = Text.unlines ("format: 1" : "installs:" : concatMap one records)
  where
    one m =
      [ "  - folder: " <> str (Text.pack (managedFolder m))
      , "    catalog: " <> str (managedCatalog m)
      , "    entry: " <> str (managedEntry m)
      ]
    -- Always double-quoted, so any path reads back unchanged.
    str t = "\"" <> Text.concatMap esc t <> "\""
    esc = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      c
        | c < ' ' || (c >= '\DEL' && c < '\xa0') -> "\\x" <> Text.justifyRight 2 '0' (Text.pack (showHex (ord c) ""))
        | otherwise -> Text.singleton c
