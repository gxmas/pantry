-- | Tests for the record of which installs came from the manifest, written
-- from the manifest proposal (now docs/design.md, "The manifest") and the
-- item's spec in backlog/manifest/items/pr03.md, not from the implementation.
--
-- Where the spec is silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.ManifestStateSpec (spec) where

import Control.Monad (forM_, void)
import Data.ByteString qualified as ByteString
import Data.List (sort)
import Data.Text qualified as Text
import Pantry.Catalogs (Dirs (..))
import Pantry.Install
import Pantry.InstallFixtures
import Pantry.ManifestState
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

spec :: Spec
spec = do
  fileSpec
  addSpec
  removeSpec
  installRecordSpec

tldr, recap, other :: Managed
tldr = Managed "/home/you/.claude/skills/tldr" "staples" "tldr"
recap = Managed "/home/you/.agents/skills/recap" "staples" "recap"
other = Managed "/home/you/.claude/skills/other" "team" "other"

-- | Writes the file by hand.
putFile :: Sc -> Text.Text -> IO ()
putFile sc contents = do
  createDirectoryIfMissing True (takeDirectory (managedFile (scDirs sc)))
  writeUtf8 (managedFile (scDirs sc)) contents

fileSpec :: Spec
fileSpec = describe "readManaged and writeManaged" $ do
  it "keeps the file beside installed.yaml" $
    withScene $ \sc -> do
      managedFile (scDirs sc)
        `shouldBe` takeDirectory (dirsState (scDirs sc)) </> "manifest-installs.yaml"
      takeDirectory (managedFile (scDirs sc))
        `shouldBe` takeDirectory (installRecordFile (scDirs sc))

  it "reads back what it wrote, sorted" $
    withScene $ \sc -> do
      let records = [tldr, other, recap]
      writeManaged (scDirs sc) records
      readManaged (scDirs sc) `shouldReturn` sort records

  it "writes the layout in the spec" $
    withScene $ \sc -> do
      writeManaged (scDirs sc) [tldr]
      readUtf8 (managedFile (scDirs sc))
        `shouldReturn` Text.unlines
          [ "format: 1"
          , "installs:"
          , "  - folder: \"/home/you/.claude/skills/tldr\""
          , "    catalog: \"staples\""
          , "    entry: \"tldr\""
          ]

  it "replaces the whole file" $
    withScene $ \sc -> do
      writeManaged (scDirs sc) [tldr, recap]
      writeManaged (scDirs sc) [other]
      readManaged (scDirs sc) `shouldReturn` [other]

  it "round-trips an empty list" $
    withScene $ \sc -> do
      writeManaged (scDirs sc) [tldr]
      writeManaged (scDirs sc) []
      readManaged (scDirs sc) `shouldReturn` []
      -- SPEC GAP: the layout of an empty file. Assumed to match
      -- installed.yaml's.
      readUtf8 (managedFile (scDirs sc)) `shouldReturn` "format: 1\ninstalls: []\n"

  it "round-trips folders with unusual characters" $
    withScene $ \sc -> do
      let records =
            sort
              [ Managed ("/home/you/" <> name) "staples" "tldr"
              | name <- ["a \"b\" \\c", "d: #e", "caf\233/\26085\26412", "tab\tline\nreturn\rend", "bell\a del\DEL nel\x85"]
              ]
      writeManaged (scDirs sc) records
      readManaged (scDirs sc) `shouldReturn` records

  it "leaves no temporary file behind" $
    withScene $ \sc -> do
      let folder = takeDirectory (managedFile (scDirs sc))
      createDirectoryIfMissing True folder
      earlier <- listDirectory folder
      writeManaged (scDirs sc) [tldr]
      now <- listDirectory folder
      sort now `shouldBe` sort ("manifest-installs.yaml" : earlier)

  it "reads a missing file as empty" $
    withScene $ \sc ->
      readManaged (scDirs sc) `shouldReturn` []

  describe "reads as empty" $
    forM_
      [ ("a file that isn't YAML", "installs: [\n")
      , ("an empty file", "")
      , ("a file with an unknown format", "format: 2\ninstalls: []\n")
      , ("a record with a field missing", "format: 1\ninstalls:\n  - folder: \"/a\"\n    catalog: \"staples\"\n")
      , -- SPEC GAP: an unknown field. Assumed to make the file unreadable,
        -- as in installed.yaml.
        ("a record with an unknown field", "format: 1\ninstalls:\n  - folder: \"/a\"\n    catalog: \"staples\"\n    entry: \"a\"\n    more: \"b\"\n")
      ]
      $ \(what, contents) -> it what $
        withScene $ \sc -> do
          putFile sc contents
          readManaged (scDirs sc) `shouldReturn` []

  it "reads a file that isn't UTF-8 as empty" $
    withScene $ \sc -> do
      putFile sc ""
      ByteString.writeFile (managedFile (scDirs sc)) (ByteString.pack [0xff, 0xfe, 0xfd, 0x00])
      readManaged (scDirs sc) `shouldReturn` []

  it "reads a path that can't be opened as a file as empty" $
    withScene $ \sc -> do
      createDirectoryIfMissing True (managedFile (scDirs sc))
      readManaged (scDirs sc) `shouldReturn` []

addSpec :: Spec
addSpec = describe "addManaged" $ do
  it "creates the file" $
    withScene $ \sc -> do
      addManaged (scDirs sc) [tldr]
      readManaged (scDirs sc) `shouldReturn` [tldr]

  it "keeps the records of other folders" $
    withScene $ \sc -> do
      writeManaged (scDirs sc) [tldr]
      addManaged (scDirs sc) [other, recap]
      readManaged (scDirs sc) `shouldReturn` sort [tldr, other, recap]

  it "replaces the record of the same folder" $
    withScene $ \sc -> do
      let moved = tldr {managedCatalog = "team", managedEntry = "summary"}
      writeManaged (scDirs sc) [tldr, other]
      addManaged (scDirs sc) [moved]
      readManaged (scDirs sc) `shouldReturn` sort [moved, other]

  it "keeps one record when the same folder is given twice" $
    withScene $ \sc -> do
      -- SPEC GAP: which one wins. Assumed to be the last.
      let moved = tldr {managedCatalog = "team"}
      addManaged (scDirs sc) [moved, tldr]
      readManaged (scDirs sc) `shouldReturn` [tldr]

  it "doesn't write when nothing changes" $
    withScene $ \sc -> do
      -- SPEC GAP: whether a call that changes nothing writes. Assumed not
      -- to, since a second sync writes nothing. The comment would be lost
      -- if the file were written.
      addManaged (scDirs sc) []
      doesFileExist (managedFile (scDirs sc)) `shouldReturn` False
      writeManaged (scDirs sc) [tldr]
      contents <- ("# untouched\n" <>) <$> readUtf8 (managedFile (scDirs sc))
      putFile sc contents
      addManaged (scDirs sc) [tldr]
      readUtf8 (managedFile (scDirs sc)) `shouldReturn` contents

removeSpec :: Spec
removeSpec = describe "removeManagedFolders" $ do
  it "removes the records of these folders only" $
    withScene $ \sc -> do
      writeManaged (scDirs sc) [tldr, other, recap]
      removeManagedFolders (scDirs sc) [managedFolder tldr, managedFolder recap]
      readManaged (scDirs sc) `shouldReturn` [other]

  it "ignores a folder with no record" $
    withScene $ \sc -> do
      writeManaged (scDirs sc) [tldr]
      removeManagedFolders (scDirs sc) ["/home/you/.claude/skills"]
      readManaged (scDirs sc) `shouldReturn` [tldr]

  it "doesn't create the file" $
    withScene $ \sc -> do
      -- SPEC GAP: assumed, for the same reason as in addManaged.
      removeManagedFolders (scDirs sc) ["/a"]
      doesFileExist (managedFile (scDirs sc)) `shouldReturn` False

installRecordSpec :: Spec
installRecordSpec = describe "the install record" $ do
  it "has the same bytes with and without addManaged" $
    withScene $ \sc -> do
      void (standard sc)
      env <- withTools sc
      let dirs = scDirs sc
          install = installOk sc env (req ["official/restate", "official/tidy"])
          record = ByteString.readFile (installRecordFile dirs)
      -- Both installs go to the same folders, because the record holds
      -- their paths.
      void install
      plain <- record
      void (uninstallOk sc (ureq ["restate", "tidy"]))
      readInstalls dirs `shouldReturn` []

      installed <- install
      addManaged dirs [Managed (installedFolder i) (installedCatalog i) (installedEntry i) | i <- installed]
      record `shouldReturn` plain
      map managedFolder <$> readManaged dirs `shouldReturn` sort (map installedFolder installed)

      -- And when Pantry writes the record again with the new file there.
      void install
      record `shouldReturn` plain
      readInstalls dirs >>= (`shouldMatchList` installed)

  it "leaves installed-cli.yaml alone" $
    withScene $ \sc -> do
      let dirs = scDirs sc
      addManaged dirs [tldr]
      doesFileExist (cliRecordFile dirs) `shouldReturn` False
      writeUtf8 (cliRecordFile dirs) "format: 1\ninstalls: []\n"
      addManaged dirs [other]
      removeManagedFolders dirs [managedFolder tldr]
      readUtf8 (cliRecordFile dirs) `shouldReturn` "format: 1\ninstalls: []\n"
