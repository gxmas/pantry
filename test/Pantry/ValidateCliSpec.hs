-- | Tests for how @pantry validate@ checks entries of type @cli@, written
-- from docs/catalog-format.md ("CLI files"), not from any implementation.
-- They check the message of each diagnostic, not its position.
module Pantry.ValidateCliSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Cli (validateReport)
import Pantry.Diagnostic (Diagnostic (..), Pos (..), Severity (..))
import Pantry.Validate (validateDir)
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , createFileLink
  , getPermissions
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  , setOwnerExecutable
  , setPermissions
  )
import System.FilePath (takeDirectory, (</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tempDir <- getTemporaryDirectory
        (file, handle) <- openTempFile tempDir "pantry-validate-cli"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

-- | A stored CLI entry @foo@ at @components/foo@.
storedCli :: Text
storedCli =
  Text.unlines
    [ "  - name: foo"
    , "    type: cli"
    , "    category: workflow"
    , "    path: components/foo"
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: About foo."
    ]

-- | A referenced CLI entry for a repository that doesn't exist.
referencedCli :: Text
referencedCli =
  Text.unlines
    [ "  - name: up-cli"
    , "    type: cli"
    , "    category: workflow"
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: About up-cli."
    , "    source:"
    , "      license: MIT"
    , "      repo: https://example.com/up"
    , "      path: tools/up-cli"
    , "      commit: 37a77f767cd0a409a746e00bff005f6a9166d218"
    ]

-- | A planned CLI entry.
plannedCli :: Text
plannedCli =
  Text.unlines
    [ "  - name: later"
    , "    type: cli"
    , "    category: workflow"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: About later."
    ]

-- | What validation reports for a catalog with these entry blocks, these
-- files, and these files made executable.
reported :: [Text] -> [(FilePath, Text)] -> [FilePath] -> IO [Diagnostic]
reported blocks files runnable = withScratch $ \dir -> do
  writeUtf8 (dir </> "catalog.yaml") $
    Text.unlines $
      ["format: 1", "categories:", "  workflow: Shape how work flows.", "components:"]
        <> concatMap Text.lines blocks
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (takeDirectory (dir </> file))
    writeUtf8 (dir </> file) contents
  forM_ runnable $ \file -> getPermissions (dir </> file) >>= setPermissions (dir </> file) . setOwnerExecutable True
  validateDir dir

program :: Text
program = "#!/bin/sh\necho foo\n"

messages :: [Diagnostic] -> [Text]
messages = map diagnosticMessage

mentions :: Text -> [Diagnostic] -> Bool
mentions t = any (Text.isInfixOf t) . messages

spec :: Spec
spec = cliEntries >> exitDecision

cliEntries :: Spec
cliEntries = describe "validate: CLIs" $ do
  it "accepts a stored CLI with an executable bin/NAME and a LICENSE" $ do
    ds <- reported [storedCli] [("components/foo/LICENSE", "MIT\n"), ("components/foo/bin/foo", program)] ["components/foo/bin/foo"]
    messages ds `shouldBe` []

  it "accepts other files beside bin/NAME" $ do
    ds <-
      reported
        [storedCli]
        [("components/foo/LICENSE", "MIT\n"), ("components/foo/bin/foo", program), ("components/foo/prompt.md", "Hi\n"), ("components/foo/bin/helper", "x\n")]
        ["components/foo/bin/foo"]
    messages ds `shouldBe` []

  it "reports a stored CLI with no bin/NAME" $ do
    ds <- reported [storedCli] [("components/foo/LICENSE", "MIT\n"), ("components/foo/foo", program)] []
    ds `shouldSatisfy` mentions "path \"components/foo\" has no bin/foo, which a cli needs"

  -- SPEC GAP: the docs say bin/NAME must be a regular file. A folder there
  -- is reported the same way as a missing file.
  it "reports a folder at bin/NAME as missing" $ do
    ds <- reported [storedCli] [("components/foo/LICENSE", "MIT\n"), ("components/foo/bin/foo/inner", program)] []
    ds `shouldSatisfy` mentions "has no bin/foo, which a cli needs"

  it "reports a bin/NAME that isn't executable" $ do
    ds <- reported [storedCli] [("components/foo/LICENSE", "MIT\n"), ("components/foo/bin/foo", program)] []
    ds `shouldSatisfy` mentions "bin/foo in path \"components/foo\" isn't executable"

  it "still reports a missing LICENSE beside bin/NAME" $ do
    ds <- reported [storedCli] [("components/foo/bin/foo", program)] ["components/foo/bin/foo"]
    ds `shouldSatisfy` mentions "has no LICENSE file"
    ds `shouldNotSatisfy` mentions "bin/foo"

  it "reports a symlink at bin/NAME as a symlink" $ withScratch $ \dir -> do
    writeUtf8 (dir </> "catalog.yaml") $
      Text.unlines (["format: 1", "categories:", "  workflow: Shape how work flows.", "components:"] <> Text.lines storedCli)
    createDirectoryIfMissing True (dir </> "components" </> "foo" </> "bin")
    writeUtf8 (dir </> "components" </> "foo" </> "LICENSE") "MIT\n"
    writeUtf8 (dir </> "components" </> "foo" </> "real") program
    createFileLink "../real" (dir </> "components" </> "foo" </> "bin" </> "foo")
    ds <- validateDir dir
    ds `shouldSatisfy` mentions "a symlink"

  it "doesn't check the files of a referenced CLI" $ do
    ds <- reported [referencedCli] [] []
    messages ds `shouldBe` []

  it "accepts a planned CLI" $ do
    ds <- reported [plannedCli] [] []
    messages ds `shouldBe` []

-- | Tests for what @pantry validate@ prints and whether it fails, from
-- the problems found. No check gives a warning yet, so these build one.
exitDecision :: Spec
exitDecision = describe "validate: warnings and errors" $ do
  let warning = MkDiagnostic "cat/catalog.yaml" (Just (Pos 4 5)) "a test warning" Warning
      laterWarning = MkDiagnostic "cat/catalog.yaml" (Just (Pos 9 5)) "another test warning" Warning
      err = Diagnostic "cat/catalog.yaml" (Just (Pos 6 5)) "a test error"

  it "passes with no problems and says the catalog is valid" $
    validateReport "cat" [] `shouldBe` (["cat/catalog.yaml: valid"], True)

  it "passes with only warnings, printing them and then the valid line" $
    validateReport "cat" [warning, laterWarning]
      `shouldBe`
        ( [ "cat/catalog.yaml:4:5: warning: a test warning"
          , "cat/catalog.yaml:9:5: warning: another test warning"
          , "cat/catalog.yaml: valid"
          ]
        , True
        )

  it "fails with warnings and an error, printing them in file order" $
    validateReport "cat" [warning, err, laterWarning]
      `shouldBe`
        ( [ "cat/catalog.yaml:4:5: warning: a test warning"
          , "cat/catalog.yaml:6:5: error: a test error"
          , "cat/catalog.yaml:9:5: warning: another test warning"
          ]
        , False
        )

  it "fails with only an error, printing it and no valid line" $
    validateReport "cat" [err] `shouldBe` (["cat/catalog.yaml:6:5: error: a test error"], False)
