-- | Tests for the @pantry validate@ rule on stored skills, written from
-- docs/catalog-format.md ("path"): a stored @skill@ must hold a @SKILL.md@,
-- and when its frontmatter sets @name@, the name must equal the entry's.
--
-- Fixtures are built at runtime in scratch directories. Only whether a
-- problem is reported is checked, never its message.
module Pantry.ValidateSkillSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.ByteString qualified as ByteString
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.Validate (validateDir)
import System.Directory
  ( canonicalizePath
  , createDirectory
  , createDirectoryIfMissing
  , getTemporaryDirectory
  , removeFile
  , removePathForcibly
  )
import System.FilePath ((</>))
import System.IO (hClose, openTempFile)
import Test.Hspec

withScratch :: (FilePath -> IO a) -> IO a
withScratch =
  bracket
    ( do
        tmp <- getTemporaryDirectory
        (file, handle) <- openTempFile tmp "pantry-validate-skill"
        hClose handle
        removeFile file
        createDirectory file
        canonicalizePath file
    )
    removePathForcibly

writeUtf8 :: FilePath -> Text -> IO ()
writeUtf8 path = ByteString.writeFile path . Encoding.encodeUtf8

-- | An entry block. @path@ is @components/NAME@ unless the entry is
-- referenced.
entryBlock :: Text -> Text -> Text
entryBlock name ty =
  Text.unlines
    [ "  - name: " <> name
    , "    type: " <> ty
    , "    category: workflow"
    , "    path: components/" <> name
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: About " <> name <> "."
    ]

referencedBlock :: Text -> Text
referencedBlock name =
  Text.unlines
    [ "  - name: " <> name
    , "    type: skill"
    , "    category: workflow"
    , "    status: ready"
    , "    works_with: [claude-code]"
    , "    invocation: manual"
    , "    description: About " <> name <> "."
    , "    source:"
    , "      license: MIT"
    , "      repo: https://example.com/up"
    , "      path: up/" <> name
    , "      commit: 37a77f767cd0a409a746e00bff005f6a9166d218"
    ]

-- | Build a catalog with these entry blocks and files, and validate it.
-- Returns whether any problem was reported.
hasProblems :: [Text] -> [(FilePath, Text)] -> IO Bool
hasProblems blocks files = withScratch $ \dir -> do
  writeUtf8 (dir </> "catalog.yaml") $
    Text.unlines $
      [ "format: 1"
      , "categories:"
      , "  workflow: Shape how work flows."
      , "components:"
      ]
        <> concatMap Text.lines blocks
  forM_ files $ \(file, contents) -> do
    createDirectoryIfMissing True (dir </> reverse (dropWhile (/= '/') (reverse file)))
    writeUtf8 (dir </> file) contents
  not . null <$> validateDir dir

skillFiles :: Text -> [(FilePath, Text)]
skillFiles skillMd =
  [ ("components/foo/LICENSE", "MIT License\n")
  , ("components/foo/SKILL.md", skillMd)
  ]

spec :: Spec
spec = describe "validate: stored skills" $ do
  describe "valid" $ do
    it "a skill whose SKILL.md name equals the entry's name" $
      hasProblems [entryBlock "foo" "skill"] (skillFiles "---\nname: foo\ndescription: d\n---\nBody\n")
        `shouldReturn` False

    it "a skill whose frontmatter sets no name" $
      hasProblems [entryBlock "foo" "skill"] (skillFiles "---\ndescription: d\n---\nBody\n")
        `shouldReturn` False

    it "a skill whose SKILL.md has no frontmatter at all" $
      hasProblems [entryBlock "foo" "skill"] (skillFiles "# Foo\nJust text.\n")
        `shouldReturn` False

    it "a skill with a name line only in the body, after the frontmatter" $
      -- Only the frontmatter counts.
      hasProblems
        [entryBlock "foo" "skill"]
        (skillFiles "---\ndescription: d\n---\nname: other\n")
        `shouldReturn` False

    it "a skill with a quoted name equal to the entry's" $
      -- SPEC GAP: frontmatter is YAML, so a quoted name is the same name.
      hasProblems [entryBlock "foo" "skill"] (skillFiles "---\nname: \"foo\"\n---\nBody\n")
        `shouldReturn` False

    it "an agent without a SKILL.md" $
      hasProblems
        [entryBlock "foo" "agent"]
        [("components/foo/LICENSE", "MIT License\n"), ("components/foo/agent.md", "---\nname: foo\ndescription: About foo.\n---\nBody\n")]
        `shouldReturn` False

    it "a referenced skill, which has no folder in the catalog" $
      hasProblems [referencedBlock "foo"] [] `shouldReturn` False

  describe "invalid" $ do
    it "a stored skill with no SKILL.md" $
      hasProblems
        [entryBlock "foo" "skill"]
        [("components/foo/LICENSE", "MIT License\n"), ("components/foo/other.md", "x\n")]
        `shouldReturn` True

    it "a stored skill whose SKILL.md name differs from the entry's" $
      hasProblems [entryBlock "foo" "skill"] (skillFiles "---\nname: bar\n---\nBody\n")
        `shouldReturn` True

    it "a name that only differs in case" $
      -- SPEC GAP: names are compared exactly.
      hasProblems [entryBlock "foo" "skill"] (skillFiles "---\nname: Foo\n---\nBody\n")
        `shouldReturn` True

    it "reports a problem when only one of two skills is wrong" $
      hasProblems
        [entryBlock "foo" "skill", entryBlock "bar" "skill"]
        ( skillFiles "---\nname: foo\n---\nBody\n"
            <> [ ("components/bar/LICENSE", "MIT License\n")
               , ("components/bar/SKILL.md", "---\nname: foo\n---\nBody\n")
               ]
        )
        `shouldReturn` True
