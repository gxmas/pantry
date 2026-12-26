-- | Fixtures for the tests of @pantry store@, @pantry drift@, and
-- @pantry watch@: a plain catalog directory, an upstream repository, and
-- helpers to compare directories. They build on "Pantry.InstallFixtures".
module Pantry.MaintainFixtures where

import Control.Monad (forM_, void)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Data.ByteString.Lazy qualified as BL
import Pantry.AgentFixtures (agentMd, agentToml)
import Pantry.Catalog
import Pantry.Diagnostic (Pos (..))
import Pantry.Hook (leftOutParts)
import Pantry.InstallFixtures
import System.Directory (createDirectoryIfMissing)
import System.FilePath (takeDirectory, (</>))
import Test.Hspec

-- ---------------------------------------------------------------------
-- Catalog directory

-- | Writes files under a directory, creating folders.
writeFiles :: FilePath -> [(FilePath, Text)] -> IO ()
writeFiles root files = forM_ files $ \(f, t) -> do
  createDirectoryIfMissing True (takeDirectory (root </> f))
  writeUtf8 (root </> f) t

-- | A plain catalog directory (no git, no subscription) of these entries.
-- Stored entries get their default files unless @extra@ overrides them.
catalogDir :: Sc -> [E] -> [(FilePath, Text)] -> IO FilePath
catalogDir sc es extra = catalogDirText sc (catalogYaml es) (concatMap (defaultOf extra) es <> extra)
  where
    -- Only skills get their default files; other types bring their own.
    defaultOf ex e = [f | eType e == "skill", f@(p, _) <- defaultFiles e, p `notElem` map fst ex]

-- | A catalog directory with this exact @catalog.yaml@ and these files.
catalogDirText :: Sc -> Text -> [(FilePath, Text)] -> IO FilePath
catalogDirText sc yaml files = do
  let dir = scRoot sc </> "mycatalog"
  createDirectoryIfMissing True dir
  writeFiles dir (("catalog.yaml", yaml) : files)
  pure dir

-- | Every file under the directory with its text, sorted by path.
snapshot :: FilePath -> IO [(FilePath, Text)]
snapshot dir = filesIn dir >>= mapM (\f -> (,) f <$> readUtf8 (dir </> f))

-- | The position of the value of an entry's @name@ in a catalog text:
-- the first line with a @name:@ key whose value is the name. Reads the
-- text as lines, so it works for texts that aren't valid catalogs.
posOfName :: Text -> Text -> Pos
posOfName name yaml =
  case [ Pos n (Text.length prefix + 1)
       | (n, l) <- zip [1 ..] (Text.splitOn "\n" yaml)
       , let (keyPart, rest) = Text.breakOn "name:" l
       , not (Text.null rest)
       , Text.all (`elem` (" -{," :: String)) keyPart
       , Text.strip (Text.takeWhile (`notElem` (",}\r" :: String)) (Text.drop 5 rest)) == name
       , let prefix = keyPart <> "name:" <> Text.takeWhile (== ' ') (Text.drop 5 rest)
       ] of
    p : _ -> p
    [] -> error ("fixture has no entry " <> Text.unpack name)

-- | The parsed availability of an entry in a catalog text.
availabilityOf :: Text -> Text -> Availability
availabilityOf name yaml = case parseCatalog (BL.fromStrict (Encoding.encodeUtf8 yaml)) of
  Left err -> error ("not a catalog: " <> show err)
  Right c -> case [componentAvailability x | x <- catalogComponents c, locValue (componentName x) == name] of
    a : _ -> a
    [] -> error ("no entry " <> Text.unpack name)

-- | Inserts a line after the @type@ line of the entry's block, in a text of
-- LF lines whose entries start with @  - name:@.
insertAfterType :: Text -> Text -> Text -> Text
insertAfterType name line = Text.unlines . go False . Text.lines
  where
    go _ [] = []
    go False (l : ls)
      | Text.stripEnd l == "  - name: " <> name = l : go True ls
      | otherwise = l : go False ls
    go True (l : ls)
      | "    type:" `Text.isPrefixOf` l = l : line : ls
      | otherwise = l : go True ls

-- ---------------------------------------------------------------------
-- Upstream

-- | The files of the hook folder @plugin@: the hook, a script, a readme,
-- and one file for every part Pantry leaves out.
pluginFiles :: [(FilePath, Text)]
pluginFiles =
  [ ("plugin/hooks/hooks.json", guardJsonText)
  , ("plugin/scripts/guard.sh", "#!/bin/sh\nexit 0\n")
  , ("plugin/README.md", "Read me\n")
  ]
    <> [("plugin" </> leftOutFile p, "left out: " <> Text.pack p <> "\n") | p <- leftOutParts]
  where
    leftOutFile p = if last p == '/' then p <> "keep.md" else p

guardJsonText :: Text
guardJsonText =
  "{\"hooks\":{\"PreToolUse\":[{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"\\\"${CLAUDE_PLUGIN_ROOT}\\\"/scripts/guard.sh\"}]}]}}\n"

-- | An upstream repository. The first commit holds the entries' folders;
-- @upC1@ is its hash. The second changes the tidy skill and adds a file;
-- its hash is returned.
mkMaintainUpstream :: Sc -> IO (Up, Text)
mkMaintainUpstream sc = do
  (dir, c1) <-
    mkRepo sc "maintain-upstream" $
      [ ("LICENSE", "Root license\n")
      , ("skills/tidy/SKILL.md", tidyMd "c1")
      , ("skills/tidy/notes.md", "Tidy notes.\n")
      , ("skills/tidy/sub/extra.md", "nested\n")
      , ("agents/review-bot.md", agentMd "review-bot")
      , ("agents/review-bot.toml", agentToml "review-bot")
      , ("crew/reviewer/agent.md", agentMd "crew-reviewer")
      , ("crew/reviewer/agent.toml", agentToml "crew-reviewer")
      , ("crew/reviewer/notes.md", "Not copied.\n")
      ]
        <> pluginFiles
  c2 <-
    commitFiles
      dir
      [ ("skills/tidy/SKILL.md", tidyMd "c2")
      , ("skills/tidy/later.md", "added at c2\n")
      ]
  pure (Up dir c1, c2)

-- | A referenced entry of the upstream, pinned at its first commit.
refTo :: Up -> Text -> Text -> E
refTo up n path = referenced n (upstreamUrl (upDir up)) path (upC1 up)

refSkill, refAgentMd, refAgentDir, refHookE :: Up -> E
refSkill up = refTo up "tidy" "skills/tidy"
refAgentMd up = (refTo up "review-bot" "agents/review-bot.md") {eType = "agent", eTools = ["claude-code"]}
refAgentDir up = (refTo up "crew-reviewer" "crew/reviewer") {eType = "agent"}
refHookE up = (refTo up "guard" "plugin") {eType = "hook"}

-- | A stored entry that records where it came from.
storedFrom :: Up -> Text -> Text -> E
storedFrom up n path = (stored n) {eSource = Just (upstreamUrl (upDir up), path, Just (upC1 up))}

-- | A stored entry with no @source.commit@.
storedNoCommit :: Up -> Text -> Text -> E
storedNoCommit up n path = (stored n) {eSource = Just (upstreamUrl (upDir up), path, Nothing)}

-- | The files a copy of the tidy skill at the first commit holds.
tidyCopy :: Text -> [(FilePath, Text)]
tidyCopy n =
  [ ("components" </> Text.unpack n </> "SKILL.md", tidyMd "c1")
  , ("components" </> Text.unpack n </> "notes.md", "Tidy notes.\n")
  , ("components" </> Text.unpack n </> "sub/extra.md", "nested\n")
  , ("components" </> Text.unpack n </> "LICENSE", "Root license\n")
  ]

-- | The same of the hook @plugin@: what Pantry copies.
pluginCopy :: Text -> [(FilePath, Text)]
pluginCopy n =
  [ ("components" </> Text.unpack n </> "hooks/hooks.json", guardJsonText)
  , ("components" </> Text.unpack n </> "scripts/guard.sh", "#!/bin/sh\nexit 0\n")
  , ("components" </> Text.unpack n </> "README.md", "Read me\n")
  , ("components" </> Text.unpack n </> "LICENSE", "Root license\n")
  ]

-- | Fails the test with the problem.
shouldBeRight :: Show a => Either a b -> IO b
shouldBeRight = either (\e -> expectationFailure ("Left " <> show e) >> fail "unreachable") pure

-- | Runs git in the upstream and ignores the output.
git_ :: FilePath -> [String] -> IO ()
git_ d a = void (git d a)
