-- | Fixtures for the hook tests: JSON values, hooks files, stored and
-- referenced hook entries, and the places a hook installs to. They build
-- on "Pantry.InstallFixtures" and "Pantry.AgentFixtures".
module Pantry.HookFixtures where

import Control.Monad (void)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Encoding
import Pantry.AgentFixtures
import Pantry.Hook
import Pantry.Catalog (Tool)
import Pantry.Install
import Pantry.InstallFixtures
import System.FilePath ((</>))
import Test.Hspec

-- ---------------------------------------------------------------------
-- JSON

-- | A JSON value written as text. Fails the test on a typo.
val :: Text -> Aeson.Value
val t = case Aeson.eitherDecodeStrict (Encoding.encodeUtf8 t) of
  Right v -> v
  Left err -> error ("fixture isn't JSON: " <> err <> ": " <> Text.unpack t)

-- | A JSON object written as text.
obj :: Text -> Aeson.Object
obj t = case val t of
  Aeson.Object o -> o
  _ -> error ("fixture isn't an object: " <> Text.unpack t)

bytes :: Text -> BS.ByteString
bytes = Encoding.encodeUtf8

-- | A group with one command handler and no matcher.
cmdGroup :: Text -> Aeson.Value
cmdGroup c = Aeson.object ["hooks" Aeson..= [Aeson.object ["type" Aeson..= ("command" :: Text), "command" Aeson..= c]]]

-- | A group with a matcher and one command handler.
matchGroup :: Text -> Text -> Aeson.Value
matchGroup m c =
  Aeson.object
    [ "matcher" Aeson..= m
    , "hooks" Aeson..= [Aeson.object ["type" Aeson..= ("command" :: Text), "command" Aeson..= c]]
    ]

-- | The groups of one event in a hooks object, as Codex's @hooks.json@
-- holds them. Empty when the event or @hooks@ is missing.
groupsAt :: Text -> Aeson.Object -> [Aeson.Value]
groupsAt event o = case KeyMap.lookup "hooks" o of
  Just (Aeson.Object h) -> case KeyMap.lookup (Key.fromText event) h of
    Just (Aeson.Array a) -> foldr (:) [] a
    _ -> []
  _ -> []

-- | A hooks object with these events.
hooksObj :: HookGroups -> Aeson.Object
hooksObj gs = case Aeson.object ["hooks" Aeson..= Aeson.object [Key.fromText e Aeson..= g | (e, g) <- gs]] of
  Aeson.Object o -> o
  _ -> KeyMap.empty

-- | The hooks object of a file on disk. Fails when it can't be read.
readJsonFile :: FilePath -> IO Aeson.Object
readJsonFile path =
  BL.readFile path >>= \b -> case Aeson.eitherDecode b of
    Right o -> pure o
    Left err -> fail ("not a JSON object: " <> path <> ": " <> err)

writeJsonFile :: FilePath -> Aeson.Object -> IO ()
writeJsonFile path = BL.writeFile path . Aeson.encode

-- | Sorted by event, for comparing when the order of events is open.
byEvent :: HookGroups -> HookGroups
byEvent = foldr ins []
  where
    ins x [] = [x]
    ins x (y : ys) | fst x <= fst y = x : y : ys | otherwise = y : ins x ys

-- ---------------------------------------------------------------------
-- Hooks files

-- | The guard command, with the variable in double quotes.
guardCmd :: Text
guardCmd = "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/guard.sh"

-- | A hooks file with one event, @PreToolUse@, and one group.
guardJson :: Text
guardJson =
  "{\"hooks\":{\"PreToolUse\":[{\"matcher\":\"Bash\",\"hooks\":[{\"type\":\"command\",\"command\":\"\\\"${CLAUDE_PLUGIN_ROOT}\\\"/scripts/guard.sh\"}]}]}}\n"

-- | The groups of 'guardJson'.
guardGroups :: HookGroups
guardGroups = [("PreToolUse", [matchGroup "Bash" guardCmd])]

-- | A hooks file with a handler of this type, for an event.
oneHandler :: Text -> Text -> Text
oneHandler event handler =
  "{\"hooks\":{\"" <> event <> "\":[{\"hooks\":[" <> handler <> "]}]}}"

cmd :: Text -> Text
cmd c = "{\"type\":\"command\",\"command\":" <> Text.pack (show (Text.unpack c)) <> "}"

-- ---------------------------------------------------------------------
-- Entries

hookE :: Text -> E
hookE n = (stored n) {eType = "hook"}

hookFor :: [Text] -> Text -> E
hookFor tools n = (hookE n) {eTools = tools}

-- | The files of a stored hook at @components/NAME@: the hooks file, a
-- script, and a license.
storedHookFiles :: Text -> Text -> [(FilePath, Text)]
storedHookFiles n json =
  [ (base </> "hooks" </> "hooks.json", json)
  , (base </> "scripts" </> "guard.sh", "#!/bin/sh\nexit 0\n")
  , (base </> "LICENSE", mit)
  ]
  where
    base = "components" </> Text.unpack n

-- | A catalog @official@ with a stored hook @guard-rm@ for both tools.
guardCatalog :: Sc -> IO ()
guardCatalog sc =
  void $ addRaw sc "official" [plainA (hookE "guard-rm")] (storedHookFiles "guard-rm" guardJson)

-- | A catalog @official@ with stored hooks and these extra files.
hookCatalog :: Sc -> [E] -> [(FilePath, Text)] -> IO ()
hookCatalog sc es files = void $ addRaw sc "official" (map plainA es) files

-- ---------------------------------------------------------------------
-- Places

codexHome :: Sc -> FilePath
codexHome sc = home sc </> ".codex"

codexHooksJson :: Sc -> FilePath
codexHooksJson sc = codexHome sc </> "hooks.json"

codexHookFolder, claudeHookFolder :: Sc -> Text -> FilePath
codexHookFolder sc n = codexHome sc </> "pantry" </> "hooks" </> Text.unpack n
claudeHookFolder sc n = claudeSkills sc </> Text.unpack n

-- | Compares the plain text of a file.
shouldHaveText :: FilePath -> Text -> Expectation
shouldHaveText path expected = readUtf8 path `shouldReturn` expected

-- | A user's own hooks file: a @PreToolUse@ group, a @Stop@ group, and a
-- setting Pantry doesn't know.
userHooksJson :: Text
userHooksJson =
  "{\"hooks\":{\"PreToolUse\":[{\"matcher\":\"Write\",\"hooks\":[{\"type\":\"command\",\"command\":\"user-one\"}]}],\"Stop\":[{\"hooks\":[{\"type\":\"command\",\"command\":\"user-stop\"}]}]},\"note\":\"mine\"}\n"

userPre :: Aeson.Value
userPre = matchGroup "Write" "user-one"

-- | The installed record of an entry for a tool.
recordOf :: Sc -> Text -> Tool -> IO Installed
recordOf sc n tool = do
  rs <- readInstalls (scDirs sc)
  case [r | r <- rs, installedEntry r == n, installedTool r == Just tool] of
    [r] -> pure r
    xs -> fail ("expected one record, got " <> show xs)

-- | Sets the groups of one event in a hooks object, leaving the rest.
setGroups :: Text -> [Aeson.Value] -> Aeson.Object -> Aeson.Object
setGroups event gs o =
  KeyMap.insert "hooks" (Aeson.Object (KeyMap.insert (Key.fromText event) (Aeson.toJSON gs) others)) o
  where
    others = case KeyMap.lookup "hooks" o of
      Just (Aeson.Object h) -> h
      _ -> KeyMap.empty

-- | Edits the hooks.json on disk: the groups of an event.
editGroups :: FilePath -> Text -> ([Aeson.Value] -> [Aeson.Value]) -> IO ()
editGroups path event f = do
  o <- readJsonFile path
  writeJsonFile path (setGroups event (f (groupsAt event o)) o)

-- | What Pantry writes before a Codex hook's command.
codexCmd :: Sc -> Text -> Text -> Text
codexCmd sc n c = codexPrefix (codexHookFolder sc n) <> c

-- | The group of 'guardJson' as Pantry writes it into Codex's hooks.json.
guardInCodex :: Sc -> Aeson.Value
guardInCodex sc = matchGroup "Bash" (codexCmd sc "guard-rm" guardCmd)

-- | A second version of the guard's hooks file: another matcher, and
-- another event.
guardJsonV2 :: Text
guardJsonV2 =
  "{\"hooks\":{\"PreToolUse\":[{\"matcher\":\"Bash|Write\",\"hooks\":[{\"type\":\"command\",\"command\":\"\\\"${CLAUDE_PLUGIN_ROOT}\\\"/scripts/guard.sh\"}]}],\"SessionStart\":[{\"hooks\":[{\"type\":\"command\",\"command\":\"\\\"${CLAUDE_PLUGIN_ROOT}\\\"/scripts/start.sh\"}]}]}}\n"

guardV2Groups :: HookGroups
guardV2Groups =
  [ ("PreToolUse", [matchGroup "Bash|Write" guardCmd])
  , ("SessionStart", [cmdGroup "\"${CLAUDE_PLUGIN_ROOT}\"/scripts/start.sh"])
  ]
