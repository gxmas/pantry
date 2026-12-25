-- | Reading hooks the way Claude Code and Codex read them, and changing
-- Codex's @hooks.json@. See docs/catalog-format.md, "Hook files", and
-- docs/installs.md.
module Pantry.Hook
  ( -- * Hook files
    HookGroups
  , HookProblem (..)
  , readHooks
  , hookProblemText
  , leftOutParts
  , codexEvents
  , pluginManifest

    -- * Codex's hooks.json
  , codexPrefix
  , codexGroups
  , codexHooksFile
  , readCodexHooks
  , addGroups
  , removeGroups
  , removePrefixed
  , missingGroups
  , writeCodexHooks
  , encodeGroups
  , decodeGroups
  ) where

import Control.Monad (forM, unless, when)
import Data.Aeson qualified as Aeson
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.Char (isAlphaNum)
import Data.List (find, nub, sort)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding qualified as Text
import Data.Vector qualified as Vector
import Pantry.Catalog (Tool (..))
import System.Directory (copyFile, createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath (takeDirectory, (</>))

-- | Hook groups by event, sorted by event: each event, such as
-- @PreToolUse@, with its groups, each a JSON object with an optional
-- @matcher@ and a @hooks@ list of handlers.
type HookGroups = [(Text, [Aeson.Value])]

-- | Why a tool wouldn't run a hooks file, or why Pantry won't change
-- Codex's @hooks.json@. A place in the file, such as
-- @hooks.PreToolUse[0].hooks[1]@, is called WHERE below. The file itself
-- is @the file@.
data HookProblem
  = -- | The parser's message.
    NotJson Text
  | -- | WHERE, and what it must be: @an object@, @a list@, or @a string@.
    WrongShape Text Text
  | -- | The file has no handler at all.
    NoHooks
  | -- | WHERE, and the handler's @type@.
    NotCommand Text Text
  | -- | WHERE, and the folder Pantry doesn't copy, such as @bin/@.
    RunsLeftOut Text FilePath
  | -- | An event Codex doesn't have.
    NoSuchEvent Text
  | -- | The field Codex ignores, and WHERE.
    IgnoredField Text Text
  | -- | The variable Codex doesn't set, and WHERE.
    UnsetVariable Text Text
  deriving stock (Eq, Show)

-- | Reads @hooks/hooks.json@ as the tool would run it, with the checks of
-- docs/catalog-format.md, "Hook files". Returns the groups by event.
-- 'Left' with the first problem found, checking events in sorted order.
readHooks :: Tool -> BS.ByteString -> Either HookProblem HookGroups
readHooks tool bytes = do
  root <- either (Left . NotJson . Text.pack) Right (Aeson.eitherDecodeStrict bytes)
  top <- object "the file" root
  byEvent <- case KeyMap.lookup "hooks" top of
    Nothing -> Left NoHooks
    Just v -> object "hooks" v
  groups <- forM (KeyMap.toList byEvent) $ \(key, v) -> do
    let event = Key.toText key
        here = "hooks." <> event
    when (codex && event `notElem` codexEvents) (Left (NoSuchEvent event))
    gs <- array here v
    mapM_ (uncurry (group (here <>))) (indexed gs)
    pure (event, gs)
  let handlers = [h | (_, gs) <- groups, g <- gs, Aeson.Object o <- [g], Just (Aeson.Array hs) <- [KeyMap.lookup "hooks" o], h <- Vector.toList hs]
  when (null handlers) (Left NoHooks)
  pure groups
  where
    codex = tool == Codex
    group prefix i v = do
      let here = prefix ("[" <> showText i <> "]")
      o <- object here v
      mapM_ (string (here <> ".matcher")) (KeyMap.lookup "matcher" o)
      hs <- maybe (Right []) (array (here <> ".hooks")) (KeyMap.lookup "hooks" o)
      mapM_ (\(j, h) -> handler (here <> ".hooks[" <> showText j <> "]") h) (indexed hs)
    handler here v = do
      o <- object here v
      ty <- string (here <> ".type") (fromMaybe Aeson.Null (KeyMap.lookup "type" o))
      unless (ty == "command") (Left (NotCommand here ty))
      command <- string (here <> ".command") (fromMaybe Aeson.Null (KeyMap.lookup "command" o))
      when codex $ do
        case find (`notElem` codexHandlerFields) (sort (map Key.toText (KeyMap.keys o))) of
          Just field -> Left (IgnoredField field here)
          Nothing -> pure ()
        case unsetVariables command of
          var : _ -> Left (UnsetVariable var here)
          [] -> pure ()
      let args = case KeyMap.lookup "args" o of
            Just (Aeson.Array xs) -> [t | Aeson.String t <- Vector.toList xs]
            _ -> []
      case concatMap leftOutIn (command : args) of
        part : _ -> Left (RunsLeftOut here part)
        [] -> pure ()
    object here = \case
      Aeson.Object o -> Right o
      _ -> Left (WrongShape here "an object")
    array here = \case
      Aeson.Array xs -> Right (Vector.toList xs)
      _ -> Left (WrongShape here "a list")
    string here = \case
      Aeson.String t -> Right t
      _ -> Left (WrongShape here "a string")

-- | Renders the reason, such as @it has no hooks@.
hookProblemText :: HookProblem -> Text
hookProblemText = \case
  NotJson m -> "it isn't valid JSON: " <> m
  WrongShape here kind -> here <> " must be " <> kind
  NoHooks -> "it has no hooks"
  NotCommand here ty -> here <> " has type \"" <> ty <> "\"; Pantry installs only \"command\" hooks"
  RunsLeftOut here part -> here <> " runs a file in " <> Text.pack part <> ", which Pantry doesn't copy"
  NoSuchEvent event -> "Codex has no event \"" <> event <> "\""
  IgnoredField field here -> "Codex ignores \"" <> field <> "\" in " <> here
  UnsetVariable var here -> "Codex doesn't set " <> var <> ", which " <> here <> " uses"

-- | The top-level names Pantry doesn't copy from a hook's folder, because
-- Claude Code would load them as more than a hook. Folders end in @/@.
leftOutParts :: [FilePath]
leftOutParts =
  [ ".claude-plugin/"
  , "skills/"
  , "SKILL.md"
  , "commands/"
  , "agents/"
  , ".mcp.json"
  , ".lsp.json"
  , "output-styles/"
  , "workflows/"
  , "themes/"
  , "monitors/"
  , "bin/"
  ]

-- | The events Codex has, from @HookEventsToml@ in
-- @codex-rs/protocol/src/hooks.rs@.
codexEvents :: [Text]
codexEvents =
  [ "PreModelRequest"
  , "PostModelRequest"
  , "PreToolUse"
  , "PermissionRequest"
  , "PostToolUse"
  , "PreCompact"
  , "PostCompact"
  , "SessionStart"
  , "SessionEnd"
  , "UserPromptSubmit"
  , "SubagentStart"
  , "SubagentStop"
  , "Stop"
  , "Interrupt"
  ]

-- | The handler fields Codex reads for a @command@ hook.
codexHandlerFields :: [Text]
codexHandlerFields = ["type", "command", "commandWindows", "timeout", "async", "statusMessage", "onFailure"]

-- | Returns the @.claude-plugin/plugin.json@ Pantry writes for a hook:
-- @{"name": "ENTRY"}@ and a newline.
pluginManifest :: Text -> BS.ByteString
pluginManifest name = "{\"name\": " <> BL.toStrict (Aeson.encode name) <> "}\n"

-- | Returns what Pantry puts before each command in Codex:
-- @export CLAUDE_PLUGIN_ROOT='FOLDER'; @, with any @'@ in the folder
-- escaped for the shell.
codexPrefix :: FilePath -> Text
codexPrefix folder = "export CLAUDE_PLUGIN_ROOT='" <> Text.replace "'" "'\\''" (Text.pack folder) <> "'; "

-- | Returns the groups with 'codexPrefix' of the folder before each
-- handler's @command@.
codexGroups :: FilePath -> HookGroups -> HookGroups
codexGroups folder = map (fmap (map group))
  where
    group = \case
      Aeson.Object o -> Aeson.Object (adjust "hooks" handlers o)
      v -> v
    handlers = \case
      Aeson.Array hs -> Aeson.Array (fmap handler hs)
      v -> v
    handler = \case
      Aeson.Object o -> Aeson.Object (adjust "command" command o)
      v -> v
    command = \case
      Aeson.String t -> Aeson.String (codexPrefix folder <> t)
      v -> v

-- | Returns Codex's @hooks.json@ for a hook installed in
-- @CODEX_HOME/pantry/hooks/ENTRY@: @CODEX_HOME/hooks.json@.
codexHooksFile :: FilePath -> FilePath
codexHooksFile folder = takeDirectory (takeDirectory (takeDirectory folder)) </> "hooks.json"

-- | Reads Codex's @hooks.json@. A missing file reads as an empty object.
-- 'Left' when the file isn't JSON, or isn't an object whose @hooks@,
-- when set, maps each event to a list.
readCodexHooks :: FilePath -> IO (Either HookProblem Aeson.Object)
readCodexHooks path = do
  exists <- doesFileExist path
  if not exists
    then pure (Right KeyMap.empty)
    else do
      bytes <- BS.readFile path
      pure $ do
        root <- either (Left . NotJson . Text.pack) Right (Aeson.eitherDecodeStrict bytes)
        top <- case root of
          Aeson.Object o -> Right o
          _ -> Left (WrongShape "the file" "an object")
        case KeyMap.lookup "hooks" top of
          Nothing -> pure ()
          Just (Aeson.Object byEvent) ->
            mapM_
              ( \(key, v) -> case v of
                  Aeson.Array _ -> Right ()
                  _ -> Left (WrongShape ("hooks." <> Key.toText key) "a list")
              )
              (KeyMap.toList byEvent)
          Just _ -> Left (WrongShape "hooks" "an object")
        pure top

-- | Adds the groups after the groups already there, under the same
-- events.
addGroups :: HookGroups -> Aeson.Object -> Aeson.Object
addGroups groups top = setEvents (foldl add (events top) groups) top
  where
    add evs (event, gs) = KeyMap.insert (Key.fromText event) (Aeson.Array (Vector.fromList (eventGroups event evs <> gs))) evs

-- | Removes the first group equal to each of the given groups. Returns
-- the new file, and for each event, the number of other groups that moved
-- to an earlier place, when there are any.
removeGroups :: HookGroups -> Aeson.Object -> (Aeson.Object, [(Text, Int)])
removeGroups groups = removeFrom pick
  where
    pick event gs = foldl (\taken g -> maybe taken (: taken) (firstFree taken g)) [] (fromMaybe [] (lookup event groups))
      where
        firstFree taken g = find (`notElem` taken) [i | (i, x) <- indexed gs, x == g]

-- | Removes every group with a handler whose @command@ starts with
-- 'codexPrefix' of the folder. Returns the same as 'removeGroups'.
removePrefixed :: FilePath -> Aeson.Object -> (Aeson.Object, [(Text, Int)])
removePrefixed folder = removeFrom (\_ gs -> [i | (i, g) <- indexed gs, prefixed g])
  where
    prefixed = \case
      Aeson.Object o
        | Just (Aeson.Array hs) <- KeyMap.lookup "hooks" o ->
            any (\case Aeson.Object h | Just (Aeson.String c) <- KeyMap.lookup "command" h -> codexPrefix folder `Text.isPrefixOf` c; _ -> False) hs
      _ -> False

-- | Returns each event with a given group that isn't in the file, sorted,
-- without repeats.
missingGroups :: HookGroups -> Aeson.Object -> [Text]
missingGroups groups top =
  sort (nub [event | (event, gs) <- groups, g <- gs, g `notElem` eventGroups event (events top)])

-- | Writes Codex's @hooks.json@: copies the old file, when there is one,
-- to @hooks.json.pantry-backup@, writes the new one beside it, and moves
-- it into place.
writeCodexHooks :: FilePath -> Aeson.Object -> IO ()
writeCodexHooks path top = do
  createDirectoryIfMissing True (takeDirectory path)
  exists <- doesFileExist path
  when exists (copyFile path (path <> ".pantry-backup"))
  let tmp = path <> ".pantry-tmp"
  BL.writeFile tmp (Aeson.encode (Aeson.Object top) <> "\n")
  renameFile tmp path

-- | Returns the groups as one line of JSON, for the install record.
encodeGroups :: HookGroups -> Text
encodeGroups groups =
  Text.decodeUtf8 . BL.toStrict . Aeson.encode . Aeson.Object $
    KeyMap.fromList [(Key.fromText event, Aeson.Array (Vector.fromList gs)) | (event, gs) <- groups]

-- | Reads what 'encodeGroups' wrote. 'Nothing' when it isn't that.
decodeGroups :: Text -> Maybe HookGroups
decodeGroups t = case Aeson.decodeStrict (Text.encodeUtf8 t) of
  Just (Aeson.Object o) -> traverse (\(k, v) -> (Key.toText k,) <$> asList v) (KeyMap.toList o)
  _ -> Nothing
  where
    asList = \case
      Aeson.Array xs -> Just (Vector.toList xs)
      _ -> Nothing

-- Helpers -------------------------------------------------------------------

-- | The file's events, or none.
events :: Aeson.Object -> Aeson.Object
events top = case KeyMap.lookup "hooks" top of
  Just (Aeson.Object o) -> o
  _ -> KeyMap.empty

-- | Sets the file's events, leaving out events with no groups.
setEvents :: Aeson.Object -> Aeson.Object -> Aeson.Object
setEvents evs = KeyMap.insert "hooks" (Aeson.Object (KeyMap.filter nonEmpty evs))
  where
    nonEmpty = \case
      Aeson.Array xs -> not (Vector.null xs)
      _ -> True

-- | One event's groups, or none.
eventGroups :: Text -> Aeson.Object -> [Aeson.Value]
eventGroups event evs = case KeyMap.lookup (Key.fromText event) evs of
  Just (Aeson.Array xs) -> Vector.toList xs
  _ -> []

-- | Removes the groups at the places each event's picker returns, and
-- counts, for each event, the other groups after the first removed one.
removeFrom :: (Text -> [Aeson.Value] -> [Int]) -> Aeson.Object -> (Aeson.Object, [(Text, Int)])
removeFrom pick top = (setEvents (KeyMap.fromList [(Key.fromText e, Aeson.Array (Vector.fromList kept)) | (e, kept, _) <- results]) top, moved)
  where
    results =
      [ (event, [g | (i, g) <- indexed gs, i `notElem` gone], length [i | (i, _) <- indexed gs, i `notElem` gone, any (< i) gone])
      | (key, Aeson.Array xs) <- KeyMap.toList (events top)
      , let event = Key.toText key
            gs = Vector.toList xs
            gone = pick event gs
      ]
    moved = [(e, n) | (e, _, n) <- results, n > 0]

-- | The files Pantry leaves out that the text runs through
-- @CLAUDE_PLUGIN_ROOT@, such as @bin/@ in @"${CLAUDE_PLUGIN_ROOT}"/bin/x@.
leftOutIn :: Text -> [FilePath]
leftOutIn t =
  mapMaybe part (drop 1 (Text.splitOn "CLAUDE_PLUGIN_ROOT" t))
  where
    part rest = case Text.uncons (Text.dropWhile (`elem` ['}', '"', '\'']) rest) of
      Just ('/', path) ->
        let name = Text.unpack (Text.takeWhile (`notElem` ['/', '"', '\'', ' ', ';', ')', '&', '|']) path)
         in find (\p -> p == name || p == name <> "/") leftOutParts
      _ -> Nothing

-- | The variables Codex doesn't set that a command uses.
unsetVariables :: Text -> [Text]
unsetVariables command =
  [v | v <- ["CLAUDE_PLUGIN_DATA", "CLAUDE_PROJECT_DIR"], v `Text.isInfixOf` command]
    <> [ "CLAUDE_PLUGIN_OPTION_" <> Text.takeWhile isIdent rest
       | rest <- drop 1 (Text.splitOn "CLAUDE_PLUGIN_OPTION_" command)
       ]
  where
    isIdent c = isAlphaNum c || c == '_'

-- | Applies the function to the key's value, when the key is there.
adjust :: Key.Key -> (Aeson.Value -> Aeson.Value) -> Aeson.Object -> Aeson.Object
adjust key f o = maybe o (\v -> KeyMap.insert key (f v) o) (KeyMap.lookup key o)

indexed :: [a] -> [(Int, a)]
indexed = zip [0 ..]

showText :: Int -> Text
showText = Text.pack . show
