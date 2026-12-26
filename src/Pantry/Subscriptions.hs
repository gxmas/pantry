-- | The subscriptions file: which catalogs the user follows, and where
-- each one lives. See docs/subscriptions.md.
module Pantry.Subscriptions
  ( Subscription (..)
  , Location (..)
  , defaultSubscriptions
  , readSubscriptions
  , parseSubscriptions
  , subscriptionsFile

    -- * Editing the file
  , renderSubscriptionsFile
  , appendSubscription
  , deleteSubscription
  ) where

import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BL
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.YAML qualified as Y
import Pantry.Diagnostic (Diagnostic (..))
import Pantry.Yaml
import System.Directory
  ( XdgDirectory (XdgConfig)
  , createDirectoryIfMissing
  , doesFileExist
  , getHomeDirectory
  , getXdgDirectory
  )
import System.FilePath (isAbsolute, takeDirectory, (</>))

-- | One catalog the user follows.
data Subscription = Subscription
  { subscriptionName :: Text
  , subscriptionLocation :: Location
  }
  deriving stock (Eq, Show)

-- | Where a catalog lives.
data Location
  = -- | A git repository, and the branch or tag to follow. 'Nothing'
    -- follows the repository's default branch.
    GitUrl Text (Maybe Text)
  | -- | A catalog directory on this machine, read in place. Always an
    -- absolute path: a leading @~/@ in the file is expanded.
    LocalPath FilePath
  deriving stock (Eq, Show)

-- | What the file holds on first run: the default catalog, staples, following
-- @main@.
defaultSubscriptions :: [Subscription]
defaultSubscriptions =
  [Subscription "staples" (GitUrl "https://github.com/gxmas/pantry-catalog" (Just "main"))]

-- | Read the subscriptions file at this path, sorted by name. When the
-- file doesn't exist, writes the default file there, creating missing
-- directories, and returns 'defaultSubscriptions'. Returns every problem
-- found when the file is invalid.
readSubscriptions :: FilePath -> IO (Either [Diagnostic] [Subscription])
readSubscriptions path = do
  exists <- doesFileExist path
  if not exists
    then do
      createDirectoryIfMissing True (takeDirectory path)
      Text.writeFile path defaultFile
      pure (Right defaultSubscriptions)
    else do
      bytes <- readStrict path
      home <- getHomeDirectory
      pure (parseSubscriptions path home bytes)

-- | Parse the contents of a subscriptions file, sorted by name. The first
-- argument is the file's path, for diagnostics. The second is the home
-- directory, for expanding @~/@.
parseSubscriptions :: FilePath -> FilePath -> BL.ByteString -> Either [Diagnostic] [Subscription]
parseSubscriptions path home bytes =
  first toDiagnostics . fmap (sortOn subscriptionName) $
    decodeDocument "catalogs.yaml" bytes >>= runDecode . subscriptions home
  where
    toDiagnostics = map (\(pos, message) -> Diagnostic path pos message) . sortOn fst

-- | The text written on first run. Reads back as 'defaultSubscriptions'.
defaultFile :: Text
defaultFile = renderSubscriptionsFile defaultSubscriptions

-- | A whole subscriptions file holding these catalogs, with
-- @catalogs: {}@ when there are none.
renderSubscriptionsFile :: [Subscription] -> Text
renderSubscriptionsFile [] = "format: 1\ncatalogs: {}\n"
renderSubscriptionsFile subs =
  Text.unlines ("format: 1" : "catalogs:" : concatMap (renderBlock 2 2) subs)

-- | The lines for one catalog, with the catalog name indented by the first
-- number and its fields by the first plus the second.
renderBlock :: Int -> Int -> Subscription -> [Text]
renderBlock indent step (Subscription name loc) =
  (pad indent <> scalar name <> ":") : map ((pad (indent + step) <>) . pair) fields
  where
    pad n = Text.replicate n " "
    pair (k, v) = k <> ": " <> scalar v
    fields = case loc of
      GitUrl u ref -> ("url", u) : [("ref", r) | Just r <- [ref]]
      LocalPath p -> [("path", Text.pack p)]

-- | A YAML scalar for this text: plain when that reads back the same,
-- double-quoted otherwise.
scalar :: Text -> Text
scalar t
  | plainSafe = t
  | otherwise = "\"" <> Text.concatMap escape t <> "\""
  where
    plainSafe =
      not (Text.null t)
        && Text.all (\c -> c > ' ' && c < '\DEL' && c `notElem` ("\"'#,[]{}&*!|>%@`\\" :: String)) t
        && not (Text.isPrefixOf "-" t || Text.isPrefixOf "?" t || Text.isPrefixOf ":" t)
        && not (Text.isSuffixOf ":" t)
        && not (": " `Text.isInfixOf` t)
    escape = \case
      '"' -> "\\\""
      '\\' -> "\\\\"
      '\n' -> "\\n"
      '\t' -> "\\t"
      c -> Text.singleton c

-- | Add a catalog at the end of the @catalogs@ block, leaving every other
-- line as it was. 'Nothing' when the file's layout doesn't allow it:
-- @catalogs@ isn't the last top-level key, or is written in flow style.
-- The caller checks the result by parsing it.
appendSubscription :: Subscription -> Text -> Maybe Text
appendSubscription sub file = do
  (before, header, body) <- catalogsBlock file
  let entries = filter (not . ignorable) body
  indent <- case entries of
    l : _ -> Just (indentOf l)
    [] -> Nothing
  let step = case [indentOf l - indent | l <- entries, indentOf l > indent] of
        d : _ -> d
        [] -> 2
      kept = dropWhileEnd' (Text.null . Text.strip) body
  pure (Text.unlines (before <> [header] <> kept <> renderBlock indent step sub))

-- | Remove a catalog's lines from the @catalogs@ block, leaving every
-- other line as it was. 'Nothing' when the layout doesn't allow it or the
-- catalog isn't found as a block entry. The caller checks the result by
-- parsing it.
deleteSubscription :: Text -> Text -> Maybe Text
deleteSubscription name file = do
  (before, header, body) <- catalogsBlock file
  indent <- case filter (not . ignorable) body of
    l : _ -> Just (indentOf l)
    [] -> Nothing
  let isEntry l = not (ignorable l) && indentOf l == indent
      isTarget l = isEntry l && keyOf l `elem` [name, "\"" <> name <> "\"", "'" <> name <> "'"]
      (pre, rest) = break isTarget body
  case rest of
    [] -> Nothing
    _ : after ->
      let (inside, post) = break (\l -> not (Text.null (Text.strip l)) && indentOf l <= indent) after
          -- Keep blank and comment lines that end the block, so they stay
          -- with what follows.
          trailing = reverse (takeWhile ignorable (reverse inside))
       in pure (Text.unlines (before <> [header] <> pre <> trailing <> post))
  where
    keyOf l = Text.strip (fst (Text.breakOn ":" l))

-- | Split the file around @catalogs@: the lines before its key, the key's
-- line, and the lines after it. 'Nothing' unless @catalogs@ is the last
-- top-level key and has nothing after its colon but an optional comment.
catalogsBlock :: Text -> Maybe ([Text], Text, [Text])
catalogsBlock file = do
  let ls = Text.lines file
      topLevel l = not (Text.null l) && not (" " `Text.isPrefixOf` l) && not (ignorable l)
      (before, rest) = break (\l -> topLevel l && "catalogs:" `Text.isPrefixOf` l) ls
  header : body <- Just rest
  let afterColon = Text.strip (Text.drop (Text.length "catalogs:") header)
  if (Text.null afterColon || "#" `Text.isPrefixOf` afterColon)
    && not (any topLevel body)
    && not (any (\l -> "\t" `Text.isPrefixOf` l) body)
    then Just (before, header, body)
    else Nothing

-- | A blank line or a comment.
ignorable :: Text -> Bool
ignorable l = let s = Text.strip l in Text.null s || "#" `Text.isPrefixOf` s

indentOf :: Text -> Int
indentOf = Text.length . Text.takeWhile (== ' ')

dropWhileEnd' :: (a -> Bool) -> [a] -> [a]
dropWhileEnd' p = reverse . dropWhile p . reverse

subscriptions :: FilePath -> Node -> Decode [Subscription]
subscriptions home root =
  withFields "subscriptions file" ["format", "catalogs"] root $ \fs ->
    withFormat fs (required "catalogs" (catalogs home) fs)

catalogs :: FilePath -> Text -> Node -> Decode [Subscription]
catalogs home key = \case
  Y.Mapping _ _ m ->
    let entries = sortOn (nodePos . fst) (Map.toList m)
        names = [(t, nodePos k) | (k, _) <- entries, Just t <- [scalarText k]]
     in traverse catalog entries <* sequenceA (repeatedKeys names)
  node -> problem (nodePos node) (quoted key <> " must be a mapping")
  where
    catalog (k, v) = Subscription <$> safeName "catalog name" k <*> location home v

-- | Exactly one of @url@ (with an optional @ref@) or @path@.
location :: FilePath -> Node -> Decode Location
location home node =
  withFields "catalog" ["url", "ref", "path"] node $ \fs@(Fields start entries) ->
    inputs fs `andThen` \case
      (Just u, ref, Nothing) -> pure (GitUrl u (locValue <$> ref))
      (Nothing, Nothing, Just p) -> LocalPath <$> expand p
      (Nothing, Just ref, Just p) ->
        -- Point at the key, as for an unknown field.
        let refKey = case [kp | ("ref", kp, _) <- entries] of
              kp : _ -> kp
              [] -> locPos ref
         in problem refKey (quoted "ref" <> " isn't allowed with " <> quoted "path") <* expand p
      (Just _, _, Just p) -> problem (locPos p) ("a catalog has either " <> quoted "url" <> " or " <> quoted "path" <> ", not both")
      (Nothing, _, Nothing) -> problem start ("a catalog needs a " <> quoted "url" <> " or a " <> quoted "path")
  where
    inputs fs =
      (,,)
        <$> optional "url" gitUrl fs
        <*> optional "ref" (located text) fs
        <*> optional "path" (located text) fs
    expand (Located pos p)
      | Just rest <- Text.stripPrefix "~/" p = pure (home </> Text.unpack rest)
      | isAbsolute (Text.unpack p) = pure (Text.unpack p)
      | otherwise = problem pos (quoted "path" <> " must be absolute or start with ~/, got " <> quoted p)

-- | @$XDG_CONFIG_HOME/pantry/catalogs.yaml@, or the XDG default when the
-- variable isn't set.
subscriptionsFile :: IO FilePath
subscriptionsFile = (</> "catalogs.yaml") <$> getXdgDirectory XdgConfig "pantry"

-- | Read a whole file and close it, so a later write to it never finds
-- it still open.
readStrict :: FilePath -> IO BL.ByteString
readStrict path = BL.fromStrict <$> BS.readFile path
