-- | Reading YAML files with a position on every problem: a decoder that
-- reports every problem in one pass, and helpers for mappings, fields,
-- and values. Shared by the catalog and the subscriptions file.
module Pantry.Yaml
  ( -- * Documents
    Node
  , decodeDocument
  , field

    -- * Decoding
  , Decode
  , runDecode
  , andThen
  , problem
  , Located (..)
  , nodePos
  , quoted

    -- * Mappings
  , Fields (..)
  , withFields
  , required
  , optional
  , optionalList
  , repeatedKeys

    -- * Values
  , scalarText
  , text
  , located
  , list
  , oneOf
  , satisfying
  , safeName
  , isSafeName
  , format
  , withFormat
  , url
  , gitUrl
  , isGitUrl
  ) where

import Data.ByteString.Lazy qualified as BL
import Data.Char (isAsciiLower, isDigit)
import Data.Foldable (sequenceA_)
import Data.List (find, isPrefixOf, sortOn)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.Encoding (decodeUtf8Lenient)
import Data.YAML qualified as Y
import Pantry.Diagnostic (Pos (..))

-- | A value and where it appears in its file.
data Located a = Located
  { locPos :: Pos
  , locValue :: a
  }
  deriving stock (Eq, Show, Functor)

-- | Parse a file holding one YAML document, keeping every scalar as
-- text. The label names the file in messages that have no position.
decodeDocument :: Text -> BL.ByteString -> Either [(Maybe Pos, Text)] Node
decodeDocument label bytes = case Y.decodeNode' Y.failsafeSchemaResolver False False bytes of
  Left (pos, message)
    | "Duplicate key" `isPrefixOf` message ->
        Left [(Just (toPos pos), "duplicate key " <> quoted (keyAt bytes pos))]
    | otherwise -> Left [(Just (toPos pos), Text.pack message)]
  Right [Y.Doc root] -> Right root
  Right [] -> Left [(Nothing, label <> " is empty")]
  Right _ -> Left [(Nothing, label <> " must hold a single YAML document")]

-- | A field of a mapping node, if the node is a mapping and has it.
field :: Text -> Node -> Maybe Node
field key = \case
  Y.Mapping _ _ m -> lookup key [(t, v) | (k, v) <- sortOn (nodePos . fst) (Map.toList m), Just t <- [scalarText k]]
  Y.Anchor _ _ n -> field key n
  _ -> Nothing

-- | The mapping key that starts at this position.
keyAt :: BL.ByteString -> Y.Pos -> Text
keyAt bytes pos =
  Text.strip . Text.takeWhile (\c -> c /= ':' && c /= '\n') . decodeUtf8Lenient . BL.toStrict $
    BL.drop (fromIntegral (Y.posByteOffset pos)) bytes

type Node = Y.Node Y.Pos

-- | Like 'Either', but '<*>' keeps the problems from both sides, so one
-- pass reports every problem instead of the first.
newtype Decode a = Decode {runDecode :: Either [(Maybe Pos, Text)] a}
  deriving stock (Functor)

instance Applicative Decode where
  pure = Decode . Right
  Decode (Left a) <*> Decode (Left b) = Decode (Left (a <> b))
  Decode (Left a) <*> _ = Decode (Left a)
  Decode (Right f) <*> Decode r = Decode (fmap f r)

-- | Continue only when the first step succeeded.
andThen :: Decode a -> (a -> Decode b) -> Decode b
andThen (Decode r) k = either (Decode . Left) k r

problem :: Pos -> Text -> Decode a
problem pos message = Decode (Left [(Just pos, message)])

toPos :: Y.Pos -> Pos
toPos p = Pos {posLine = Y.posLine p, posColumn = Y.posColumn p + 1}

nodePos :: Node -> Pos
nodePos = toPos . \case
  Y.Scalar p _ -> p
  Y.Mapping p _ _ -> p
  Y.Sequence p _ _ -> p
  Y.Anchor p _ _ -> p

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""

-- | A mapping's position and its fields in file order: key, key
-- position, value.
data Fields = Fields Pos [(Text, Pos, Node)]

-- | Decode a mapping whose keys must come from @allowed@. Unknown keys
-- are reported alongside any problems the decoder finds, not instead
-- of them.
withFields :: Text -> [Text] -> Node -> (Fields -> Decode a) -> Decode a
withFields what allowed node decode = case node of
  Y.Mapping p _ m ->
    let entries = sortOn (\(_, kp, _) -> kp) (Map.toList m >>= keyed)
        keyed (k, v) = [(t, nodePos k, v) | Just t <- [scalarText k]]
        badKeys = [problem (nodePos k) (what <> " keys must be strings") | (k, _) <- Map.toList m, scalarText k == Nothing]
        unknown = [problem kp ("unknown field " <> quoted k) | (k, kp, _) <- entries, k `notElem` allowed]
        repeated = repeatedKeys [(k, kp) | (k, kp, _) <- entries]
        -- A nested block mapping starts at its line's first column, so
        -- point at its first key instead.
        start = case entries of
          (_, kp, _) : _ -> kp
          [] -> toPos p
     in decode (Fields start entries) <* sequenceA_ (badKeys <> unknown <> repeated)
  _ -> problem (nodePos node) (what <> " must be a mapping")

-- | Problems for keys that repeat an earlier key, given keys in file
-- order. HsYAML catches most repeats, but not a plain key repeated as a
-- quoted one (@name@ and @"name"@), which the failsafe schema keeps apart.
repeatedKeys :: [(Text, Pos)] -> [Decode ()]
repeatedKeys = go []
  where
    go _ [] = []
    go seen ((k, kp) : rest)
      | k `elem` seen = problem kp ("duplicate key " <> quoted k) : go seen rest
      | otherwise = go (k : seen) rest

lookupField :: Text -> Fields -> Maybe Node
lookupField key (Fields _ fs) = (\(_, _, v) -> v) <$> find (\(k, _, _) -> k == key) fs

required :: Text -> (Text -> Node -> Decode a) -> Fields -> Decode a
required key decode fs@(Fields pos _) =
  maybe (problem pos ("missing required field " <> quoted key)) (decode key) (lookupField key fs)

optional :: Text -> (Text -> Node -> Decode a) -> Fields -> Decode (Maybe a)
optional key decode fs = traverse (decode key) (lookupField key fs)

optionalList :: Text -> (Text -> Node -> Decode a) -> Fields -> Decode [a]
optionalList key decode fs = maybe [] id <$> optional key (list decode) fs

scalarText :: Node -> Maybe Text
scalarText = \case
  Y.Scalar _ (Y.SStr t) -> Just t
  Y.Scalar _ (Y.SUnknown _ t) -> Just t
  Y.Anchor _ _ n -> scalarText n
  _ -> Nothing

text :: Text -> Node -> Decode Text
text key node = case scalarText node of
  Just t | not (Text.null (Text.strip t)) -> pure t
  Just _ -> problem (nodePos node) (quoted key <> " must not be empty")
  Nothing -> problem (nodePos node) (quoted key <> " must be a string")

located :: (Text -> Node -> Decode a) -> Text -> Node -> Decode (Located a)
located decode key node = Located (nodePos node) <$> decode key node

list :: (Text -> Node -> Decode a) -> Text -> Node -> Decode [a]
list decode key = \case
  Y.Sequence _ _ items -> traverse (decode key) items
  node -> problem (nodePos node) (quoted key <> " must be a list")

-- | One of a fixed set of values.
oneOf :: [(Text, a)] -> Text -> Node -> Decode a
oneOf choices key node = text key node `andThen` \t -> case lookup t choices of
  Just a -> pure a
  Nothing ->
    problem (nodePos node) $
      "unknown " <> quoted key <> " value " <> quoted t
        <> " (expected one of: " <> Text.intercalate ", " (map fst choices) <> ")"

-- | A value that must satisfy a rule, described for the error message.
satisfying :: (Text -> Bool) -> Text -> Text -> Node -> Decode Text
satisfying ok rule key node = text key node `andThen` \t ->
  if ok t then pure t else problem (nodePos node) (quoted key <> " " <> rule <> ", got " <> quoted t)

-- | A name safe to use as a folder name: lowercase letters, digits, and
-- hyphens, starting with a letter or digit. Used for the catalog's name and for entry names.
safeName :: Text -> Node -> Decode Text
safeName = satisfying isSafeName "must start with a lowercase letter or digit and use only lowercase letters, digits, and hyphens"

-- | Lowercase letters, digits, and hyphens, starting with a letter or
-- digit. Never empty.
isSafeName :: Text -> Bool
isSafeName t = case Text.uncons t of
  Just (c, _) -> (isAsciiLower c || isDigit c) && Text.all (\x -> isAsciiLower x || isDigit x || x == '-') t
  Nothing -> False

format :: Text -> Node -> Decode ()
format key node = text key node `andThen` \t ->
  if t == "1"
    then pure ()
    else problem (nodePos node) ("unsupported " <> quoted key <> " " <> quoted t <> " (this version of pantry reads format 1)")

-- | Check the mapping's @format@ field, then run the decoder. A missing
-- @format@ is reported and the rest still checked, since the file is
-- most likely format 1 with the line left out. An unsupported @format@
-- stops there, because a newer format may hold fields this version
-- doesn't know.
withFormat :: Fields -> Decode a -> Decode a
withFormat fs@(Fields start _) body = case lookupField "format" fs of
  Nothing -> problem start ("missing required field " <> quoted "format") *> body
  Just node -> format "format" node `andThen` \() -> body

-- | A full URL with a scheme and a host, such as
-- @https://github.com/owner/repo@.
url :: Text -> Node -> Decode Text
url = satisfying isUrl "must be a full URL such as https://github.com/owner/repo"

-- | A git repository: a full URL, or @file:///absolute/path@ for a
-- repository on this machine.
gitUrl :: Text -> Node -> Decode Text
gitUrl = satisfying isGitUrl "must be a full URL such as https://github.com/owner/repo, or file:///absolute/path"

-- | True for a full URL with a scheme and a host, or a @file:///@ URL
-- with a path.
isGitUrl :: Text -> Bool
isGitUrl t = isUrl t || (noSpace t && maybe False (not . Text.null) (Text.stripPrefix "file:///" t))

-- | No whitespace or control characters anywhere.
noSpace :: Text -> Bool
noSpace = Text.all (\c -> c > ' ' && c /= '\DEL')

isUrl :: Text -> Bool
isUrl t = case Text.breakOn "://" t of
  (scheme, rest) ->
    noSpace t
      && not (Text.null scheme)
      && Text.all (\c -> isAsciiLower c || isDigit c || c `elem` ("+.-" :: String)) scheme
      && not (Text.null (Text.takeWhile (/= '/') (Text.drop 3 rest)))
