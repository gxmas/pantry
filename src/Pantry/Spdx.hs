-- | Check SPDX license expressions, such as @MIT OR Apache-2.0@,
-- against the bundled SPDX license list.
module Pantry.Spdx
  ( checkLicenseExpression
  , spdxListVersion
  ) where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Spdx.Data (exceptionIds, licenseIds, spdxListVersion)

-- | 'Right' when the text is a valid SPDX license expression made of
-- known identifiers. Identifiers match without regard to case, as the
-- SPDX specification requires. Operators are @AND@, @OR@ and @WITH@, in
-- upper or lower case.
checkLicenseExpression :: Text -> Either Text ()
checkLicenseExpression input =
  expression (tokens input) >>= \case
    [] -> Right ()
    t : _ -> Left ("unexpected " <> quoted t <> " in license expression")

tokens :: Text -> [Text]
tokens = Text.words . Text.replace "(" " ( " . Text.replace ")" " ) "

type Step = [Text] -> Either Text [Text]

-- | Lowest precedence: @a OR b@.
expression :: Step
expression ts = term ts >>= rest
  where
    rest (o : more) | isOperator "OR" o = term more >>= rest
    rest more = Right more

-- | @a AND b@.
term :: Step
term ts = factor ts >>= rest
  where
    rest (o : more) | isOperator "AND" o = factor more >>= rest
    rest more = Right more

-- | A parenthesized expression, or a license with an optional exception.
factor :: Step
factor = \case
  [] -> Left "license expression is incomplete"
  "(" : more ->
    expression more >>= \case
      ")" : rest -> Right rest
      _ -> Left "license expression has an unclosed parenthesis"
  t : more
    | t == ")" || any (`isOperator` t) ["AND", "OR", "WITH"] ->
        Left ("unexpected " <> quoted t <> " in license expression")
    | otherwise -> license t >> withException more

withException :: Step
withException = \case
  w : e : rest | isOperator "WITH" w -> exception e >> Right rest
  [w] | isOperator "WITH" w -> Left "WITH needs a license exception after it"
  rest -> Right rest

isOperator :: Text -> Text -> Bool
isOperator op t = t == op || t == Text.toLower op

license :: Text -> Either Text ()
license t
  | Just ref <- Text.stripPrefix "LicenseRef-" t = idString ref
  | Just doc <- Text.stripPrefix "DocumentRef-" t
  , (docId, ref) <- Text.breakOn ":LicenseRef-" doc
  , not (Text.null ref) =
      idString docId >> idString (Text.drop (Text.length ":LicenseRef-") ref)
  | Text.toLower (maybe t id (Text.stripSuffix "+" t)) `Set.member` knownLicenses = Right ()
  | otherwise = Left ("unknown SPDX license " <> quoted t)
  where
    idString s
      | not (Text.null s) && Text.all idChar s = Right ()
      | otherwise = Left ("malformed license reference " <> quoted t)
    idChar c = isAsciiLower c || isAsciiUpper c || isDigit c || c == '.' || c == '-'

exception :: Text -> Either Text ()
exception t
  | Text.toLower t `Set.member` knownExceptions = Right ()
  | otherwise = Left ("unknown SPDX license exception " <> quoted t)

knownLicenses :: Set Text
knownLicenses = Set.fromList (map Text.toLower licenseIds)

knownExceptions :: Set Text
knownExceptions = Set.fromList (map Text.toLower exceptionIds)

quoted :: Text -> Text
quoted t = "\"" <> t <> "\""
