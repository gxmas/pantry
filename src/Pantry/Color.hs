-- | Colored output: which words get color, and when.
module Pantry.Color
  ( -- * When
    ColorWhen (..)
  , colorWhenText
  , colorEnabled
  , colorFor

    -- * Width
  , terminalWidth
  , widthFor

    -- * Styled text
  , Style (..)
  , Span (..)
  , plainSpan
  , styledSpan
  , spansText
  , renderSpans
  , printable
  , tableSpans

    -- * What gets color
  , labelSpans
  , diffSpans
  ) where

import Data.Text (Text)
import Data.Text qualified as Text
import Foreign.C.Types (CInt (..))
import GHC.IO.FD (fdFD)
import GHC.IO.Handle.FD (handleToFd)
import System.Environment (lookupEnv)
import System.IO (Handle, hIsTerminalDevice)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- | The value of @--color@.
data ColorWhen = ColorAuto | ColorAlways | ColorNever
  deriving stock (Eq, Show, Enum, Bounded)

-- | Returns @auto@, @always@, or @never@, as @--color@ takes it.
colorWhenText :: ColorWhen -> Text
colorWhenText = \case
  ColorAuto -> "auto"
  ColorAlways -> "always"
  ColorNever -> "never"

-- | Decides whether one stream gets colors. 'ColorAlways' gives 'True' and
-- 'ColorNever' gives 'False'. 'ColorAuto' gives 'True' only when the
-- stream is a terminal, @NO_COLOR@ is unset or empty, and @TERM@ isn't
-- @dumb@.
--
-- Inputs: the @--color@ choice, the value of @NO_COLOR@, the value of
-- @TERM@, and whether the stream is a terminal.
colorEnabled :: ColorWhen -> Maybe String -> Maybe String -> Bool -> Bool
colorEnabled when noColor term isTerminal = case when of
  ColorAlways -> True
  ColorNever -> False
  ColorAuto -> isTerminal && maybe True null noColor && term /= Just "dumb"

-- | Runs 'colorEnabled' for a handle, reading @NO_COLOR@ and @TERM@ from
-- the environment.
colorFor :: ColorWhen -> Handle -> IO Bool
colorFor when handle =
  colorEnabled when <$> lookupEnv "NO_COLOR" <*> lookupEnv "TERM" <*> hIsTerminalDevice handle

-- | Decides how many columns wide output can be: @COLUMNS@ when it's a
-- positive number, otherwise the width the terminal reports, and 80 when
-- there's neither.
--
-- Inputs: the value of @COLUMNS@, and the width the terminal reports,
-- 'Nothing' when the stream isn't a terminal.
terminalWidth :: Maybe String -> Maybe Int -> Int
terminalWidth columns reported =
  case (positive =<< (readMaybe =<< columns), positive =<< reported) of
    (Just n, _) -> n
    (Nothing, Just n) -> n
    (Nothing, Nothing) -> 80
  where
    positive n = if n > 0 then Just n else Nothing

-- | Runs 'terminalWidth' for a handle, reading @COLUMNS@ from the
-- environment and asking the terminal when the handle is one.
widthFor :: Handle -> IO Int
widthFor handle = terminalWidth <$> lookupEnv "COLUMNS" <*> reported
  where
    reported = do
      isTerminal <- hIsTerminalDevice handle
      if not isTerminal
        then pure Nothing
        else do
          fd <- handleToFd handle
          n <- c_terminalWidth (fdFD fd)
          pure (if n > 0 then Just (fromIntegral n) else Nothing)

foreign import ccall unsafe "pantry_terminal_width"
  c_terminalWidth :: CInt -> IO CInt

-- | A color or emphasis Pantry uses.
data Style = Red | Yellow | Green | Cyan | Bold | Dim
  deriving stock (Eq, Show, Enum, Bounded)

-- | A piece of output, with the style to show it in, if any.
data Span = Span (Maybe Style) Text
  deriving stock (Eq, Show)

-- | Returns a span with no style.
plainSpan :: Text -> Span
plainSpan = Span Nothing

-- | Returns a span in the style.
styledSpan :: Style -> Text -> Span
styledSpan = Span . Just

-- | Returns the text of the spans, without styles or escaping.
spansText :: [Span] -> Text
spansText = Text.concat . map (\(Span _ t) -> t)

-- | Returns the spans as Pantry prints them. Escapes the text of each span
-- with 'printable'. With 'True', wraps each styled span in its ANSI codes
-- and a reset, @ESC[0m@. With 'False', returns 'printable' of
-- 'spansText'.
renderSpans :: Bool -> [Span] -> Text
renderSpans False spans = printable (spansText spans)
renderSpans True spans = Text.concat (map render spans)
  where
    render = \case
      Span (Just style) t | not (Text.null t) -> code style <> printable t <> reset
      Span _ t -> printable t
    reset = "\ESC[0m"
    code = \case
      Red -> "\ESC[31m"
      Green -> "\ESC[32m"
      Yellow -> "\ESC[33m"
      Cyan -> "\ESC[36m"
      Bold -> "\ESC[1m"
      Dim -> "\ESC[2m"

-- | Returns rows of cells as a table, where each cell is a list of spans.
-- Pads every cell but the last of a row to its column's widest cell, puts
-- two spaces between cells, and ends each row with a newline. Padding
-- stays plain, and each row drops trailing spaces.
tableSpans :: [[[Span]]] -> [Span]
tableSpans rows = concatMap row rows
  where
    width = Text.length . spansText
    widths = foldr (zipWith max . map width) (repeat 0) rows
    row cells = stripEnd (concat (zipWith3 cell [0 :: Int ..] widths cells)) <> [plainSpan "\n"]
      where
        lastIndex = length cells - 1
        cell i w spans
          | i == lastIndex = spans
          | otherwise = spans <> [plainSpan (Text.replicate (w - width spans) " " <> "  ")]
    stripEnd = reverse . dropBlank . reverse
    dropBlank = \case
      Span style t : rest
        | Text.null (Text.stripEnd t) -> dropBlank rest
        | otherwise -> Span style (Text.stripEnd t) : rest
      [] -> []

-- | Returns the text as Pantry prints it: control characters other than
-- newline and tab become @\\xHH@, such as @\\x1b@ for escape.
printable :: Text -> Text
printable = Text.concatMap $ \c ->
  if (c < ' ' && c /= '\n' && c /= '\t') || (c >= '\DEL' && c <= '\x9f')
    then Text.pack (printf "\\x%02x" (fromEnum c))
    else Text.singleton c

-- | Splits text into spans that color the labels @error:@ (red),
-- @warning:@ (yellow), and @note:@ (cyan) at the start of a line, after
-- any spaces. Leaves the rest plain. 'spansText' of the result is the
-- input.
labelSpans :: Text -> [Span]
labelSpans = concatMap label . lines'
  where
    label l =
      let (indent, rest) = Text.span (== ' ') l
       in case [(style, name) | (name, style) <- labels, name `Text.isPrefixOf` rest] of
            (style, name) : _ -> [plainSpan indent | not (Text.null indent)] <> [styledSpan style name, plainSpan (Text.drop (Text.length name) rest)]
            [] -> [plainSpan l]
    labels = [("error:", Red), ("warning:", Yellow), ("note:", Cyan)]

-- | Splits a unified diff into spans: file headers bold, other lines
-- starting with @+@ green, other lines starting with @-@ red, and lines
-- starting with @\@\@@ cyan. Leaves other lines plain. A file header is a
-- line starting with @--- @ followed by a line starting with @+++ @, and
-- that second line. So a removed line such as @---@ in a hunk stays red.
-- A styled span covers its line without the newline. 'spansText' of the
-- result is the input.
diffSpans :: Text -> [Span]
diffSpans t = concat (zipWith3 line (Nothing : map Just ls) ls (map Just (drop 1 ls) <> [Nothing]))
  where
    ls = lines' t
    line before l after =
      let (body, newline) = Text.span (/= '\n') l
       in case styleOf before body after of
            Just style -> [styledSpan style body] <> [plainSpan newline | not (Text.null newline)]
            Nothing -> [plainSpan l]
    styleOf before body after
      | "--- " `Text.isPrefixOf` body, maybe False ("+++ " `Text.isPrefixOf`) after = Just Bold
      | "+++ " `Text.isPrefixOf` body, maybe False ("--- " `Text.isPrefixOf`) before = Just Bold
      | "+" `Text.isPrefixOf` body = Just Green
      | "-" `Text.isPrefixOf` body = Just Red
      | "@@" `Text.isPrefixOf` body = Just Cyan
      | otherwise = Nothing

-- | Splits text into lines, each keeping its newline. The last line has
-- none when the text doesn't end in one.
lines' :: Text -> [Text]
lines' t
  | Text.null t = []
  | otherwise =
      let (l, rest) = Text.break (== '\n') t
       in case Text.uncons rest of
            Just (nl, more) -> Text.snoc l nl : lines' more
            Nothing -> [l]
