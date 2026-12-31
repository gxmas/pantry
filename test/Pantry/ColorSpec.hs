{-# LANGUAGE OverloadedStrings #-}

-- | Tests for "Pantry.Color", written from docs/cli.md and docs/design.md
-- ("Colors") and the haddocks of "Pantry.Color", not from any
-- implementation.
--
-- Where the docs are silent, a test carries a @SPEC GAP:@ comment that says
-- what it assumes.
module Pantry.ColorSpec (spec) where

import Control.Exception (bracket)
import Control.Monad (forM_)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as Text
import Pantry.Color
import System.Directory (getTemporaryDirectory, removeFile)
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.IO (Handle, hClose, openTempFile, stderr, stdout)
import Test.Hspec

-- | The styled spans of the result, as style and text, in order.
styledOnly :: [Span] -> [(Style, Text)]
styledOnly = mapMaybe $ \case
  Span (Just s) t -> Just (s, t)
  Span Nothing _ -> Nothing

esc :: Text
esc = "\ESC"

spec :: Spec
spec = do
  colorWhenSpec
  colorEnabledSpec
  colorForSpec
  terminalWidthSpec
  widthForSpec
  spanSpec
  renderSpansSpec
  printableSpec
  labelSpansSpec
  diffSpansSpec

colorWhenSpec :: Spec
colorWhenSpec = describe "colorWhenText" $ do
  it "gives auto, always, and never" $ do
    colorWhenText ColorAuto `shouldBe` "auto"
    colorWhenText ColorAlways `shouldBe` "always"
    colorWhenText ColorNever `shouldBe` "never"

  it "gives a different word for every choice" $
    map colorWhenText [minBound .. maxBound] `shouldBe` ["auto", "always", "never"]

colorEnabledSpec :: Spec
colorEnabledSpec = describe "colorEnabled" $ do
  let noColors = [Nothing, Just "", Just "1", Just "0", Just "false"]
      terms = [Nothing, Just "dumb", Just "xterm-256color", Just "", Just "screen"]
      ttys = [False, True]

  it "always gives True, whatever the environment and stream" $
    forM_ [(n, t, tty) | n <- noColors, t <- terms, tty <- ttys] $ \(n, t, tty) ->
      colorEnabled ColorAlways n t tty `shouldBe` True

  it "never gives False, whatever the environment and stream" $
    forM_ [(n, t, tty) | n <- noColors, t <- terms, tty <- ttys] $ \(n, t, tty) ->
      colorEnabled ColorNever n t tty `shouldBe` False

  it "auto gives True for a terminal with NO_COLOR unset and TERM set to a normal value" $
    colorEnabled ColorAuto Nothing (Just "xterm-256color") True `shouldBe` True

  it "auto gives True for a terminal with NO_COLOR empty" $
    colorEnabled ColorAuto (Just "") (Just "xterm") True `shouldBe` True

  it "auto gives False for a terminal with NO_COLOR set to a value" $
    colorEnabled ColorAuto (Just "1") (Just "xterm") True `shouldBe` False

  -- SPEC GAP: the docs say "set", with no exception for 0 or false, so any
  -- non-empty value turns colors off.
  it "auto gives False for NO_COLOR=0, as any non-empty value counts" $
    colorEnabled ColorAuto (Just "0") (Just "xterm") True `shouldBe` False

  it "auto gives False for a terminal with TERM=dumb" $
    colorEnabled ColorAuto Nothing (Just "dumb") True `shouldBe` False

  it "auto gives True for a terminal with TERM unset" $
    colorEnabled ColorAuto Nothing Nothing True `shouldBe` True

  it "auto gives True for a terminal with TERM empty" $
    colorEnabled ColorAuto Nothing (Just "") True `shouldBe` True

  it "auto gives False when the stream is not a terminal, with a clean environment" $
    colorEnabled ColorAuto Nothing (Just "xterm") False `shouldBe` False

  it "auto gives True exactly for a terminal, NO_COLOR unset or empty, and TERM not dumb" $
    forM_ [(n, t, tty) | n <- noColors, t <- terms, tty <- ttys] $ \(n, t, tty) ->
      colorEnabled ColorAuto n t tty
        `shouldBe` (tty && n `elem` [Nothing, Just ""] && t /= Just "dumb")

colorForSpec :: Spec
colorForSpec = describe "colorFor" $ do
  it "gives True for always on a handle that is not a terminal or on one that is" $ do
    colorFor ColorAlways stdout >>= (`shouldBe` True)
    colorFor ColorAlways stderr >>= (`shouldBe` True)

  it "gives False for never" $ do
    colorFor ColorNever stdout >>= (`shouldBe` False)
    colorFor ColorNever stderr >>= (`shouldBe` False)

terminalWidthSpec :: Spec
terminalWidthSpec = describe "terminalWidth" $ do
  it "uses COLUMNS when it's a positive number, over the terminal's width" $ do
    terminalWidth (Just "120") (Just 100) `shouldBe` 120
    terminalWidth (Just "40") Nothing `shouldBe` 40
    terminalWidth (Just "1") (Just 100) `shouldBe` 1

  it "uses the terminal's width when COLUMNS is unset" $
    terminalWidth Nothing (Just 100) `shouldBe` 100

  it "uses the terminal's width when COLUMNS isn't a positive number" $
    forM_ ["", "0", "-5", "wide", "80x", "12.5"] $ \c ->
      terminalWidth (Just c) (Just 100) `shouldBe` 100

  it "gives 80 when the stream isn't a terminal and COLUMNS is unset" $
    terminalWidth Nothing Nothing `shouldBe` 80

  it "gives 80 when the stream isn't a terminal and COLUMNS is invalid" $
    forM_ ["", "0", "-5", "wide"] $ \c ->
      terminalWidth (Just c) Nothing `shouldBe` 80

  it "gives 80 when the terminal reports no width" $ do
    terminalWidth Nothing (Just 0) `shouldBe` 80
    terminalWidth Nothing (Just (-1)) `shouldBe` 80

widthForSpec :: Spec
widthForSpec = describe "widthFor" $ do
  it "gives 80 for a file with COLUMNS unset" $
    withColumns Nothing (withFile' widthFor) >>= (`shouldBe` 80)

  it "gives 80 for a file with COLUMNS invalid" $
    withColumns (Just "wide") (withFile' widthFor) >>= (`shouldBe` 80)

  it "uses COLUMNS for a file" $
    withColumns (Just "132") (withFile' widthFor) >>= (`shouldBe` 132)

-- | Runs the action with @COLUMNS@ set to the value, or unset, and puts
-- the old value back afterwards.
withColumns :: Maybe String -> IO a -> IO a
withColumns value action =
  bracket (lookupEnv "COLUMNS") restore (\_ -> set value >> action)
  where
    set = maybe (unsetEnv "COLUMNS") (setEnv "COLUMNS")
    restore = set

-- | Runs the action on a handle to a scratch file, which isn't a terminal.
withFile' :: (Handle -> IO a) -> IO a
withFile' action = do
  tmp <- getTemporaryDirectory
  bracket
    (openTempFile tmp "pantry-color")
    (\(file, handle) -> hClose handle >> removeFile file)
    (action . snd)

spanSpec :: Spec
spanSpec = describe "Span" $ do
  it "plainSpan has no style" $
    plainSpan "x" `shouldBe` Span Nothing "x"

  it "styledSpan has the style" $
    forM_ [minBound .. maxBound] $ \s ->
      styledSpan s "x" `shouldBe` Span (Just s) "x"

  describe "spansText" $ do
    it "joins the text of the spans, without styles" $
      spansText [plainSpan "a", styledSpan Red "b", styledSpan Bold "c", plainSpan "d"]
        `shouldBe` "abcd"

    it "is empty for no spans" $
      spansText [] `shouldBe` ""

    it "does not escape" $
      spansText [styledSpan Red "a\ESCb"] `shouldBe` "a\ESCb"

    it "keeps empty spans harmless" $
      spansText [plainSpan "", styledSpan Green "", plainSpan "x"] `shouldBe` "x"

renderSpansSpec :: Spec
renderSpansSpec = describe "renderSpans" $ do
  it "wraps each style in its ANSI code and a reset" $
    forM_
      [ (Red, "\ESC[31m")
      , (Green, "\ESC[32m")
      , (Yellow, "\ESC[33m")
      , (Cyan, "\ESC[36m")
      , (Bold, "\ESC[1m")
      , (Dim, "\ESC[2m")
      ]
      $ \(s, code) ->
        renderSpans True [styledSpan s "word"] `shouldBe` code <> "word\ESC[0m"

  it "adds no codes to plain spans" $
    renderSpans True [plainSpan "just text\n"] `shouldBe` "just text\n"

  it "wraps only the styled spans of a mix" $
    renderSpans True [plainSpan "a ", styledSpan Red "error:", plainSpan " b"]
      `shouldBe` "a \ESC[31merror:\ESC[0m b"

  it "wraps each of two adjacent styled spans on its own" $
    renderSpans True [styledSpan Yellow "update available", plainSpan ", ", styledSpan Yellow "changed"]
      `shouldBe` "\ESC[33mupdate available\ESC[0m, \ESC[33mchanged\ESC[0m"

  it "renders no spans as empty text" $ do
    renderSpans True [] `shouldBe` ""
    renderSpans False [] `shouldBe` ""

  it "with False adds no codes and equals printable of spansText" $ do
    let spans = [plainSpan "a\ESC", styledSpan Red "b\SOH", styledSpan Dim "c\n\t"]
    renderSpans False spans `shouldBe` printable (spansText spans)
    renderSpans False [styledSpan Red "error:", plainSpan " x"] `shouldBe` "error: x"

  it "escapes an escape character in a styled span before adding codes, with True" $
    renderSpans True [styledSpan Red "a\ESC[2Jb"]
      `shouldBe` "\ESC[31ma\\x1b[2Jb\ESC[0m"

  it "escapes an escape character in a plain span, with True" $
    renderSpans True [plainSpan "a\ESC[31mb"] `shouldBe` "a\\x1b[31mb"

  it "escapes control characters in spans, with False" $ do
    renderSpans False [styledSpan Green "a\ESCb"] `shouldBe` "a\\x1bb"
    renderSpans False [plainSpan "a\ESCb"] `shouldBe` "a\\x1bb"

  it "puts no raw escape in the output except the codes it adds" $ do
    let out = renderSpans True [plainSpan "\ESC\ESC", styledSpan Cyan "\ESC[0m"]
    Text.count esc out `shouldBe` 2 -- the Cyan code and its reset
    out `shouldBe` "\\x1b\\x1b\ESC[36m\\x1b[0m\ESC[0m"

  it "keeps newline and tab in styled spans" $
    renderSpans True [styledSpan Bold "a\tb\n"] `shouldBe` "\ESC[1ma\tb\n\ESC[0m"

printableSpec :: Spec
printableSpec = describe "printable" $ do
  it "leaves ordinary text alone" $
    printable "plain text, 100% fine." `shouldBe` "plain text, 100% fine."

  it "leaves newline and tab" $
    printable "a\tb\nc" `shouldBe` "a\tb\nc"

  it "turns escape into \\x1b" $
    printable "\ESC[31m" `shouldBe` "\\x1b[31m"

  it "turns other control characters into \\xHH" $ do
    printable "\NUL" `shouldBe` "\\x00"
    printable "\SOH" `shouldBe` "\\x01"
    printable "\US" `shouldBe` "\\x1f"

  it "is empty for empty text" $
    printable "" `shouldBe` ""

  it "leaves unicode text alone" $
    printable "caf\233 \26085\26412 \128512" `shouldBe` "caf\233 \26085\26412 \128512"

labelSpansSpec :: Spec
labelSpansSpec = describe "labelSpans" $ do
  it "colors error: red, warning: yellow, and note: cyan, only the label" $ do
    styledOnly (labelSpans "error: boom\n") `shouldBe` [(Red, "error:")]
    styledOnly (labelSpans "warning: hmm\n") `shouldBe` [(Yellow, "warning:")]
    styledOnly (labelSpans "note: fyi\n") `shouldBe` [(Cyan, "note:")]

  it "colors a label after leading spaces, without coloring the spaces" $ do
    styledOnly (labelSpans "  error: bad field\n") `shouldBe` [(Red, "error:")]
    styledOnly (labelSpans "    note: x") `shouldBe` [(Cyan, "note:")]

  it "does not color a label in the middle of a line" $ do
    styledOnly (labelSpans "see error: here\n") `shouldBe` []
    styledOnly (labelSpans "x warning: y") `shouldBe` []
    styledOnly (labelSpans "has problems: error: x") `shouldBe` []

  it "colors a label on every line that starts with one" $
    styledOnly (labelSpans "error: a\nok\n  warning: b\nsee note: c\nnote: d\n")
      `shouldBe` [(Red, "error:"), (Yellow, "warning:"), (Cyan, "note:")]

  it "does not color a label word without its colon" $
    styledOnly (labelSpans "error without colon\nwarning\n") `shouldBe` []

  it "does not color a word that only starts like a label" $
    styledOnly (labelSpans "errors: x\nnotes: y\n") `shouldBe` []

  it "leaves text without labels plain" $
    styledOnly (labelSpans "hello\nworld\n") `shouldBe` []

  it "round-trips through spansText" $
    forM_
      [ ""
      , "\n"
      , "error:"
      , "error: boom\n"
      , "  warning: x\n  note: y"
      , "plain\nerror: a\n\n  \nnote:\n"
      , "tab\terror: x"
      , "caf\233 error: \26085"
      ]
      $ \t -> spansText (labelSpans t) `shouldBe` t

  it "gives empty text for empty input" $
    spansText (labelSpans "") `shouldBe` ""

  it "keeps a catalog's escape character in the text, to be escaped by renderSpans" $ do
    let out = renderSpans True (labelSpans "error: \ESC[31mfake\n")
    out `shouldBe` "\ESC[31merror:\ESC[0m \\x1b[31mfake\n"

diffSpansSpec :: Spec
diffSpansSpec = describe "diffSpans" $ do
  it "colors the classes of a unified diff" $
    styledOnly (diffSpans "--- a/f\n+++ b/f\n@@ -1,2 +1,2 @@\n ctx\n-old\n+new\n")
      `shouldBe` [ (Bold, "--- a/f")
                 , (Bold, "+++ b/f")
                 , (Cyan, "@@ -1,2 +1,2 @@")
                 , (Red, "-old")
                 , (Green, "+new")
                 ]

  -- SPEC: a file header is a line starting
  -- with "--- " immediately followed by a line starting with "+++ ".
  it "gives a --- line followed by a +++ line bold, both" $ do
    styledOnly (diffSpans "--- a\n+++ b\n") `shouldBe` [(Bold, "--- a"), (Bold, "+++ b")]
    styledOnly (diffSpans "--- a\n+++ b") `shouldBe` [(Bold, "--- a"), (Bold, "+++ b")]

  it "gives a --- line that is not followed by a +++ line red" $ do
    styledOnly (diffSpans "---\n") `shouldBe` [(Red, "---")]
    styledOnly (diffSpans "--- x\n") `shouldBe` [(Red, "--- x")]
    styledOnly (diffSpans "--- x") `shouldBe` [(Red, "--- x")]
    styledOnly (diffSpans "--- x\n y\n+++ z\n") `shouldBe` [(Red, "--- x"), (Green, "+++ z")]

  it "gives a +++ line that does not follow a --- line green" $ do
    styledOnly (diffSpans "+++\n") `shouldBe` [(Green, "+++")]
    styledOnly (diffSpans "+++ x\n") `shouldBe` [(Green, "+++ x")]
    styledOnly (diffSpans " c\n+++ x\n") `shouldBe` [(Green, "+++ x")]

  it "gives the +++ line after a bare --- line green, since the header needs the space" $
    styledOnly (diffSpans "---\n+++ x\n") `shouldBe` [(Red, "---"), (Green, "+++ x")]

  it "treats each --- then +++ pair as a header, as in a diff of several files" $
    styledOnly (diffSpans "--- a\n+++ b\n@@ -1 +1 @@\n-x\n+y\n--- c\n+++ d\n")
      `shouldBe` [ (Bold, "--- a"), (Bold, "+++ b"), (Cyan, "@@ -1 +1 @@")
                 , (Red, "-x"), (Green, "+y"), (Bold, "--- c"), (Bold, "+++ d") ]

  it "gives a line of two dashes or two pluses red or green" $ do
    styledOnly (diffSpans "-- x\n") `shouldBe` [(Red, "-- x")]
    styledOnly (diffSpans "++ x\n") `shouldBe` [(Green, "++ x")]

  it "colors a bare + or - line" $ do
    styledOnly (diffSpans "+\n") `shouldBe` [(Green, "+")]
    styledOnly (diffSpans "-\n") `shouldBe` [(Red, "-")]

  it "leaves context lines plain" $
    styledOnly (diffSpans " same\nother\n\n") `shouldBe` []

  it "keeps the newline out of a styled span" $ do
    let spans = diffSpans "+a\n-b\n@@ x @@\n"
    forM_ (styledOnly spans) $ \(_, t) -> Text.isInfixOf "\n" t `shouldBe` False

  it "colors a last line without a trailing newline" $ do
    styledOnly (diffSpans "-old\n+new") `shouldBe` [(Red, "-old"), (Green, "+new")]
    styledOnly (diffSpans "@@ -1 +1 @@") `shouldBe` [(Cyan, "@@ -1 +1 @@")]

  it "gives nothing colored for empty input" $ do
    spansText (diffSpans "") `shouldBe` ""
    styledOnly (diffSpans "") `shouldBe` []

  it "round-trips through spansText" $
    forM_
      [ ""
      , "\n"
      , "\n\n"
      , "+a"
      , "+a\n"
      , "--- a\n+++ b\n@@ -1 +1 @@\n-x\n+y\n z"
      , "-old\n+new"
      , "plain\n\nlines\n"
      , "+caf\233 \26085\n"
      ]
      $ \t -> spansText (diffSpans t) `shouldBe` t

  it "leaves control characters for renderSpans to escape" $
    renderSpans True (diffSpans "+a\ESCb\n")
      `shouldBe` "\ESC[32m+a\\x1bb\ESC[0m\n"
