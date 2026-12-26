module Pantry.CliSpec (spec) where

import Data.List (isPrefixOf)
import Options.Applicative
import Pantry.Cli (Command (..), parseArgs, parseInvocation, printable, versionString)
import Pantry.Color (ColorWhen (..))
import System.Exit (ExitCode (..))
import Test.Hspec

-- | What pantry prints and how it exits, when parsing stops early.
rendered :: [String] -> Maybe (String, ExitCode)
rendered args = case parseArgs args of
  Failure failure -> Just (renderFailure failure "pantry")
  _ -> Nothing

-- | Parses the arguments. Returns the command, or 'Nothing' when they
-- don't parse.
parsed :: [String] -> Maybe Command
parsed args = case parseArgs args of
  Success c -> Just c
  _ -> Nothing

-- | Parses the arguments with 'parseInvocation'. Returns the @--color@
-- choice and the command, or 'Nothing' when they don't parse.
invoked :: [String] -> Maybe (ColorWhen, Command)
invoked args = case parseInvocation args of
  Success r -> Just r
  _ -> Nothing

spec :: Spec
spec = do
  parseInvocationSpec
  describe "--version" $
    it "prints the package version and exits successfully" $
      rendered ["--version"] `shouldBe` Just (versionString, ExitSuccess)

  describe "no arguments" $
    it "prints the help text" $
      fmap (("Usage: pantry" `isPrefixOf`) . fst) (rendered [])
        `shouldBe` Just True

  describe "status" $ do
    it "parses with no arguments" $
      parsed ["status"] `shouldBe` Just Status

    it "rejects an argument" $
      parsed ["status", "official/restate"] `shouldBe` Nothing

  describe "upgrade" $ do
    it "parses with no names as upgrade-everything, without force or yes" $
      parsed ["upgrade"] `shouldBe` Just (Upgrade [] False False)

    it "takes one name" $
      parsed ["upgrade", "official/restate"]
        `shouldBe` Just (Upgrade ["official/restate"] False False)

    it "takes several names in order, bare or qualified" $
      parsed ["upgrade", "restate", "mine/sharpen"]
        `shouldBe` Just (Upgrade ["restate", "mine/sharpen"] False False)

    it "takes --force" $
      parsed ["upgrade", "official/restate", "--force"]
        `shouldBe` Just (Upgrade ["official/restate"] True False)

    it "takes --yes" $
      parsed ["upgrade", "--yes"] `shouldBe` Just (Upgrade [] False True)

    it "takes --force and --yes together, before or after the names" $ do
      parsed ["upgrade", "--force", "--yes", "restate"]
        `shouldBe` Just (Upgrade ["restate"] True True)
      parsed ["upgrade", "restate", "--yes", "--force"]
        `shouldBe` Just (Upgrade ["restate"] True True)

    it "rejects an unknown option" $
      parsed ["upgrade", "--tool", "codex"] `shouldBe` Nothing

  describe "printable" $ do
    it "turns ESC into \\x1b" $
      printable "a\ESC[2Jb" `shouldBe` "a\\x1b[2Jb"

    it "keeps newline and tab" $
      printable "a\nb\tc" `shouldBe` "a\nb\tc"

    it "writes other C0 characters as lowercase hex" $ do
      printable "\NUL" `shouldBe` "\\x00"
      printable "\a" `shouldBe` "\\x07"
      printable "\BS" `shouldBe` "\\x08"
      printable "\r" `shouldBe` "\\x0d"
      printable "\US" `shouldBe` "\\x1f"

    it "writes DEL as \\x7f" $
      printable "\DEL" `shouldBe` "\\x7f"

    it "writes C1 characters (U+0080 to U+009F) as lowercase hex" $ do
      printable "\x80" `shouldBe` "\\x80"
      printable "\x9b" `shouldBe` "\\x9b"
      printable "\x9f" `shouldBe` "\\x9f"

    it "leaves the characters just outside the C1 range alone" $ do
      printable "\xa0" `shouldBe` "\xa0"
      printable " ~" `shouldBe` " ~"

    it "leaves other non-ASCII text unchanged" $ do
      printable "caf\xe9" `shouldBe` "caf\xe9"
      printable "\x1F600 \x65E5\x672C\x8A9E" `shouldBe` "\x1F600 \x65E5\x672C\x8A9E"

    it "handles empty text and text with nothing to change" $ do
      printable "" `shouldBe` ""
      printable "plain text" `shouldBe` "plain text"

    it "escapes every control character in a mixed string" $
      printable "\ESC]0;title\a\n\t\x85\&end" `shouldBe` "\\x1b]0;title\\x07\n\t\\x85end"

parseInvocationSpec :: Spec
parseInvocationSpec = describe "parseInvocation" $ do
  it "gives ColorAuto when --color is absent" $
    invoked ["status"] `shouldBe` Just (ColorAuto, Status)

  it "takes --color before the command name" $
    invoked ["--color", "never", "status"] `shouldBe` Just (ColorNever, Status)

  it "takes --color after the command name" $
    invoked ["status", "--color", "always"] `shouldBe` Just (ColorAlways, Status)

  it "takes every value, before and after" $ do
    mapM_
      (\(w, c) -> do
          invoked ["--color", w, "status"] `shouldBe` Just (c, Status)
          invoked ["status", "--color", w] `shouldBe` Just (c, Status))
      [("auto", ColorAuto), ("always", ColorAlways), ("never", ColorNever)]

  it "lets the one after the command name win when both are given" $ do
    invoked ["--color", "never", "status", "--color", "always"] `shouldBe` Just (ColorAlways, Status)
    invoked ["--color", "always", "status", "--color", "never"] `shouldBe` Just (ColorNever, Status)
    invoked ["--color", "never", "status", "--color", "auto"] `shouldBe` Just (ColorAuto, Status)

  it "rejects an invalid value, before and after" $ do
    invoked ["--color", "sometimes", "status"] `shouldBe` Nothing
    invoked ["status", "--color", "sometimes"] `shouldBe` Nothing

  it "rejects values in the wrong case or empty" $ do
    invoked ["--color", "Always", "status"] `shouldBe` Nothing
    invoked ["--color", "", "status"] `shouldBe` Nothing

  it "rejects --color with no value" $ do
    invoked ["status", "--color"] `shouldBe` Nothing
    invoked ["--color"] `shouldBe` Nothing

  it "still needs a command" $
    invoked ["--color", "never"] `shouldBe` Nothing

  it "accepts --color on several commands, before and after, keeping their arguments" $
    mapM_
      (\(args, cmd) -> do
          invoked ("--color" : "always" : args) `shouldBe` Just (ColorAlways, cmd)
          invoked (args <> ["--color", "never"]) `shouldBe` Just (ColorNever, cmd))
      [ (["status"], Status)
      , (["upgrade", "--yes", "restate"], Upgrade ["restate"] False True)
      , (["upgrade"], Upgrade [] False False)
      , (["show", "official/restate"], Show "official/restate")
      , (["catalog", "list"], CatalogList)
      , (["catalog", "remove", "official"], CatalogRemove "official")
      , (["catalog", "update"], CatalogUpdate [])
      ]

  it "accepts --color on nested catalog add, in any of the places" $ do
    invoked ["catalog", "add", "https://x/y.git", "--color", "always"]
      `shouldBe` Just (ColorAlways, CatalogAdd "https://x/y.git" Nothing Nothing)
    invoked ["--color", "never", "catalog", "add", "https://x/y.git", "--name", "n"]
      `shouldBe` Just (ColorNever, CatalogAdd "https://x/y.git" (Just "n") Nothing)
    invoked ["catalog", "add", "--color", "always", "https://x/y.git"]
      `shouldBe` Just (ColorAlways, CatalogAdd "https://x/y.git" Nothing Nothing)
    invoked ["catalog", "--color", "always", "add", "https://x/y.git"]
      `shouldBe` Just (ColorAlways, CatalogAdd "https://x/y.git" Nothing Nothing)

  it "parses the command like parseArgs does when no --color is given" $
    mapM_
      (\args -> fmap snd (invoked args) `shouldBe` parsed args)
      [ ["status"], ["upgrade", "--force", "a"], ["catalog", "list"], ["status", "extra"], ["bogus"] ]

  it "leaves parseArgs unchanged for commands without --color" $
    parsed ["status"] `shouldBe` Just Status

  it "shows the help text with no arguments" $
    case parseInvocation [] of
      Failure _ -> pure ()
      _ -> expectationFailure "expected the help text"
