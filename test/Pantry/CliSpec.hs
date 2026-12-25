module Pantry.CliSpec (spec) where

import Data.List (isPrefixOf)
import Options.Applicative
import Pantry.Cli (Command (..), parseArgs, printable, versionString)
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

spec :: Spec
spec = do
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
