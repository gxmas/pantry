-- | Tests for the command line of @pantry store@, @pantry drift@, and
-- @pantry watch@, written from docs/cli.md.
module Pantry.MaintainCliSpec (spec) where

import Options.Applicative
import Pantry.Cli (Command (..), parseArgs)
import Test.Hspec

-- | Parses the arguments. Returns the command, or 'Nothing' when they
-- don't parse.
parsed :: [String] -> Maybe Command
parsed args = case parseArgs args of
  Success c -> Just c
  _ -> Nothing

spec :: Spec
spec = do
  describe "store" $ do
    it "takes an entry and defaults --dir to the current directory" $
      parsed ["store", "unslop"] `shouldBe` Just (Store "unslop" ".")

    it "takes --dir before or after the entry" $ do
      parsed ["store", "unslop", "--dir", "cat"] `shouldBe` Just (Store "unslop" "cat")
      parsed ["store", "--dir", "cat", "unslop"] `shouldBe` Just (Store "unslop" "cat")

    it "needs an entry" $ do
      parsed ["store"] `shouldBe` Nothing
      parsed ["store", "--dir", "cat"] `shouldBe` Nothing

    it "takes only one entry" $
      parsed ["store", "a", "b"] `shouldBe` Nothing

    it "needs a value for --dir" $
      parsed ["store", "unslop", "--dir"] `shouldBe` Nothing

    it "rejects an option it doesn't have" $
      parsed ["store", "unslop", "--force"] `shouldBe` Nothing

  describe "drift" $ do
    it "parses with no entry and --dir defaulting to the current directory" $
      parsed ["drift"] `shouldBe` Just (Drift Nothing ".")

    it "takes one entry" $
      parsed ["drift", "unslop"] `shouldBe` Just (Drift (Just "unslop") ".")

    it "takes --dir with and without an entry" $ do
      parsed ["drift", "--dir", "cat"] `shouldBe` Just (Drift Nothing "cat")
      parsed ["drift", "unslop", "--dir", "cat"] `shouldBe` Just (Drift (Just "unslop") "cat")

    it "takes only one entry" $
      parsed ["drift", "a", "b"] `shouldBe` Nothing

  describe "watch" $ do
    it "parses with no entry and --dir defaulting to the current directory" $
      parsed ["watch"] `shouldBe` Just (Watch Nothing ".")

    it "takes one entry" $
      parsed ["watch", "unslop"] `shouldBe` Just (Watch (Just "unslop") ".")

    it "takes --dir with and without an entry" $ do
      parsed ["watch", "--dir", "cat"] `shouldBe` Just (Watch Nothing "cat")
      parsed ["watch", "unslop", "--dir", "cat"] `shouldBe` Just (Watch (Just "unslop") "cat")

    it "takes only one entry" $
      parsed ["watch", "a", "b"] `shouldBe` Nothing
