module Pantry.CliSpec (spec) where

import Data.List (isPrefixOf)
import Options.Applicative
import Pantry.Cli (parseArgs, versionString)
import System.Exit (ExitCode (..))
import Test.Hspec

-- | What pantry prints and how it exits, when parsing stops early.
rendered :: [String] -> Maybe (String, ExitCode)
rendered args = case parseArgs args of
  Failure failure -> Just (renderFailure failure "pantry")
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
