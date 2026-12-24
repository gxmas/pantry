module Pantry.CliSpec (spec) where

import Options.Applicative
import Pantry.Cli (parserInfo, versionString)
import System.Exit (ExitCode (..))
import Test.Hspec

spec :: Spec
spec =
  describe "--version" $
    it "prints the package version and exits successfully" $
      case execParserPure defaultPrefs parserInfo ["--version"] of
        Failure failure ->
          renderFailure failure "pantry"
            `shouldBe` (versionString, ExitSuccess)
        _ -> expectationFailure "expected --version to exit"
