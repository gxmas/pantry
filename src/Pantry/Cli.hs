-- | Command-line interface: argument parsing and dispatch.
module Pantry.Cli
  ( main
  , parseArgs
  , versionString
  ) where

import Data.Version (showVersion)
import Options.Applicative
import Paths_pantry (version)
import System.Environment (getArgs)

main :: IO ()
main = getArgs >>= handleParseResult . parseArgs

-- | Parse the command line. With no arguments, show the help text.
parseArgs :: [String] -> ParserResult ()
parseArgs [] = Failure (parserFailure defaultPrefs parserInfo (ShowHelpText Nothing) mempty)
parseArgs args = execParserPure defaultPrefs parserInfo args

parserInfo :: ParserInfo ()
parserInfo =
  info
    (pure () <**> simpleVersioner versionString <**> helper)
    ( fullDesc
        <> progDesc "Install components from catalogs you choose."
    )

-- | The version @pantry --version@ prints.
versionString :: String
versionString = showVersion version
