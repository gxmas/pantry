-- | Command-line interface: argument parsing and dispatch.
module Pantry.Cli
  ( main
  , Command (..)
  , parseArgs
  , versionString
  ) where

import Data.Text.IO qualified as Text
import Data.Version (showVersion)
import Options.Applicative
import Pantry.Diagnostic (renderDiagnostic)
import Pantry.Validate (validateDir)
import Paths_pantry (version)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))

data Command
  = -- | Check the catalog in this directory.
    Validate FilePath
  deriving stock (Eq, Show)

main :: IO ()
main = getArgs >>= handleParseResult . parseArgs >>= run

run :: Command -> IO ()
run = \case
  Validate dir -> do
    diagnostics <- validateDir dir
    if null diagnostics
      then putStrLn (dir </> "catalog.yaml" <> ": valid")
      else do
        mapM_ (Text.putStrLn . renderDiagnostic) diagnostics
        exitFailure

-- | Parse the command line. With no arguments, show the help text.
parseArgs :: [String] -> ParserResult Command
parseArgs = execParserPure (prefs showHelpOnEmpty) parserInfo

parserInfo :: ParserInfo Command
parserInfo =
  info
    (commands <**> simpleVersioner versionString <**> helper)
    ( fullDesc
        <> progDesc "Install components from catalogs you choose."
    )

commands :: Parser Command
commands =
  hsubparser
    ( command
        "validate"
        ( info
            (Validate <$> strArgument (metavar "DIR" <> value "." <> showDefault <> help "Catalog directory"))
            (progDesc "Check a catalog against the catalog format.")
        )
    )

-- | The version @pantry --version@ prints.
versionString :: String
versionString = showVersion version
