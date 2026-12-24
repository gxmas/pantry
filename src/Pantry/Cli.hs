-- | Command-line interface: argument parsing and dispatch.
module Pantry.Cli
  ( main
  , Command (..)
  , parseArgs
  , versionString
  ) where

import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Version (showVersion)
import Options.Applicative
import Pantry.Diagnostic (renderDiagnostic)
import Pantry.Subscriptions (Location (..), Subscription (..), readSubscriptions, subscriptionsFile)
import Pantry.Validate (validateDir)
import Paths_pantry (version)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))

data Command
  = -- | Check the catalog in this directory.
    Validate FilePath
  | -- | Show the catalogs in the subscriptions file.
    CatalogList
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
  CatalogList -> do
    file <- subscriptionsFile
    readSubscriptions file >>= \case
      Left diagnostics -> do
        mapM_ (Text.putStrLn . renderDiagnostic) diagnostics
        exitFailure
      Right subs -> Text.putStr (renderSubscriptions subs)

-- | One line per catalog: name, then where it lives.
renderSubscriptions :: [Subscription] -> Text
renderSubscriptions subs = Text.unlines (map row subs)
  where
    width = maximum (0 : map (Text.length . subscriptionName) subs)
    row (Subscription name loc) = Text.justifyLeft width ' ' name <> "  " <> describe loc
    describe = \case
      GitUrl u Nothing -> u
      GitUrl u (Just ref) -> u <> " (" <> ref <> ")"
      LocalPath p -> Text.pack p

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
        "catalog"
        ( info
            ( hsubparser
                ( command
                    "list"
                    (info (pure CatalogList) (progDesc "Show the catalogs you follow."))
                )
            )
            (progDesc "Manage the catalogs you follow.")
        )
        <> command
        "validate"
        ( info
            (Validate <$> strArgument (metavar "DIR" <> value "." <> showDefault <> help "Catalog directory"))
            (progDesc "Check a catalog against the catalog format.")
        )
    )

-- | The version @pantry --version@ prints.
versionString :: String
versionString = showVersion version
