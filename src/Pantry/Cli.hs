-- | Command-line interface: argument parsing and dispatch.
module Pantry.Cli
  ( main
  , Command (..)
  , parseArgs
  , versionString
  ) where

import Control.Monad (unless)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as Text
import Data.Version (showVersion)
import Options.Applicative
import Pantry.Catalogs
import Pantry.Diagnostic (Diagnostic, renderDiagnostic)
import Pantry.Subscriptions (Location (..), Subscription (..), readSubscriptions)
import Pantry.Validate (validateDir)
import Paths_pantry (version)
import System.Environment (getArgs)
import System.Exit (exitFailure)
import System.FilePath ((</>))
import System.IO (stderr)

data Command
  = -- | Check the catalog in this directory.
    Validate FilePath
  | -- | Show the catalogs in the subscriptions file.
    CatalogList
  | -- | Add a catalog: location, @--name@, @--ref@.
    CatalogAdd Text (Maybe Text) (Maybe Text)
  | -- | Stop following a catalog.
    CatalogRemove Text
  | -- | Fetch the latest commit of these catalogs, or of all of them.
    CatalogUpdate [Text]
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
    dirs <- defaultDirs
    readSubscriptions (dirsSubscriptions dirs) >>= \case
      Left ds -> failWith (SubscriptionsProblems ds)
      Right subs -> do
        state <- readState dirs
        Text.putStr (renderSubscriptions state subs)
  CatalogAdd loc name ref -> do
    dirs <- defaultDirs
    addCatalog dirs (AddRequest loc name ref) >>= \case
      Left err -> failWith err
      Right sub -> do
        state <- readState dirs
        Text.putStrLn ("added " <> subscriptionName sub <> ": " <> describe state sub)
  CatalogRemove name -> do
    dirs <- defaultDirs
    removeCatalog dirs name >>= \case
      Left err -> failWith err
      Right () -> Text.putStrLn ("removed " <> name)
  CatalogUpdate names -> do
    dirs <- defaultDirs
    updateCatalogs dirs names >>= \case
      Left err -> failWith err
      Right results -> do
        mapM_ (Text.putStr . renderUpdate) results
        unless (all succeeded results) exitFailure
  where
    succeeded = \case
      Kept {} -> False
      UpdateFailed {} -> False
      _ -> True

-- | Print an error and exit with code 1.
failWith :: CatalogError -> IO a
failWith err = do
  Text.hPutStr stderr (renderError err)
  exitFailure

renderError :: CatalogError -> Text
renderError = \case
  SubscriptionsProblems ds -> renderDiagnostics ds
  CatalogProblems ds -> "error: the catalog has problems, so Pantry didn't add it:\n" <> renderDiagnostics ds
  NameTaken n -> line ("a catalog named " <> q n <> " already exists; choose another name with --name")
  InvalidName n -> line (q n <> " isn't a valid catalog name; start with a lowercase letter or digit, use only lowercase letters, digits, and hyphens, and choose one with --name")
  UnknownCatalog n -> line ("no catalog named " <> q n <> "; see pantry catalog list")
  InvalidLocation m -> line m
  GitMissing -> line "git isn't installed; Pantry needs it to fetch catalogs"
  GitFailed m -> line ("git failed: " <> m)
  where
    line m = "error: " <> m <> "\n"
    q n = "\"" <> n <> "\""

renderDiagnostics :: [Diagnostic] -> Text
renderDiagnostics = Text.unlines . map renderDiagnostic

renderUpdate :: UpdateResult -> Text
renderUpdate = \case
  Updated n Nothing new -> n <> ": updated to " <> shortCommit new <> "\n"
  Updated n (Just old) new -> n <> ": updated " <> shortCommit old <> " -> " <> shortCommit new <> "\n"
  Unchanged n c -> n <> ": up to date at " <> shortCommit c <> "\n"
  Kept n old ds ->
    n <> ": " <> maybe "not updated" (("kept " <>) . shortCommit) old <> "; the latest commit has problems:\n" <> renderDiagnostics ds
  Local n -> n <> ": a local directory, nothing to fetch\n"
  UpdateFailed n err -> n <> ": " <> Text.drop (Text.length "error: ") (renderError err)

-- | The first 7 characters of a commit hash.
shortCommit :: Text -> Text
shortCommit = Text.take 7

-- | One line per catalog: name, then where it lives, then the fetched
-- commit.
renderSubscriptions :: Map Text Text -> [Subscription] -> Text
renderSubscriptions state subs = Text.unlines (map row subs)
  where
    width = maximum (0 : map (Text.length . subscriptionName) subs)
    row sub = Text.justifyLeft width ' ' (subscriptionName sub) <> "  " <> describe state sub

-- | Where a catalog lives, and for a URL the commit fetched.
describe :: Map Text Text -> Subscription -> Text
describe state (Subscription name loc) = case loc of
  GitUrl u ref -> u <> maybe "" (\r -> " (" <> r <> ")") ref <> " " <> maybe "not fetched" (("at " <>) . shortCommit) (Map.lookup name state)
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
                    <> command
                      "add"
                      ( info
                          ( CatalogAdd
                              <$> strArgument (metavar "LOCATION" <> help "A git URL, or a catalog directory")
                              <*> optional (strOption (long "name" <> metavar "NAME" <> help "The name to give the catalog"))
                              <*> optional (strOption (long "ref" <> metavar "REF" <> help "The branch or tag to follow"))
                          )
                          (progDesc "Check a catalog and follow it.")
                      )
                    <> command
                      "remove"
                      ( info
                          (CatalogRemove <$> strArgument (metavar "NAME"))
                          (progDesc "Stop following a catalog.")
                      )
                    <> command
                      "update"
                      ( info
                          (CatalogUpdate <$> many (strArgument (metavar "NAME...")))
                          (progDesc "Fetch the latest commit of each catalog, or of the ones named.")
                      )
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
