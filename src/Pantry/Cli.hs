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
import Pantry.Entries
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
  | -- | List the entries of every catalog that match.
    List Filter
  | -- | Show one entry.
    Show Text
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
  List f -> do
    dirs <- defaultDirs
    (entries, skipped, names) <- load dirs
    case filterCatalog f of
      Just c | c `notElem` names -> failWith (UnknownCatalog c)
      _ -> pure ()
    Text.putStr (renderEntries (filter (matches f) entries))
    unless (all isNote skipped) exitFailure
  Show arg -> do
    dirs <- defaultDirs
    (entries, _, names) <- load dirs
    case findEntry names arg entries of
      Found e -> Text.putStr (renderEntry e)
      Ambiguous es ->
        failText
          ( "\"" <> arg <> "\" is in more than one catalog; name one of: "
              <> Text.intercalate ", " [refName (entryCatalog e) <> "/" <> arg | e <- es]
          )
      NoEntry -> failText ("no entry named \"" <> arg <> "\"; see pantry list")
      NoCatalog c -> failWith (UnknownCatalog c)
  where
    -- Read every catalog, and print why any were skipped.
    load dirs =
      loadEntries dirs >>= \case
        Left err -> failWith err
        Right (entries, skipped) -> do
          mapM_ (Text.hPutStr stderr . renderSkipped) skipped
          names <- either (const []) (map subscriptionName) <$> readSubscriptions (dirsSubscriptions dirs)
          pure (entries, skipped, names)
    isNote = \case
      HasProblems {} -> False
      _ -> True
    failText m = Text.hPutStrLn stderr ("error: " <> m) >> exitFailure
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

renderSkipped :: Skipped -> Text
renderSkipped = \case
  NotFetched n -> "note: " <> n <> " isn't fetched yet; run pantry catalog update\n"
  CacheMissing n -> "note: " <> n <> "'s fetched copy is missing; run pantry catalog update\n"
  HasProblems n ds -> "error: " <> n <> " has problems:\n" <> renderDiagnostics ds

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
          "list"
          ( info
              ( fmap List $
                  Filter
                    <$> optional (strOption (long "catalog" <> metavar "NAME" <> help "Only entries in this catalog"))
                    <*> optional (option (enumReader (Text.unpack . typeText)) (long "type" <> metavar "TYPE" <> help "Only entries of this type: skill, agent, hook, script, library, or cli"))
                    <*> optional (option (enumReader (Text.unpack . toolText)) (long "tool" <> metavar "TOOL" <> help "Only entries that work with this tool: claude-code, codex, or cursor"))
                    <*> optional (strOption (long "category" <> metavar "NAME" <> help "Only entries in this category"))
                    <*> switch (long "ready" <> help "Only entries with status ready")
              )
              (progDesc "List the entries in your catalogs.")
          )
        <> command
          "show"
          ( info
              (Show <$> strArgument (metavar "NAME" <> help "CATALOG/ENTRY, or ENTRY when only one catalog has it"))
              (progDesc "Show one entry in full.")
          )
        <> command
        "validate"
        ( info
            (Validate <$> strArgument (metavar "DIR" <> value "." <> showDefault <> help "Catalog directory"))
            (progDesc "Check a catalog against the catalog format.")
        )
    )

-- | Read one of a fixed set of values by name.
enumReader :: (Enum a, Bounded a) => (a -> String) -> ReadM a
enumReader name = eitherReader $ \s' ->
  case [x | x <- [minBound .. maxBound], name x == s'] of
    x : _ -> Right x
    [] -> Left ("expected one of: " <> unwords (map name [minBound .. maxBound]))

-- | The version @pantry --version@ prints.
versionString :: String
versionString = showVersion version
