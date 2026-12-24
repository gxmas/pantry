-- | Command-line interface: argument parsing and dispatch.
module Pantry.Cli
  ( main
  , parserInfo
  , versionString
  ) where

import Data.Version (showVersion)
import Options.Applicative
import Paths_pantry (version)

main :: IO ()
main = execParser parserInfo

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
