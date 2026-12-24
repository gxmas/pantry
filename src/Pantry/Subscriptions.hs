-- | The subscriptions file: which catalogs the user follows, and where
-- each one lives. See docs/subscriptions.md.
module Pantry.Subscriptions
  ( Subscription (..)
  , Location (..)
  , defaultSubscriptions
  , readSubscriptions
  , subscriptionsFile
  ) where

import Data.Text (Text)
import Pantry.Diagnostic (Diagnostic)

-- | One catalog the user follows.
data Subscription = Subscription
  { subscriptionName :: Text
  , subscriptionLocation :: Location
  }
  deriving stock (Eq, Show)

-- | Where a catalog lives.
data Location
  = -- | A git repository, and the branch or tag to follow. 'Nothing'
    -- follows the repository's default branch.
    GitUrl Text (Maybe Text)
  | -- | A catalog directory on this machine, read in place. Always an
    -- absolute path: a leading @~/@ in the file is expanded.
    LocalPath FilePath
  deriving stock (Eq, Show)

-- | What the file holds on first run: the official catalog, following
-- @main@.
defaultSubscriptions :: [Subscription]
defaultSubscriptions =
  [Subscription "official" (GitUrl "https://github.com/gxmas/pantry-catalog" (Just "main"))]

-- | Read the subscriptions file at this path, sorted by name. When the
-- file doesn't exist, writes the default file there, creating missing
-- directories, and returns 'defaultSubscriptions'. Returns every problem
-- found when the file is invalid.
readSubscriptions :: FilePath -> IO (Either [Diagnostic] [Subscription])
readSubscriptions = error "Pantry.Subscriptions.readSubscriptions: not implemented yet"

-- | @$XDG_CONFIG_HOME/pantry/catalogs.yaml@, or the XDG default when the
-- variable isn't set.
subscriptionsFile :: IO FilePath
subscriptionsFile = error "Pantry.Subscriptions.subscriptionsFile: not implemented yet"
