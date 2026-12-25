-- | The browse page for a catalog: @pantry site@. See docs/cli.md.
module Pantry.Site
  ( SiteOptions (..)
  , defaultSiteOptions
  , renderSite
  , buildSite
  ) where

import Data.Text (Text)
import Pantry.Catalog (Catalog)
import Pantry.Diagnostic (Diagnostic)

-- | The options of @pantry site@, other than the directories.
data SiteOptions = SiteOptions
  { siteRepoUrl :: Maybe Text
  -- ^ @--repo-url@.
  , siteRef :: Text
  -- ^ @--ref@.
  }
  deriving stock (Eq, Show)

-- | No repository URL, and ref @main@.
defaultSiteOptions :: SiteOptions
defaultSiteOptions = SiteOptions Nothing "main"

-- | The whole @index.html@ for a valid catalog. The name is the one the
-- page shows and uses in install commands: the catalog's @name@, or the
-- directory's name when it sets none.
renderSite :: SiteOptions -> Text -> Catalog -> Text
renderSite = error "Pantry.Site.renderSite: not implemented yet"

-- | Check the catalog in the first directory and write @index.html@ into
-- the second, creating it when missing. 'Left' holds the catalog's
-- problems, and nothing is written. 'Right' holds the path written.
buildSite :: SiteOptions -> FilePath -> FilePath -> IO (Either [Diagnostic] FilePath)
buildSite = error "Pantry.Site.buildSite: not implemented yet"
