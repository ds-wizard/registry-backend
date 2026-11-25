module Shared.Api.Resource.Localization.LocaleRecordSM where

import Data.Swagger

import Shared.Api.Resource.Localization.LocaleRecordJM ()
import Shared.Database.Migration.Development.Project.Data.ProjectPrefills
import Shared.Model.Localization.LocaleRecord
import Shared.Util.Swagger

instance ToSchema LocaleRecord where
  declareNamedSchema = toSwagger projectPrefillWarning
