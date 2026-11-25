module Shared.Api.Resource.Project.Prefill.ProjectPrefillSM where

import Data.Swagger

import Shared.Api.Resource.Localization.LocaleRecordSM ()
import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillJM ()
import Shared.Api.Resource.Project.ProjectReplySM ()
import Shared.Database.Migration.Development.Project.Data.ProjectPrefills
import Shared.Util.Swagger

instance ToSchema ProjectPrefillDTO where
  declareNamedSchema = toSwagger projectPrefillDto

instance ToSchema ProjectPrefillChangeDTO where
  declareNamedSchema = toSwagger projectPrefillChange

instance ToSchema ProjectPrefillChangeKind

instance ToSchema ProjectPrefillFreshnessDTO where
  declareNamedSchema = toSwagger projectPrefillFreshness
