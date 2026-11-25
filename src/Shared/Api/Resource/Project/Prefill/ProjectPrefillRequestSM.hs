module Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestSM where

import Data.Swagger

import Shared.Api.Resource.Common.AesonSM ()
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestJM ()
import Shared.Database.Migration.Development.Project.Data.ProjectPrefills
import Shared.Util.Swagger

instance ToSchema ProjectPrefillRequestDTO where
  declareNamedSchema = toSwaggerWithType "mode" projectPrefillSingleRequest

instance ToSchema ProjectPrefillItemDTO where
  declareNamedSchema = toSwagger projectPrefillItem
