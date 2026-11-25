module Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestSM where

import Data.Swagger

import Shared.Api.Resource.Common.AesonSM ()
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestJM ()
import Shared.Database.Migration.Development.KnowledgeModel.Data.Editor.KnowledgeModelEditorPrefills
import Shared.Util.Swagger

instance ToSchema KnowledgeModelEditorPrefillTestRequestDTO where
  declareNamedSchema = toSwagger amsterdamPrefillTest
