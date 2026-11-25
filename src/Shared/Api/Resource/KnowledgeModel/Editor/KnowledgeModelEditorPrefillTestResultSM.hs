module Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultSM where

import Data.Swagger

import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultJM ()
import Shared.Api.Resource.Localization.LocaleRecordSM ()
import Shared.Api.Resource.Project.ProjectReplySM ()
import Shared.Database.Migration.Development.KnowledgeModel.Data.Editor.KnowledgeModelEditorPrefills
import Shared.Util.Swagger

instance ToSchema KnowledgeModelEditorPrefillTestResultDTO where
  declareNamedSchema = toSwagger amsterdamPrefillTestResult
