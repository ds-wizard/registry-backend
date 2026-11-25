module Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultJM where

import Data.Aeson

import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultDTO
import Shared.Api.Resource.Localization.LocaleRecordJM ()
import Shared.Api.Resource.Project.ProjectReplyJM ()
import Shared.Util.Aeson

instance FromJSON KnowledgeModelEditorPrefillTestResultDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON KnowledgeModelEditorPrefillTestResultDTO where
  toJSON = genericToJSON jsonOptions
