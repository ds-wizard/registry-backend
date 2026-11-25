module Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestJM where

import Data.Aeson

import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestDTO
import Shared.Util.Aeson

instance FromJSON KnowledgeModelEditorPrefillTestRequestDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON KnowledgeModelEditorPrefillTestRequestDTO where
  toJSON = genericToJSON jsonOptions
