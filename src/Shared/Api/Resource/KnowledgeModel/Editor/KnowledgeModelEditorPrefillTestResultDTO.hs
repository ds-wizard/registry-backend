module Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultDTO where

import GHC.Generics

import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.ProjectReply

data KnowledgeModelEditorPrefillTestResultDTO = KnowledgeModelEditorPrefillTestResultDTO
  { output :: Maybe String
  , value :: Maybe ReplyValue
  , warnings :: [LocaleRecord]
  }
  deriving (Show, Eq, Generic)
