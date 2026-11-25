module Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestDTO where

import Data.Aeson
import qualified Data.UUID as U
import GHC.Generics

data KnowledgeModelEditorPrefillTestRequestDTO = KnowledgeModelEditorPrefillTestRequestDTO
  { questionUuid :: U.UUID
  , template :: String
  , item :: Value
  }
  deriving (Show, Eq, Generic)
