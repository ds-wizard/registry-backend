module Shared.Model.Project.Prefill.PrefillTarget where

import Data.Aeson
import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.ProjectReply

data PrefillOutcome
  = PrefillEmpty
  | PrefillValue ReplyValue [LocaleRecord]
  | PrefillItems [Value]
  | PrefillFailure [LocaleRecord]
  deriving (Show, Eq, Generic)

data PrefillTarget = PrefillTarget
  { path :: String
  , question :: Question
  , outcome :: PrefillOutcome
  , items :: [PrefillItem]
  , itemsDropped :: Bool
  }
  deriving (Show, Eq, Generic)

data PrefillItem = PrefillItem
  { uuid :: U.UUID
  , targets :: [PrefillTarget]
  }
  deriving (Show, Eq, Generic)
