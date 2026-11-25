module Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO where

import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.ProjectReply

data ProjectPrefillDTO = ProjectPrefillDTO
  { changes :: [ProjectPrefillChangeDTO]
  , freshness :: [ProjectPrefillFreshnessDTO]
  }
  deriving (Show, Eq, Generic)

data ProjectPrefillChangeDTO = ProjectPrefillChangeDTO
  { path :: String
  , kind :: ProjectPrefillChangeKind
  , current :: Maybe ReplyValue
  , value :: Maybe ReplyValue
  , group :: Maybe U.UUID
  , warnings :: [LocaleRecord]
  }
  deriving (Show, Eq, Generic)

data ProjectPrefillChangeKind
  = FillPrefillChangeKind
  | OverwritePrefillChangeKind
  | AddItemPrefillChangeKind
  | LockedPrefillChangeKind
  | ClearReferencePrefillChangeKind
  | WarningPrefillChangeKind
  deriving (Show, Eq, Generic)

data ProjectPrefillFreshnessDTO = ProjectPrefillFreshnessDTO
  { path :: String
  , current :: Maybe ReplyValue
  }
  deriving (Show, Eq, Generic)
