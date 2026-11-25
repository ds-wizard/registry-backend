module Shared.Model.Project.Event.ProjectEventList where

import Data.Time
import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.Project.ProjectReply
import Shared.Model.User.UserSuggestion

data ProjectEventList
  = SetReplyEventList' SetReplyEventList
  | ClearReplyEventList' ClearReplyEventList
  | SetPhaseEventList' SetPhaseEventList
  | SetLabelsEventList' SetLabelsEventList
  | DeleteItemEventList' DeleteItemEventList
  deriving (Show, Eq, Generic)

data SetReplyEventList = SetReplyEventList
  { uuid :: U.UUID
  , path :: String
  , value :: ReplyValue
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetReplyEventList where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.value == b.value
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data ClearReplyEventList = ClearReplyEventList
  { uuid :: U.UUID
  , path :: String
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq ClearReplyEventList where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data SetPhaseEventList = SetPhaseEventList
  { uuid :: U.UUID
  , phaseUuid :: Maybe U.UUID
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetPhaseEventList where
  a == b =
    a.uuid == b.uuid
      && a.phaseUuid == b.phaseUuid
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data SetLabelsEventList = SetLabelsEventList
  { uuid :: U.UUID
  , path :: String
  , value :: [U.UUID]
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetLabelsEventList where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.value == b.value
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data DeleteItemEventList = DeleteItemEventList
  { uuid :: U.UUID
  , path :: String
  , itemUuid :: U.UUID
  , itemTitle :: Maybe String
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq DeleteItemEventList where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.itemUuid == b.itemUuid
      && a.itemTitle == b.itemTitle
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy
