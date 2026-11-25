module Shared.Model.Project.Event.ProjectEvent where

import Data.Time
import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.Project.ProjectReply

data ProjectEvent
  = SetReplyEvent' SetReplyEvent
  | ClearReplyEvent' ClearReplyEvent
  | SetPhaseEvent' SetPhaseEvent
  | SetLabelsEvent' SetLabelsEvent
  | DeleteItemEvent' DeleteItemEvent
  deriving (Show, Eq, Generic)

data SetReplyEvent = SetReplyEvent
  { uuid :: U.UUID
  , path :: String
  , value :: ReplyValue
  , provenance :: Maybe ProjectEventProvenance
  , projectUuid :: U.UUID
  , tenantUuid :: U.UUID
  , createdBy :: Maybe U.UUID
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetReplyEvent where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.value == b.value
      && a.provenance == b.provenance
      && a.projectUuid == b.projectUuid
      && a.tenantUuid == b.tenantUuid
      && a.createdBy == b.createdBy

data ClearReplyEvent = ClearReplyEvent
  { uuid :: U.UUID
  , path :: String
  , provenance :: Maybe ProjectEventProvenance
  , projectUuid :: U.UUID
  , tenantUuid :: U.UUID
  , createdBy :: Maybe U.UUID
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq ClearReplyEvent where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.provenance == b.provenance
      && a.projectUuid == b.projectUuid
      && a.tenantUuid == b.tenantUuid
      && a.createdBy == b.createdBy

data SetPhaseEvent = SetPhaseEvent
  { uuid :: U.UUID
  , phaseUuid :: Maybe U.UUID
  , provenance :: Maybe ProjectEventProvenance
  , projectUuid :: U.UUID
  , tenantUuid :: U.UUID
  , createdBy :: Maybe U.UUID
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetPhaseEvent where
  a == b =
    a.uuid == b.uuid
      && a.phaseUuid == b.phaseUuid
      && a.provenance == b.provenance
      && a.projectUuid == b.projectUuid
      && a.tenantUuid == b.tenantUuid
      && a.createdBy == b.createdBy

data SetLabelsEvent = SetLabelsEvent
  { uuid :: U.UUID
  , path :: String
  , value :: [U.UUID]
  , provenance :: Maybe ProjectEventProvenance
  , projectUuid :: U.UUID
  , tenantUuid :: U.UUID
  , createdBy :: Maybe U.UUID
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetLabelsEvent where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.value == b.value
      && a.provenance == b.provenance
      && a.projectUuid == b.projectUuid
      && a.tenantUuid == b.tenantUuid
      && a.createdBy == b.createdBy

data DeleteItemEvent = DeleteItemEvent
  { uuid :: U.UUID
  , path :: String
  , itemUuid :: U.UUID
  , itemTitle :: Maybe String
  , provenance :: Maybe ProjectEventProvenance
  , projectUuid :: U.UUID
  , tenantUuid :: U.UUID
  , createdBy :: Maybe U.UUID
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq DeleteItemEvent where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.itemUuid == b.itemUuid
      && a.itemTitle == b.itemTitle
      && a.provenance == b.provenance
      && a.projectUuid == b.projectUuid
      && a.tenantUuid == b.tenantUuid
      && a.createdBy == b.createdBy
