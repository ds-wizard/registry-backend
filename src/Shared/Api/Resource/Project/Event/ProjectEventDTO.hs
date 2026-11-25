module Shared.Api.Resource.Project.Event.ProjectEventDTO where

import Data.Time
import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.Project.ProjectReply
import Shared.Model.User.UserSuggestion

data ProjectEventDTO
  = SetReplyEventDTO' SetReplyEventDTO
  | ClearReplyEventDTO' ClearReplyEventDTO
  | SetPhaseEventDTO' SetPhaseEventDTO
  | SetLabelsEventDTO' SetLabelsEventDTO
  | DeleteItemEventDTO' DeleteItemEventDTO
  | ResolveCommentThreadEventDTO' ResolveCommentThreadEventDTO
  | ReopenCommentThreadEventDTO' ReopenCommentThreadEventDTO
  | AssignCommentThreadEventDTO' AssignCommentThreadEventDTO
  | DeleteCommentThreadEventDTO' DeleteCommentThreadEventDTO
  | AddCommentEventDTO' AddCommentEventDTO
  | EditCommentEventDTO' EditCommentEventDTO
  | DeleteCommentEventDTO' DeleteCommentEventDTO
  deriving (Show, Eq, Generic)

data SetReplyEventDTO = SetReplyEventDTO
  { uuid :: U.UUID
  , path :: String
  , value :: ReplyValue
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetReplyEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.value == b.value
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data ClearReplyEventDTO = ClearReplyEventDTO
  { uuid :: U.UUID
  , path :: String
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq ClearReplyEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data SetPhaseEventDTO = SetPhaseEventDTO
  { uuid :: U.UUID
  , phaseUuid :: Maybe U.UUID
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetPhaseEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.phaseUuid == b.phaseUuid
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data SetLabelsEventDTO = SetLabelsEventDTO
  { uuid :: U.UUID
  , path :: String
  , value :: [U.UUID]
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq SetLabelsEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.value == b.value
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data DeleteItemEventDTO = DeleteItemEventDTO
  { uuid :: U.UUID
  , path :: String
  , itemUuid :: U.UUID
  , itemTitle :: Maybe String
  , provenance :: Maybe ProjectEventProvenance
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq DeleteItemEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.itemUuid == b.itemUuid
      && a.itemTitle == b.itemTitle
      && a.provenance == b.provenance
      && a.createdBy == b.createdBy

data ResolveCommentThreadEventDTO = ResolveCommentThreadEventDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentCount :: Int
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq ResolveCommentThreadEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.threadUuid == b.threadUuid
      && a.createdBy == b.createdBy

data ReopenCommentThreadEventDTO = ReopenCommentThreadEventDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentCount :: Int
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq ReopenCommentThreadEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.threadUuid == b.threadUuid
      && a.createdBy == b.createdBy

data AssignCommentThreadEventDTO = AssignCommentThreadEventDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , private :: Bool
  , assignedTo :: Maybe UserSuggestion
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq AssignCommentThreadEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.threadUuid == b.threadUuid
      && a.createdBy == b.createdBy

data DeleteCommentThreadEventDTO = DeleteCommentThreadEventDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq DeleteCommentThreadEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.threadUuid == b.threadUuid
      && a.createdBy == b.createdBy

data AddCommentEventDTO = AddCommentEventDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentUuid :: U.UUID
  , text :: String
  , private :: Bool
  , newThread :: Bool
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq AddCommentEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.threadUuid == b.threadUuid
      && a.commentUuid == b.commentUuid
      && a.text == b.text
      && a.createdBy == b.createdBy

data EditCommentEventDTO = EditCommentEventDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentUuid :: U.UUID
  , text :: String
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq EditCommentEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.threadUuid == b.threadUuid
      && a.commentUuid == b.commentUuid
      && a.text == b.text
      && a.createdBy == b.createdBy

data DeleteCommentEventDTO = DeleteCommentEventDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentUuid :: U.UUID
  , createdBy :: Maybe UserSuggestion
  , createdAt :: UTCTime
  }
  deriving (Show, Generic)

instance Eq DeleteCommentEventDTO where
  a == b =
    a.uuid == b.uuid
      && a.path == b.path
      && a.threadUuid == b.threadUuid
      && a.commentUuid == b.commentUuid
      && a.createdBy == b.createdBy
