module Shared.Api.Resource.Project.Event.ProjectEventChangeDTO where

import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.Project.ProjectReply
import Shared.Model.User.UserSuggestion

data ProjectEventChangeDTO
  = SetReplyEventChangeDTO' SetReplyEventChangeDTO
  | ClearReplyEventChangeDTO' ClearReplyEventChangeDTO
  | SetPhaseEventChangeDTO' SetPhaseEventChangeDTO
  | SetLabelsEventChangeDTO' SetLabelsEventChangeDTO
  | DeleteItemEventChangeDTO' DeleteItemEventChangeDTO
  | ResolveCommentThreadEventChangeDTO' ResolveCommentThreadEventChangeDTO
  | ReopenCommentThreadEventChangeDTO' ReopenCommentThreadEventChangeDTO
  | AssignCommentThreadEventChangeDTO' AssignCommentThreadEventChangeDTO
  | DeleteCommentThreadEventChangeDTO' DeleteCommentThreadEventChangeDTO
  | AddCommentEventChangeDTO' AddCommentEventChangeDTO
  | EditCommentEventChangeDTO' EditCommentEventChangeDTO
  | DeleteCommentEventChangeDTO' DeleteCommentEventChangeDTO
  deriving (Show, Eq, Generic)

data SetReplyEventChangeDTO = SetReplyEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , value :: ReplyValue
  , provenance :: Maybe ProjectEventProvenance
  }
  deriving (Show, Eq, Generic)

data ClearReplyEventChangeDTO = ClearReplyEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , provenance :: Maybe ProjectEventProvenance
  }
  deriving (Show, Eq, Generic)

data SetPhaseEventChangeDTO = SetPhaseEventChangeDTO
  { uuid :: U.UUID
  , phaseUuid :: Maybe U.UUID
  , provenance :: Maybe ProjectEventProvenance
  }
  deriving (Show, Eq, Generic)

data SetLabelsEventChangeDTO = SetLabelsEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , value :: [U.UUID]
  , provenance :: Maybe ProjectEventProvenance
  }
  deriving (Show, Eq, Generic)

data DeleteItemEventChangeDTO = DeleteItemEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , itemUuid :: U.UUID
  , itemTitle :: Maybe String
  , provenance :: Maybe ProjectEventProvenance
  }
  deriving (Show, Eq, Generic)

data ResolveCommentThreadEventChangeDTO = ResolveCommentThreadEventChangeDTO
  { uuid :: U.UUID
  , threadUuid :: U.UUID
  , path :: String
  , private :: Bool
  , commentCount :: Int
  }
  deriving (Show, Eq, Generic)

data ReopenCommentThreadEventChangeDTO = ReopenCommentThreadEventChangeDTO
  { uuid :: U.UUID
  , threadUuid :: U.UUID
  , path :: String
  , private :: Bool
  , commentCount :: Int
  }
  deriving (Show, Eq, Generic)

data AssignCommentThreadEventChangeDTO = AssignCommentThreadEventChangeDTO
  { uuid :: U.UUID
  , threadUuid :: U.UUID
  , path :: String
  , private :: Bool
  , assignedTo :: Maybe UserSuggestion
  }
  deriving (Show, Eq, Generic)

data DeleteCommentThreadEventChangeDTO = DeleteCommentThreadEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , private :: Bool
  }
  deriving (Show, Eq, Generic)

data AddCommentEventChangeDTO = AddCommentEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentUuid :: U.UUID
  , text :: String
  , private :: Bool
  , newThread :: Bool
  }
  deriving (Show, Eq, Generic)

data EditCommentEventChangeDTO = EditCommentEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentUuid :: U.UUID
  , text :: String
  , private :: Bool
  }
  deriving (Show, Eq, Generic)

data DeleteCommentEventChangeDTO = DeleteCommentEventChangeDTO
  { uuid :: U.UUID
  , path :: String
  , threadUuid :: U.UUID
  , commentUuid :: U.UUID
  , private :: Bool
  }
  deriving (Show, Eq, Generic)
