module Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoDTO where

import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.Project.Invitation.ProjectInvitationState

data ProjectInvitationInfoDTO = ProjectInvitationInfoDTO
  { projectUuid :: U.UUID
  , projectName :: String
  , inviter :: Maybe ProjectInvitationInviterDTO
  , maskedEmail :: String
  , perms :: [String]
  , state :: ProjectInvitationState
  }
  deriving (Show, Eq, Generic)

data ProjectInvitationInviterDTO = ProjectInvitationInviterDTO
  { firstName :: String
  , lastName :: String
  }
  deriving (Show, Eq, Generic)
