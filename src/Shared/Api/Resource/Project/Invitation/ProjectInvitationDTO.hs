module Shared.Api.Resource.Project.Invitation.ProjectInvitationDTO where

import Data.Time
import qualified Data.UUID as U
import GHC.Generics

import Shared.Model.User.UserSuggestion

data ProjectInvitationDTO = ProjectInvitationDTO
  { uuid :: U.UUID
  , email :: String
  , perms :: [String]
  , expiresAt :: UTCTime
  , invitedBy :: Maybe UserSuggestion
  }
  deriving (Show, Eq, Generic)
