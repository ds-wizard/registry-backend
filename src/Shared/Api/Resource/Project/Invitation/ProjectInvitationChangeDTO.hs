module Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO where

import GHC.Generics

data ProjectInvitationChangeDTO = ProjectInvitationChangeDTO
  { email :: String
  , perms :: [String]
  }
  deriving (Show, Eq, Generic)
