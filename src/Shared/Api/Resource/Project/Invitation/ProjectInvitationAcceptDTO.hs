module Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptDTO where

import qualified Data.UUID as U
import GHC.Generics

data ProjectInvitationAcceptDTO = ProjectInvitationAcceptDTO
  { projectUuid :: U.UUID
  }
  deriving (Show, Eq, Generic)
