module Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeSM where

import Data.Swagger

import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeJM ()
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Util.Swagger

instance ToSchema ProjectInvitationChangeDTO where
  declareNamedSchema = toSwagger project1InvitationChange
