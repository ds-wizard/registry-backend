module Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptSM where

import Data.Swagger

import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptJM ()
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Model.Project.Project
import Shared.Util.Swagger

instance ToSchema ProjectInvitationAcceptDTO where
  declareNamedSchema = toSwagger (ProjectInvitationAcceptDTO {projectUuid = project1.uuid})
