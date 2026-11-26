module Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoSM where

import Data.Swagger

import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoJM ()
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Model.Project.Invitation.ProjectInvitationState
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import Shared.Util.Swagger

instance ToSchema ProjectInvitationInfoDTO where
  declareNamedSchema = toSwagger (toInfoDTO project1 project1Invitation (Just userAlbert) ValidProjectInvitationState)

instance ToSchema ProjectInvitationInviterDTO where
  declareNamedSchema = toSwagger (toInviterDTO userAlbert)

instance ToSchema ProjectInvitationState
