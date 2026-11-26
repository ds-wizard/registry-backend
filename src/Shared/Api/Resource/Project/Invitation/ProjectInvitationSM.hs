module Shared.Api.Resource.Project.Invitation.ProjectInvitationSM where

import Data.Swagger

import Shared.Api.Resource.Project.Invitation.ProjectInvitationDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationJM ()
import Shared.Api.Resource.User.UserSuggestionSM ()
import Shared.Database.Migration.Development.Project.Data.ProjectInvitations
import Shared.Database.Migration.Development.User.Data.Users
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import Shared.Util.Swagger

instance ToSchema ProjectInvitationDTO where
  declareNamedSchema = toSwagger (toInvitationDTO project1Invitation (Just userAlbertSuggestion))
