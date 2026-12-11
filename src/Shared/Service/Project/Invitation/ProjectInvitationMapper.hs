module Shared.Service.Project.Invitation.ProjectInvitationMapper where

import qualified Data.List as L
import Data.Time
import qualified Data.UUID as U

import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoDTO
import Shared.Model.Project.Acl.ProjectPerm
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Invitation.ProjectInvitationState
import Shared.Model.Project.Project
import Shared.Model.User.User
import Shared.Model.User.UserSuggestion

toInvitationDTO :: ProjectInvitation -> Maybe UserSuggestion -> ProjectInvitationDTO
toInvitationDTO invitation invitedBy =
  ProjectInvitationDTO
    { uuid = invitation.uuid
    , email = invitation.email
    , perms = invitation.perms
    , expiresAt = invitation.expiresAt
    , invitedBy = invitedBy
    }

toInfoDTO :: Project -> ProjectInvitation -> Maybe User -> ProjectInvitationState -> ProjectInvitationInfoDTO
toInfoDTO project invitation mInviter state =
  ProjectInvitationInfoDTO
    { projectUuid = project.uuid
    , projectName = project.name
    , inviter = fmap toInviterDTO mInviter
    , maskedEmail = maskEmail invitation.email
    , perms = invitation.perms
    , state = state
    }

toInviterDTO :: User -> ProjectInvitationInviterDTO
toInviterDTO user = ProjectInvitationInviterDTO {firstName = user.firstName, lastName = user.lastName}

toInvitationAcceptDTO :: ProjectInvitation -> ProjectInvitationAcceptDTO
toInvitationAcceptDTO invitation = ProjectInvitationAcceptDTO {projectUuid = invitation.projectUuid}

toInvitedPerm :: U.UUID -> ProjectInvitation -> ProjectPerm
toInvitedPerm userUuid invitation =
  ProjectPerm
    { projectUuid = invitation.projectUuid
    , memberType = UserProjectPermType
    , memberUuid = userUuid
    , perms = invitation.perms
    , tenantUuid = invitation.tenantUuid
    }

fromInvitationChangeDTO :: Project -> ProjectInvitationChangeDTO -> U.UUID -> String -> U.UUID -> UTCTime -> UTCTime -> ProjectInvitation
fromInvitationChangeDTO project dto uuid hash invitedBy expiresAt now =
  ProjectInvitation
    { uuid = uuid
    , projectUuid = project.uuid
    , email = dto.email
    , perms = dto.perms
    , hash = hash
    , invitedBy = Just invitedBy
    , expiresAt = expiresAt
    , createdAt = now
    , updatedAt = now
    , tenantUuid = project.tenantUuid
    }

maskEmail :: String -> String
maskEmail email =
  case break (== '@') email of
    (firstChar : _, domain) -> firstChar : "***" ++ domain
    _ -> email

roleName :: [String] -> String
roleName perms =
  maybe "Viewer" fst (L.find ((== L.sort perms) . L.sort . snd) projectRoles)

projectRoles :: [(String, [String])]
projectRoles =
  [ ("Owner", ownerPermissions)
  , ("Editor", editorPermissions)
  , ("Commenter", commentatorPermissions)
  , ("Viewer", viewerPermissions)
  ]
