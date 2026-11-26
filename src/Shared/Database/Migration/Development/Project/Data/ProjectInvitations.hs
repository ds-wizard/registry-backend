module Shared.Database.Migration.Development.Project.Data.ProjectInvitations where

import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO
import Shared.Database.Migration.Development.Project.Data.Projects
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Model.Project.Acl.ProjectPerm
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Project
import Shared.Model.User.User
import Shared.Util.Date
import Shared.Util.Uuid

project1Invitation :: ProjectInvitation
project1Invitation =
  ProjectInvitation
    { uuid = u' "4a1c9e2b-7d3f-4e8a-b6c5-0f2d8e9a1b3c"
    , projectUuid = project1.uuid
    , email = "jane.doe@example.com"
    , perms = editorPermissions
    , hash = "Nq4sYk2LwR8vXc1mZb7tHd3pFg9jAe5u"
    , invitedBy = Just userAlbert.uuid
    , expiresAt = dt' 2030 1 15
    , createdAt = dt' 2030 1 1
    , updatedAt = dt' 2030 1 1
    , tenantUuid = project1.tenantUuid
    }

project2Invitation :: ProjectInvitation
project2Invitation =
  project1Invitation
    { uuid = u' "3c5e7a9b-2d4f-4a6c-8e1b-5f7a9c2e4d6b"
    , projectUuid = project2.uuid
    , tenantUuid = project2.tenantUuid
    , hash = "Hk3pRw7Zm1QsXv9Ln5Bt2Cy8Dj4Fg6Ea"
    }

project1InvitationChange :: ProjectInvitationChangeDTO
project1InvitationChange = ProjectInvitationChangeDTO {email = project1Invitation.email, perms = project1Invitation.perms}
