module Shared.Service.User.WizardUserMapper where

import qualified Data.Aeson as A
import Data.Char (toLower)
import qualified Data.Map.Strict as M
import Data.Time
import qualified Data.UUID as U

import Shared.Api.Resource.Mcp.User.McpUserInviteDTO
import Shared.Api.Resource.Tenant.TenantCreateDTO
import Shared.Api.Resource.User.UserChangeDTO
import Shared.Api.Resource.User.UserCreateDTO
import Shared.Api.Resource.User.UserDTO
import Shared.Api.Resource.User.UserDetailDTO
import Shared.Api.Resource.User.UserOpenIdIdentityDTO
import Shared.Model.User.OnlineUserInfo
import Shared.Model.User.User
import Shared.Model.User.UserGroupMembership
import Shared.Model.User.UserProfile
import Shared.Model.User.UserSimple
import Shared.Model.User.UserSuggestion
import Shared.Model.User.UserWithMembership
import Shared.Util.Gravatar (createGravatarHash)

toDTO :: User -> UserDTO
toDTO user =
  UserDTO
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , email = user.email
    , affiliation = user.affiliation
    , role = user.role
    , active = user.active
    , imageUrl = user.imageUrl
    , locale = user.locale
    , lastSeenNewsId = user.lastSeenNewsId
    , lastVisitedAt = user.lastVisitedAt
    , createdAt = user.createdAt
    , updatedAt = user.updatedAt
    , emailVerifiedAt = user.emailVerifiedAt
    , emailPending = user.emailPending
    }

toUserDetailDTO :: User -> [UserOpenIdIdentityDTO] -> UserDetailDTO
toUserDetailDTO user externalIdentities =
  UserDetailDTO
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , email = user.email
    , affiliation = user.affiliation
    , role = user.role
    , active = user.active
    , imageUrl = user.imageUrl
    , locale = user.locale
    , lastSeenNewsId = user.lastSeenNewsId
    , emailVerifiedAt = user.emailVerifiedAt
    , emailPending = user.emailPending
    , externalIdentities = externalIdentities
    , lastVisitedAt = user.lastVisitedAt
    , createdAt = user.createdAt
    , updatedAt = user.updatedAt
    }

toUserProfile :: UserDTO -> [U.UUID] -> M.Map U.UUID A.Value -> M.Map U.UUID RoleSimple -> UserProfile
toUserProfile user userGroupUuids pluginSettings workspaceRoles =
  UserProfile
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , email = user.email
    , affiliation = user.affiliation
    , imageUrl = user.imageUrl
    , organizationRole = user.role
    , workspaceRoles = workspaceRoles
    , lastSeenNewsId = user.lastSeenNewsId
    , userGroupUuids = userGroupUuids
    , pluginSettings = pluginSettings
    , emailVerifiedAt = user.emailVerifiedAt
    , emailPending = user.emailPending
    }

toSimple :: User -> UserSimple
toSimple user =
  UserSimple
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , email = user.email
    , imageUrl = user.imageUrl
    , affiliation = user.affiliation
    }

toWithMembership :: User -> UserGroupMembershipType -> UserWithMembership
toWithMembership user membershipType =
  UserWithMembership
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , email = user.email
    , imageUrl = user.imageUrl
    , affiliation = user.affiliation
    , membershipType = membershipType
    }

toSuggestion :: UserSimple -> UserSuggestion
toSuggestion user =
  UserSuggestion
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , gravatarHash = createGravatarHash user.email
    , imageUrl = user.imageUrl
    , affiliation = user.affiliation
    }

toSuggestion' :: UserDTO -> UserSuggestion
toSuggestion' user =
  UserSuggestion
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , gravatarHash = createGravatarHash user.email
    , imageUrl = user.imageUrl
    , affiliation = user.affiliation
    }

toOnlineUserInfo :: Maybe UserDTO -> Int -> Int -> [U.UUID] -> OnlineUserInfo
toOnlineUserInfo mUser avatarNumber colorNumber userGroupUuids =
  case mUser of
    Just user -> toLoggedOnlineUserInfo user colorNumber userGroupUuids
    Nothing -> toAnonymousOnlineUserInfo avatarNumber colorNumber

toLoggedOnlineUserInfo :: UserDTO -> Int -> [U.UUID] -> OnlineUserInfo
toLoggedOnlineUserInfo user colorNumber groupUuids =
  LoggedOnlineUserInfo
    { uuid = user.uuid
    , firstName = user.firstName
    , lastName = user.lastName
    , gravatarHash = createGravatarHash user.email
    , imageUrl = user.imageUrl
    , affiliation = user.affiliation
    , colorNumber = colorNumber
    , role = user.role
    , groupUuids = groupUuids
    }

toAnonymousOnlineUserInfo :: Int -> Int -> OnlineUserInfo
toAnonymousOnlineUserInfo avatarNumber colorNumber =
  AnonymousOnlineUserInfo
    { avatarNumber = avatarNumber
    , colorNumber = colorNumber
    }

fromUserCreateDTO :: UserCreateDTO -> U.UUID -> String -> U.UUID -> [String] -> String -> Maybe U.UUID -> U.UUID -> UTCTime -> Bool -> User
fromUserCreateDTO dto userUuid passwordHash roleUuid permissions roleName mLocale tenantUuid now shouldSendRegistrationEmail =
  let active = not shouldSendRegistrationEmail
   in User
        { uuid = userUuid
        , firstName = dto.firstName
        , lastName = dto.lastName
        , email = toLower <$> dto.email
        , passwordHash = passwordHash
        , affiliation = dto.affiliation
        , role = RoleSimple {uuid = roleUuid, name = roleName, permissions = permissions}
        , active = active
        , imageUrl = Nothing
        , locale = mLocale
        , machine = False
        , lastSeenNewsId = Nothing
        , tenantUuid = tenantUuid
        , lastVisitedAt = now
        , createdAt = now
        , updatedAt = now
        , emailVerifiedAt = if active then Just now else Nothing
        , emailPending = if active then Nothing else Just (toLower <$> dto.email)
        }

fromUserExternalDTO
  :: U.UUID
  -> String
  -> String
  -> String
  -> String
  -> U.UUID
  -> [String]
  -> String
  -> Bool
  -> Maybe String
  -> Maybe U.UUID
  -> U.UUID
  -> UTCTime
  -> User
fromUserExternalDTO userUuid firstName lastName email passwordHash roleUuid permissions roleName active mImageUrl mLocale tenantUuid now =
  User
    { uuid = userUuid
    , firstName = firstName
    , lastName = lastName
    , email = fmap toLower email
    , passwordHash = passwordHash
    , affiliation = Nothing
    , role = RoleSimple {uuid = roleUuid, name = roleName, permissions = permissions}
    , active = active
    , imageUrl = mImageUrl
    , locale = mLocale
    , machine = False
    , lastSeenNewsId = Nothing
    , tenantUuid = tenantUuid
    , lastVisitedAt = now
    , createdAt = now
    , updatedAt = now
    , emailVerifiedAt = if active then Just now else Nothing
    , emailPending = if active then Nothing else Just (fmap toLower email)
    }

toUserChangeDTO :: UserDTO -> UserChangeDTO
toUserChangeDTO user =
  UserChangeDTO
    { firstName = user.firstName
    , lastName = user.lastName
    , email = user.email
    , affiliation = user.affiliation
    , roleUuid = user.role.uuid
    , active = user.active
    }

fromUserChangeDTO :: UserChangeDTO -> User -> [String] -> String -> User
fromUserChangeDTO dto oldUser permissions roleName =
  User
    { uuid = oldUser.uuid
    , firstName = dto.firstName
    , lastName = dto.lastName
    , email = toLower <$> dto.email
    , passwordHash = oldUser.passwordHash
    , affiliation = dto.affiliation
    , role = RoleSimple {uuid = dto.roleUuid, name = roleName, permissions = permissions}
    , active = dto.active
    , imageUrl = oldUser.imageUrl
    , locale = oldUser.locale
    , machine = oldUser.machine
    , lastSeenNewsId = oldUser.lastSeenNewsId
    , tenantUuid = oldUser.tenantUuid
    , lastVisitedAt = oldUser.lastVisitedAt
    , createdAt = oldUser.createdAt
    , updatedAt = oldUser.updatedAt
    , emailVerifiedAt = oldUser.emailVerifiedAt
    , emailPending = oldUser.emailPending
    }

fromMcpUserInviteDTO :: McpUserInviteDTO -> String -> UserCreateDTO
fromMcpUserInviteDTO dto password =
  UserCreateDTO
    { firstName = dto.firstName
    , lastName = dto.lastName
    , email = dto.email
    , affiliation = dto.affiliation
    , roleUuid = dto.roleUuid
    , password = password
    , projectInvitationHash = Nothing
    }

fromTenantCreateToUserCreateDTO :: TenantCreateDTO -> U.UUID -> UserCreateDTO
fromTenantCreateToUserCreateDTO dto adminRoleUuid =
  UserCreateDTO
    { firstName = dto.firstName
    , lastName = dto.lastName
    , email = dto.email
    , affiliation = Nothing
    , roleUuid = Just adminRoleUuid
    , password = dto.password
    , projectInvitationHash = Nothing
    }
