module Shared.Service.User.UserService where

import Control.Monad (unless, void, when)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (asks, liftIO)
import Data.Maybe (fromMaybe)
import qualified Data.UUID as U

import Shared.Api.Resource.Auth.AuthConsentDTO
import Shared.Api.Resource.User.UserChangeDTO
import Shared.Api.Resource.User.UserCreateDTO
import Shared.Api.Resource.User.UserDTO
import Shared.Api.Resource.User.UserDetailDTO
import Shared.Api.Resource.User.UserPasswordDTO
import Shared.Api.Resource.UserEmailLink.UserEmailLinkDTO
import Shared.Api.Resource.UserToken.UserTokenDTO
import Shared.Constant.User
import Shared.Database.DAO.Settings.SettingsAuthenticationDAO
import Shared.Database.DAO.Settings.SettingsRolesDAO
import Shared.Database.DAO.User.RoleDAO
import Shared.Database.DAO.User.UserDAO
import Shared.Database.DAO.User.UserOpenIdIdentityDAO
import Shared.Database.DAO.UserEmailLink.UserEmailLinkDAO
import Shared.Database.DAO.WizardCommon
import Shared.Database.Mapping.UserEmailLink.UserEmailLinkType ()
import Shared.Localization.Messages.WizardInternal
import Shared.Model.Common.Page
import Shared.Model.Common.Pageable
import Shared.Model.Common.Sort
import Shared.Model.Config.WizardServerConfig
import Shared.Model.Context.AclContext
import Shared.Model.Context.RequestContextHelpers
import Shared.Model.Context.WizardRequestContext
import Shared.Model.Error.Error
import Shared.Model.OpenId.OpenIdClient
import Shared.Model.Settings.Settings
import Shared.Model.User.Role
import Shared.Model.User.UserSubmissionPropEM ()
import Shared.Model.User.UserSuggestion
import Shared.Model.UserEmailLink.UserEmailLink
import Shared.Model.UserEmailLink.UserEmailLinkType
import Shared.Service.Common
import Shared.Service.Locale.LocaleService (determineLocale)
import Shared.Service.Mail.Mailer
import Shared.Service.Project.Invitation.ProjectInvitationService
import Shared.Service.Settings.SettingsService
import Shared.Service.Tenant.Limit.WizardLimitService
import Shared.Service.Tenant.TenantHelper
import Shared.Service.User.RoleAcl
import Shared.Service.User.UserAuditLog
import Shared.Service.User.UserNotification
import qualified Shared.Service.User.UserOpenIdIdentityMapper as UserOpenIdIdentityMapper
import Shared.Service.User.UserValidation
import Shared.Service.User.WizardUserMapper
import Shared.Service.UserEmailLink.WizardUserEmailLinkService
import Shared.Service.UserToken.Login.LoginService
import Shared.Service.Workspace.WorkspaceMembershipService
import Shared.Util.Date (getCurrentTimeInMicroseconds)
import Shared.Util.Password
import Shared.Util.String
import Shared.Util.Uuid

getUsersPage :: WizardRequestContextC s m => Maybe String -> Maybe String -> Pageable -> [Sort] -> m (Page UserDTO)
getUsersPage mQuery mRole pageable sort = do
  checkPermission _USERS_MANAGE_ROLE_PERMISSION
  userPage <- findUsersPage mQuery mRole pageable sort
  return . fmap toDTO $ userPage

getUserSuggestionsPage :: WizardRequestContextC s m => Maybe String -> Maybe [String] -> Maybe [String] -> Pageable -> [Sort] -> m (Page UserSuggestion)
getUserSuggestionsPage = findUserSuggestionsPage

registerOrCreateUserByAdmin :: WizardRequestContextC s m => UserCreateDTO -> Maybe String -> m UserDTO
registerOrCreateUserByAdmin reqDto mAcceptLanguage =
  runInTransaction $ do
    isAdmin <- isCurrentUserAdmin
    if isAdmin
      then createUserByAdmin reqDto
      else registerUser reqDto mAcceptLanguage

createUserByAdmin :: WizardRequestContextC s m => UserCreateDTO -> m UserDTO
createUserByAdmin reqDto =
  runInTransaction $ do
    checkPermission _USERS_MANAGE_ROLE_PERMISSION
    checkIfAdminIsDisabled
    uUuid <- liftIO generateUuid
    tenantUuid <- asks (.tenantUuid')
    clientUrl <- getClientUrl
    user <- createUserByAdminWithUuid reqDto uUuid tenantUuid clientUrl False
    al_createUserByAdmin user
    return user

createUserByAdminWithUuid :: WizardRequestContextC s m => UserCreateDTO -> U.UUID -> U.UUID -> String -> Bool -> m UserDTO
createUserByAdminWithUuid reqDto uUuid tenantUuid clientUrl shouldSendRegistrationEmail =
  runInTransaction $ do
    uPasswordHash <- generatePasswordHash reqDto.password
    settingsRoles <- getCurrentSettings findSettingsRoles
    let role = fromMaybe settingsRoles.defaultRoleUuid reqDto.roleUuid
    uRole <- getRoleForUserInTenant tenantUuid role
    createUser reqDto uUuid uPasswordHash role uRole.permissions uRole.name Nothing tenantUuid clientUrl shouldSendRegistrationEmail

registerUser :: WizardRequestContextC s m => UserCreateDTO -> Maybe String -> m UserDTO
registerUser reqDto mAcceptLanguage =
  runInTransaction $ do
    checkIfAdminIsDisabled
    checkIfRegistrationIsEnabled
    mInvitation <- checkProjectInvitationHashForRegistration reqDto.projectInvitationHash
    let shouldSendRegistrationEmail = not (isProjectInvitationEmail reqDto.email mInvitation)
    uUuid <- liftIO generateUuid
    uPasswordHash <- generatePasswordHash reqDto.password
    settingsRoles <- getCurrentSettings findSettingsRoles
    let role = settingsRoles.defaultRoleUuid
    uRole <- getRoleForUser role
    clientUrl <- getClientUrl
    tenantUuid <- asks (.tenantUuid')
    mLocale <- determineLocale mAcceptLanguage
    mExistingUser <- findUserByEmailAndTenantUuid' (toLower reqDto.email) tenantUuid
    case mExistingUser of
      Just _ -> do
        now <- liftIO getCurrentTimeInMicroseconds
        let fakeUser = fromUserCreateDTO reqDto uUuid uPasswordHash role uRole.permissions uRole.name mLocale tenantUuid now shouldSendRegistrationEmail
        return $ toDTO fakeUser
      Nothing -> do
        userDto <- createUser reqDto uUuid uPasswordHash role uRole.permissions uRole.name mLocale tenantUuid clientUrl shouldSendRegistrationEmail
        user <- findUserByUuid uUuid
        applyProjectInvitationOnRegistration user mInvitation
        return userDto

createUser :: WizardRequestContextC s m => UserCreateDTO -> U.UUID -> String -> U.UUID -> [String] -> String -> Maybe U.UUID -> U.UUID -> String -> Bool -> m UserDTO
createUser reqDto uUuid uPasswordHash role uPermissions uRoleName mLocale tenantUuid clientUrl shouldSendRegistrationEmail =
  runInTransaction $ do
    checkUserLimitForTenant tenantUuid
    checkActiveUserLimitForTenant tenantUuid
    validateUserEmailUniqueness reqDto.email tenantUuid
    now <- liftIO getCurrentTimeInMicroseconds
    let user = fromUserCreateDTO reqDto uUuid uPasswordHash role uPermissions uRoleName mLocale tenantUuid now shouldSendRegistrationEmail
    insertUser user
    addUserToSingleWorkspace tenantUuid uUuid now
    userEmailLink <- createUserEmailLink uUuid RegistrationUserEmailLinkType tenantUuid
    when
      shouldSendRegistrationEmail
      ( catchError
          (sendRegistrationConfirmationMail user userEmailLink.hash clientUrl)
          (\errMessage -> throwError $ GeneralServerError _ERROR_SERVICE_USER__ACTIVATION_EMAIL_NOT_SENT)
      )
    return $ toDTO user

createUserFromOpenIdLogin
  :: WizardRequestContextC s m
  => OpenIdClient
  -> String
  -> String
  -> String
  -> String
  -> Maybe String
  -> Maybe U.UUID
  -> Bool
  -> Maybe String
  -> m User
createUserFromOpenIdLogin openIdClient externalId firstName lastName email mImageUrl mUserUuid active mAcceptLanguage =
  runInTransaction $ do
    checkUserLimit
    checkActiveUserLimit
    now <- liftIO getCurrentTimeInMicroseconds
    tenantUuid <- asks (.tenantUuid')
    uUuid <-
      case mUserUuid of
        Just userUuid -> return userUuid
        Nothing -> liftIO generateUuid
    settingsRoles <- getCurrentSettings findSettingsRoles
    let role = settingsRoles.defaultRoleUuid
    uRole <- getRoleForUser role
    mLocale <- determineLocale mAcceptLanguage
    let user =
          fromUserExternalDTO
            uUuid
            firstName
            lastName
            email
            noPasswordHash
            role
            uRole.permissions
            uRole.name
            active
            mImageUrl
            mLocale
            tenantUuid
            now
    insertUser user
    addUserToSingleWorkspace tenantUuid uUuid now
    when active (claimProjectInvitationsByEmail user)
    identityUuid <- liftIO generateUuid
    let identity = UserOpenIdIdentityMapper.fromCreate identityUuid externalId Nothing user.uuid openIdClient.uuid openIdClient.tenantUuid now
    _ <- insertUserOpenIdIdentity identity
    return user

getUserById :: WizardRequestContextC s m => U.UUID -> m UserDTO
getUserById userUuid = do
  user <- findUserByUuid userUuid
  return $ toDTO user

getUserDetailById :: WizardRequestContextC s m => U.UUID -> m UserDTO
getUserDetailById userUuid = do
  checkPermission _USERS_MANAGE_ROLE_PERMISSION
  getUserById userUuid

getUserDetailWithIdentitiesById :: WizardRequestContextC s m => U.UUID -> m UserDetailDTO
getUserDetailWithIdentitiesById userUuid = do
  checkPermission _USERS_MANAGE_ROLE_PERMISSION
  user <- findUserByUuid userUuid
  identities <- findUserOpenIdIdentityListsByUserUuid userUuid
  return $ toUserDetailDTO user (fmap UserOpenIdIdentityMapper.toDTO identities)

modifyUser :: WizardRequestContextC s m => U.UUID -> UserChangeDTO -> m UserDTO
modifyUser userUuid reqDto =
  runInTransaction $ do
    checkPermission _USERS_MANAGE_ROLE_PERMISSION
    user <- findUserByUuid userUuid
    when (reqDto.active && not user.active) checkActiveUserLimit
    validateUserChangedEmailUniqueness reqDto.email user.email
    (newPermissions, newRoleName) <-
      if reqDto.roleUuid /= user.role.uuid
        then do
          newRole <- getRoleForUser reqDto.roleUuid
          return (newRole.permissions, newRole.name)
        else return (user.role.permissions, user.role.name)
    updatedUser <- updateUserTimestamp $ fromUserChangeDTO reqDto user newPermissions newRoleName
    updateUserByUuid updatedUser
    notifyTenantRoleChanged user.role updatedUser
    return . toDTO $ updatedUser

changeUserPasswordByAdminOrHash :: WizardRequestContextC s m => U.UUID -> UserPasswordDTO -> Maybe String -> m ()
changeUserPasswordByAdminOrHash userUuid reqDto mHash =
  runInTransaction $ do
    isAdmin <- isCurrentUserAdmin
    if isAdmin
      then changeUserPasswordByAdmin userUuid reqDto
      else do
        let hash = fromMaybe (U.toString U.nil) mHash
        changeUserPasswordByHash userUuid hash reqDto

changeUserPasswordByAdmin :: WizardRequestContextC s m => U.UUID -> UserPasswordDTO -> m ()
changeUserPasswordByAdmin userUuid reqDto =
  runInTransaction $ do
    user <- findUserByUuid userUuid
    passwordHash <- generatePasswordHash reqDto.password
    now <- liftIO getCurrentTimeInMicroseconds
    updateUserPasswordByUuid userUuid passwordHash now
    return ()

changeUserPasswordByHash :: WizardRequestContextC s m => U.UUID -> String -> UserPasswordDTO -> m ()
changeUserPasswordByHash userUuid hash userPasswordDto =
  runInTransaction $ do
    (userEmailLink :: UserEmailLink U.UUID UserEmailLinkType) <- findUserEmailLinkByHashAndType hash ForgottenPasswordUserEmailLinkType
    validateUserEmailLinkNotExpired userEmailLink
    user <- findUserByUuid userEmailLink.identity
    passwordHash <- generatePasswordHash userPasswordDto.password
    now <- liftIO getCurrentTimeInMicroseconds
    updateUserPasswordByUuid user.uuid passwordHash now
    deleteUserEmailLinkByHash userEmailLink.hash
    return ()

resetUserPassword :: WizardRequestContextC s m => UserEmailLinkDTO UserEmailLinkType -> m ()
resetUserPassword reqDto =
  runInTransaction $ do
    mUser <- findUserByEmail' (toLower reqDto.email)
    case mUser of
      Just user -> do
        tcAuthentication <- getCurrentSettings findSettingsAuthentication
        unless (not tcAuthentication.nonAdminLoginEnabled && notElem _USERS_MANAGE_ROLE_PERMISSION user.role.permissions) $ do
          tenantUuid <- asks (.tenantUuid')
          userEmailLink <- createUserEmailLink user.uuid ForgottenPasswordUserEmailLinkType tenantUuid
          catchError
            (sendResetPasswordMail (toDTO user) userEmailLink.hash)
            (\errMessage -> throwError $ GeneralServerError _ERROR_SERVICE_USER__RECOVERY_EMAIL_NOT_SENT)
      Nothing -> return ()

changeUserState :: WizardRequestContextC s m => String -> Bool -> m ()
changeUserState hash active =
  runInTransaction $ do
    checkActiveUserLimit
    (userEmailLink :: UserEmailLink U.UUID UserEmailLinkType) <- findUserEmailLinkByHash hash
    validateUserEmailLinkNotExpired userEmailLink
    user <- findUserByUuid userEmailLink.identity
    now <- liftIO getCurrentTimeInMicroseconds
    let baseUser :: User
        baseUser = user {active = active, updatedAt = now}
    let updatedUser :: User
        updatedUser =
          case (userEmailLink.aType, user.emailPending) of
            (RegistrationUserEmailLinkType, Just pendingEmail) ->
              baseUser
                { email = pendingEmail
                , emailVerifiedAt = Just now
                , emailPending = Nothing
                }
            (ConsentsRequiredUserEmailLinkType, Just pendingEmail) ->
              baseUser
                { email = pendingEmail
                , emailVerifiedAt = Just now
                , emailPending = Nothing
                }
            _ -> baseUser
    updateUserByUuid updatedUser
    void $ deleteUserEmailLinkByHash userEmailLink.hash
    when (userEmailLink.aType == RegistrationUserEmailLinkType && active) (claimProjectInvitationsByEmail updatedUser)

confirmEmailChange :: WizardRequestContextC s m => String -> m ()
confirmEmailChange hash =
  runInTransaction $ do
    (userEmailLink :: UserEmailLink U.UUID UserEmailLinkType) <- findUserEmailLinkByHashAndType hash EmailChangeUserEmailLinkType
    validateUserEmailLinkNotExpired userEmailLink
    user <- findUserByUuid userEmailLink.identity
    now <- liftIO getCurrentTimeInMicroseconds
    case user.emailPending of
      Just newEmail -> do
        validateUserEmailUniqueness newEmail user.tenantUuid
        let updatedUser :: User
            updatedUser =
              user
                { email = newEmail
                , emailPending = Nothing
                , emailVerifiedAt = Just now
                , updatedAt = now
                }
        updateUserByUuid updatedUser
        void $ deleteUserEmailLinkByHash userEmailLink.hash
      Nothing -> void $ deleteUserEmailLinkByHash userEmailLink.hash

confirmConsents :: WizardRequestContextC s m => AuthConsentDTO -> Maybe String -> m UserTokenDTO
confirmConsents reqDto mUserAgent = do
  (userEmailLink :: UserEmailLink U.UUID UserEmailLinkType) <- findUserEmailLinkByHash reqDto.hash
  validateUserEmailLinkNotExpired userEmailLink
  user <- findUserByUuid userEmailLink.identity
  changeUserState reqDto.hash True
  createLoginToken user mUserAgent reqDto.sessionState

deleteUser :: WizardRequestContextC s m => U.UUID -> m ()
deleteUser userUuid =
  runInTransaction $ do
    checkPermission _USERS_MANAGE_ROLE_PERMISSION
    _ <- findUserByUuid userUuid
    void $ deleteUserByUuid userUuid

-- --------------------------------
-- PRIVATE
-- --------------------------------
getRoleForUser :: WizardRequestContextC s m => U.UUID -> m Role
getRoleForUser roleUuid = do
  tenantUuid <- asks (.tenantUuid')
  getRoleForUserInTenant tenantUuid roleUuid

getRoleForUserInTenant :: WizardRequestContextC s m => U.UUID -> U.UUID -> m Role
getRoleForUserInTenant tenantUuid roleUuid = do
  role <- findRoleByUuidAndTenant roleUuid tenantUuid
  checkOrganizationRole role
  return role

updateUserTimestamp :: WizardRequestContextC s m => User -> m User
updateUserTimestamp user = do
  now <- liftIO getCurrentTimeInMicroseconds
  return $ user {updatedAt = now}

checkIfRegistrationIsEnabled :: WizardRequestContextC s m => m ()
checkIfRegistrationIsEnabled = checkIfTenantFeatureIsEnabled "Registration" (getCurrentSettings findSettingsAuthentication) (.registrationEnabled)

checkIfAdminIsDisabled :: WizardRequestContextC s m => m ()
checkIfAdminIsDisabled =
  checkIfServerFeatureIsEnabled "User Management Endpoints" (\s -> not s.admin.enabled)
