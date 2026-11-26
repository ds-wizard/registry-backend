module Shared.Service.Project.Invitation.ProjectInvitationService where

import Control.Monad (filterM, unless, void, when)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (liftIO)
import Data.Char (toLower)
import Data.Foldable (traverse_)
import qualified Data.List as L
import Data.Maybe (isNothing)
import Data.Time
import qualified Data.UUID as U

import Shared.Api.Resource.Project.Acl.ProjectPermChangeDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoDTO
import Shared.Api.Resource.Project.ProjectShareChangeDTO
import Shared.Api.Resource.User.UserDTO
import Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO
import Shared.Database.DAO.Project.Invitation.ProjectInvitationSendDAO
import Shared.Database.DAO.Project.ProjectDAO
import Shared.Database.DAO.User.UserDAO
import Shared.Database.DAO.WizardCommon
import Shared.Database.DAO.Workspace.WorkspaceDAO
import Shared.Localization.Messages.Project.Public
import Shared.Localization.Messages.WizardInternal
import Shared.Model.Context.RequestContextHelpers
import Shared.Model.Context.WizardRequestContext
import Shared.Model.Error.Error
import Shared.Model.Project.Acl.ProjectPerm
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Model.Project.Invitation.ProjectInvitationChanges
import Shared.Model.Project.Invitation.ProjectInvitationState
import Shared.Model.Project.Project
import Shared.Model.Settings.Settings
import Shared.Model.User.User
import Shared.Service.Automation.AutomationEventService
import Shared.Service.Mail.Mailer
import Shared.Service.Project.Collaboration.ProjectCollaborationService
import Shared.Service.Project.Invitation.ProjectInvitationMapper
import Shared.Service.Project.ProjectAcl
import Shared.Service.Project.ProjectAuditLog
import Shared.Service.Settings.WorkspaceSettingsService
import qualified Shared.Service.User.WizardUserMapper as UserMapper
import Shared.Service.Workspace.WorkspaceMembershipService
import Shared.Service.Workspace.WorkspaceScopeService
import Shared.Util.Crypto (generateRandomString)
import Shared.Util.Date (getCurrentTimeInMicroseconds)
import Shared.Util.String (trim)
import Shared.Util.Uuid
import Shared.Util.ValueFormat (isEmail)

invitationRateLimit :: Int
invitationRateLimit = 50

invitationRetention :: NominalDiffTime
invitationRetention = 30 * nominalDay

invitationHashLength :: Int
invitationHashLength = 24

getProjectInvitationsForOwner :: (WizardRequestContextC s m, ProjectPermC projectPerm) => U.UUID -> U.UUID -> ProjectVisibility -> [projectPerm] -> m [ProjectInvitationDTO]
getProjectInvitationsForOwner projectUuid workspaceUuid visibility perms = do
  isOwner <- catchError (hasOwnerPermissionToProject workspaceUuid visibility perms) (\_ -> return False)
  if isOwner
    then traverse enhanceInvitation =<< findProjectInvitationsByProjectUuid projectUuid
    else return []

prepareProjectInvitations :: WizardRequestContextC s m => Project -> ProjectShareChangeDTO -> m (ProjectShareChangeDTO, Maybe ProjectInvitationChanges)
prepareProjectInvitations _ reqDto@ProjectShareChangeDTO {invitations = Nothing} = return (reqDto, Nothing)
prepareProjectInvitations project reqDto@ProjectShareChangeDTO {invitations = Just invitations} = do
  let normalized = fmap normalizeInvitation invitations
  validateInvitations normalized
  (memberPerms, remaining) <- resolveInvitationMembers project.workspaceUuid normalized
  changes <- diffInvitations project remaining
  unless (null invitations && null changes.removed) (checkInvitationChanges project invitations changes)
  let resolvedDto = reqDto {permissions = mergePermissions reqDto.permissions memberPerms, invitations = Just remaining} :: ProjectShareChangeDTO
  return (resolvedDto, Just changes)

saveProjectInvitations :: WizardRequestContextC s m => Project -> ProjectInvitationChanges -> m ()
saveProjectInvitations project changes =
  unless (isEmptyChanges changes) $ do
    traverse_ (deleteProjectInvitationByUuid . (.uuid)) changes.removed
    traverse_ insertProjectInvitation changes.added
    traverse_ updateProjectInvitationByUuid changes.changed
    sharing <- getInvitationSharing project.workspaceUuid
    traverse_ (sendInvitationMail project sharing.invitationExpiration) (changes.added ++ changes.changed)
    al_updateProjectInvitations project changes

resendProjectInvitation :: WizardRequestContextC s m => U.UUID -> U.UUID -> m ()
resendProjectInvitation projectUuid invitationUuid =
  runInTransaction $ do
    project <- findProjectByUuid projectUuid
    checkOwnerPermissionToProject project.workspaceUuid project.visibility project.permissions
    invitation <- findProjectInvitationByProjectUuidAndUuid projectUuid invitationUuid
    checkInvitationsEnabled project.workspaceUuid
    checkInvitationRateLimit 1
    sharing <- getInvitationSharing project.workspaceUuid
    now <- liftIO getCurrentTimeInMicroseconds
    hash <- generateInvitationHash
    let updatedInvitation = invitation {hash = hash, expiresAt = expirationFrom sharing now, updatedAt = now}
    updateProjectInvitationByUuid updatedInvitation
    sendInvitationMail project sharing.invitationExpiration updatedInvitation
    al_resendProjectInvitation project updatedInvitation

getProjectInvitationByHash :: WizardRequestContextC s m => String -> m ProjectInvitationInfoDTO
getProjectInvitationByHash hash = do
  invitation <- findProjectInvitationByHash hash
  project <- findProjectByUuid invitation.projectUuid
  mInviter <- maybe (return Nothing) findUserByUuid' invitation.invitedBy
  state <- getInvitationState project.workspaceUuid invitation
  return $ toInfoDTO project invitation mInviter state

acceptProjectInvitation :: WizardRequestContextC s m => String -> m ProjectInvitationAcceptDTO
acceptProjectInvitation hash =
  runInTransaction $ do
    invitation <- findProjectInvitationByHash hash
    checkInvitationValid invitation
    currentUser <- getCurrentUser
    user <- findUserByUuid currentUser.uuid
    claimProjectInvitation user invitation
    return $ toInvitationAcceptDTO invitation

claimProjectInvitationsByEmail :: WizardRequestContextC s m => User -> m ()
claimProjectInvitationsByEmail user = do
  invitations <- findValidProjectInvitationsByEmail (fmap toLower user.email)
  validInvitations <- filterM isInvitationValid invitations
  traverse_ (claimProjectInvitation user) validInvitations

checkProjectInvitationHashForRegistration :: WizardRequestContextC s m => Maybe String -> m (Maybe ProjectInvitation)
checkProjectInvitationHashForRegistration Nothing = return Nothing
checkProjectInvitationHashForRegistration (Just hash) = do
  mInvitation <- findProjectInvitationByHash' hash
  invitation <- maybe (throwError $ UserError _ERROR_SERVICE_PROJECT_INVITATION__NOT_FOUND) return mInvitation
  checkInvitationValid invitation
  return (Just invitation)

applyProjectInvitationOnRegistration :: WizardRequestContextC s m => User -> Maybe ProjectInvitation -> m ()
applyProjectInvitationOnRegistration _ Nothing = return ()
applyProjectInvitationOnRegistration user (Just invitation)
  | isProjectInvitationEmail user.email (Just invitation) = claimProjectInvitation user invitation
  | otherwise = moveProjectInvitationToEmail invitation (fmap toLower user.email)

isProjectInvitationEmail :: String -> Maybe ProjectInvitation -> Bool
isProjectInvitationEmail email = maybe False ((== fmap toLower email) . (.email))

moveProjectInvitationToEmail :: WizardRequestContextC s m => ProjectInvitation -> String -> m ()
moveProjectInvitationToEmail invitation email = do
  stored <- findProjectInvitationsByProjectUuid invitation.projectUuid
  now <- liftIO getCurrentTimeInMicroseconds
  if any ((== email) . (.email)) stored
    then void $ deleteProjectInvitationByUuid invitation.uuid
    else void $ updateProjectInvitationByUuid invitation {email = email, updatedAt = now}

cleanProjectInvitations :: WizardRequestContextC s m => m ()
cleanProjectInvitations = do
  now <- liftIO getCurrentTime
  void $ deleteProjectInvitationsExpiredBefore (addUTCTime (negate invitationRetention) now)
  void $ deleteProjectInvitationSendsBefore (addUTCTime (negate nominalDay) now)

claimProjectInvitation :: WizardRequestContextC s m => User -> ProjectInvitation -> m ()
claimProjectInvitation user invitation = do
  project <- findProjectByUuidLocked invitation.projectUuid
  joinProjectWorkspace project.workspaceUuid user.uuid
  unless (hasUserPerm user.uuid project) (addInvitedPerm project user.uuid invitation)
  deleteProjectInvitationByUuid invitation.uuid
  al_acceptProjectInvitation project invitation

joinProjectWorkspace :: WizardRequestContextC s m => U.UUID -> U.UUID -> m ()
joinProjectWorkspace workspaceUuid userUuid = do
  member <- isWorkspaceMember workspaceUuid userUuid
  unless member $ do
    workspace <- findWorkspaceByUuid workspaceUuid
    now <- liftIO getCurrentTimeInMicroseconds
    void $ saveWorkspaceMembership workspace userUuid Nothing now

addInvitedPerm :: WizardRequestContextC s m => Project -> U.UUID -> ProjectInvitation -> m ()
addInvitedPerm project userUuid invitation = do
  now <- liftIO getCurrentTimeInMicroseconds
  let updatedProject = project {permissions = project.permissions ++ [toInvitedPerm userUuid invitation], updatedAt = now}
  updateProjectByUuid updatedProject
  al_updateProjectPermissions project updatedProject
  emitProjectPermissionsChanged project updatedProject
  updatePermsForOnlineUsers project.uuid
  setProjectForOnlineUsers updatedProject

hasUserPerm :: U.UUID -> Project -> Bool
hasUserPerm userUuid project = any (\perm -> perm.memberType == UserProjectPermType && perm.memberUuid == userUuid) project.permissions

checkInvitationValid :: WizardRequestContextC s m => ProjectInvitation -> m ()
checkInvitationValid invitation = do
  project <- findProjectByUuid invitation.projectUuid
  state <- getInvitationState project.workspaceUuid invitation
  case state of
    ValidProjectInvitationState -> return ()
    ExpiredProjectInvitationState -> throwError $ UserError _ERROR_SERVICE_PROJECT_INVITATION__EXPIRED
    DisabledProjectInvitationState -> throwError $ UserError _ERROR_SERVICE_PROJECT_INVITATION__DISABLED

isInvitationValid :: WizardRequestContextC s m => ProjectInvitation -> m Bool
isInvitationValid invitation = do
  project <- findProjectByUuid invitation.projectUuid
  (== ValidProjectInvitationState) <$> getInvitationState project.workspaceUuid invitation

getInvitationState :: WizardRequestContextC s m => U.UUID -> ProjectInvitation -> m ProjectInvitationState
getInvitationState workspaceUuid invitation = do
  sharing <- getInvitationSharing workspaceUuid
  now <- liftIO getCurrentTime
  return $ toInvitationState sharing now invitation

toInvitationState :: SettingsProjectsSharing -> UTCTime -> ProjectInvitation -> ProjectInvitationState
toInvitationState sharing now invitation
  | not sharing.invitationsEnabled = DisabledProjectInvitationState
  | invitation.expiresAt <= now = ExpiredProjectInvitationState
  | otherwise = ValidProjectInvitationState

normalizeInvitation :: ProjectInvitationChangeDTO -> ProjectInvitationChangeDTO
normalizeInvitation invitation = invitation {email = fmap toLower (trim invitation.email)}

validateInvitations :: WizardRequestContextC s m => [ProjectInvitationChangeDTO] -> m ()
validateInvitations invitations = do
  traverse_ validateInvitation invitations
  case [email | email : _ : _ <- L.group . L.sort . fmap (.email) $ invitations] of
    email : _ -> throwError . UserError $ _ERROR_VALIDATION__PROJECT_INVITATION_DUPLICATE_EMAIL email
    [] -> return ()

validateInvitation :: WizardRequestContextC s m => ProjectInvitationChangeDTO -> m ()
validateInvitation invitation = do
  unless (isEmail invitation.email) (throwError . UserError $ _ERROR_VALIDATION__PROJECT_INVITATION_INVALID_EMAIL invitation.email)
  unless (L.sort invitation.perms `elem` fmap (L.sort . snd) projectRoles) (throwError . UserError $ _ERROR_VALIDATION__PROJECT_INVITATION_INVALID_PERMS)

resolveInvitationMembers :: WizardRequestContextC s m => U.UUID -> [ProjectInvitationChangeDTO] -> m ([ProjectPermChangeDTO], [ProjectInvitationChangeDTO])
resolveInvitationMembers _ [] = return ([], [])
resolveInvitationMembers workspaceUuid invitations = do
  users <- findUsersByEmails (fmap (.email) invitations)
  members <- filterM (isWorkspaceMember workspaceUuid . (.uuid)) users
  let memberOf invitation = L.find ((== invitation.email) . fmap toLower . (.email)) members
  let memberPerms = [toMemberPerm user invitation | invitation <- invitations, Just user <- [memberOf invitation]]
  return (memberPerms, filter (isNothing . memberOf) invitations)

toMemberPerm :: User -> ProjectInvitationChangeDTO -> ProjectPermChangeDTO
toMemberPerm user invitation = ProjectPermChangeDTO {memberType = UserProjectPermType, memberUuid = user.uuid, perms = invitation.perms}

mergePermissions :: [ProjectPermChangeDTO] -> [ProjectPermChangeDTO] -> [ProjectPermChangeDTO]
mergePermissions permissions memberPerms = permissions ++ filter ((`notElem` fmap (.memberUuid) permissions) . (.memberUuid)) memberPerms

diffInvitations :: WizardRequestContextC s m => Project -> [ProjectInvitationChangeDTO] -> m ProjectInvitationChanges
diffInvitations project invitations = do
  stored <- findProjectInvitationsByProjectUuid project.uuid
  sharing <- getInvitationSharing project.workspaceUuid
  now <- liftIO getCurrentTimeInMicroseconds
  let expiresAt = expirationFrom sharing now
  let storedOf invitation = L.find ((== invitation.email) . (.email)) stored
  added <- traverse (createInvitation project expiresAt now) (filter (isNothing . storedOf) invitations)
  changed <- sequence [changeInvitation s i expiresAt now | i <- invitations, Just s <- [storedOf i], L.sort s.perms /= L.sort i.perms]
  let removed = filter ((`notElem` fmap (.email) invitations) . (.email)) stored
  return ProjectInvitationChanges {added = added, changed = changed, removed = removed}

createInvitation :: WizardRequestContextC s m => Project -> UTCTime -> UTCTime -> ProjectInvitationChangeDTO -> m ProjectInvitation
createInvitation project expiresAt now invitation = do
  currentUser <- getCurrentUser
  uuid <- liftIO generateUuid
  hash <- generateInvitationHash
  return $ fromInvitationChangeDTO project invitation uuid hash currentUser.uuid expiresAt now

changeInvitation :: WizardRequestContextC s m => ProjectInvitation -> ProjectInvitationChangeDTO -> UTCTime -> UTCTime -> m ProjectInvitation
changeInvitation stored invitation expiresAt now = do
  hash <- generateInvitationHash
  return stored {perms = invitation.perms, hash = hash, expiresAt = expiresAt, updatedAt = now}

generateInvitationHash :: WizardRequestContextC s m => m String
generateInvitationHash = liftIO $ generateRandomString invitationHashLength

checkInvitationChanges :: WizardRequestContextC s m => Project -> [ProjectInvitationChangeDTO] -> ProjectInvitationChanges -> m ()
checkInvitationChanges project invitations changes = do
  checkOwnerPermissionToProject project.workspaceUuid project.visibility project.permissions
  unless (null invitations) (checkInvitationsEnabled project.workspaceUuid)
  let mailCount = length changes.added + length changes.changed
  when (mailCount > 0) (checkInvitationRateLimit mailCount)

checkInvitationsEnabled :: WizardRequestContextC s m => U.UUID -> m ()
checkInvitationsEnabled workspaceUuid = do
  sharing <- getInvitationSharing workspaceUuid
  unless sharing.invitationsEnabled (throwError $ UserError _ERROR_SERVICE_PROJECT_INVITATION__DISABLED)

checkInvitationRateLimit :: WizardRequestContextC s m => Int -> m ()
checkInvitationRateLimit mailCount = do
  currentUser <- getCurrentUser
  now <- liftIO getCurrentTime
  sent <- countProjectInvitationSendsSince currentUser.uuid (addUTCTime (negate nominalDay) now)
  when (sent + mailCount > invitationRateLimit) (throwError . UserError $ _ERROR_SERVICE_PROJECT_INVITATION__RATE_LIMIT invitationRateLimit)

sendInvitationMail :: WizardRequestContextC s m => Project -> Int -> ProjectInvitation -> m ()
sendInvitationMail project expirationDays invitation = do
  catchError
    (sendProjectEmailInvitationMail project invitation (roleName invitation.perms) expirationDays)
    (\_ -> throwError $ GeneralServerError _ERROR_SERVICE_PROJECT__INVITATION_EMAIL_NOT_SENT)
  recordInvitationSend

recordInvitationSend :: WizardRequestContextC s m => m ()
recordInvitationSend = do
  currentUser <- getCurrentUser
  now <- liftIO getCurrentTime
  void $ insertProjectInvitationSend currentUser.uuid now

enhanceInvitation :: WizardRequestContextC s m => ProjectInvitation -> m ProjectInvitationDTO
enhanceInvitation invitation = do
  mUser <- maybe (return Nothing) findUserByUuid' invitation.invitedBy
  return $ toInvitationDTO invitation (fmap (UserMapper.toSuggestion . UserMapper.toSimple) mUser)

getInvitationSharing :: WizardRequestContextC s m => U.UUID -> m SettingsProjectsSharing
getInvitationSharing workspaceUuid = (.projectSharing) <$> getEffectiveSettingsProjects (Just workspaceUuid)

expirationFrom :: SettingsProjectsSharing -> UTCTime -> UTCTime
expirationFrom sharing = addUTCTime (fromIntegral sharing.invitationExpiration * nominalDay)

isEmptyChanges :: ProjectInvitationChanges -> Bool
isEmptyChanges changes = null changes.added && null changes.changed && null changes.removed
