module Shared.Database.DAO.Project.Invitation.ProjectInvitationDAO where

import Control.Monad.Reader (asks)
import Data.String (fromString)
import Data.Time
import qualified Data.UUID as U
import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.ToField
import Database.PostgreSQL.Simple.ToRow
import GHC.Int

import Shared.Database.DAO.WizardCommon
import Shared.Database.Mapping.Project.Invitation.ProjectInvitation ()
import Shared.Model.Common.Sort
import Shared.Model.Context.WizardRequestContext
import Shared.Model.Project.Invitation.ProjectInvitation
import Shared.Util.Logger

entityName = "project_invitation"

findProjectInvitationsByProjectUuid :: WizardRequestContextC s m => U.UUID -> m [ProjectInvitation]
findProjectInvitationsByProjectUuid projectUuid = do
  tenantUuid <- asks (.tenantUuid')
  createFindEntitiesBySortedFn entityName [tenantQueryUuid tenantUuid, ("project_uuid", U.toString projectUuid)] [Sort "email" Ascending]

findProjectInvitationByHash :: WizardRequestContextC s m => String -> m ProjectInvitation
findProjectInvitationByHash hash = do
  tenantUuid <- asks (.tenantUuid')
  createFindEntityByFn entityName [tenantQueryUuid tenantUuid, ("hash", hash)]

findProjectInvitationByHash' :: WizardRequestContextC s m => String -> m (Maybe ProjectInvitation)
findProjectInvitationByHash' hash = do
  tenantUuid <- asks (.tenantUuid')
  createFindEntityByFn' entityName [tenantQueryUuid tenantUuid, ("hash", hash)]

findProjectInvitationByProjectUuidAndUuid :: WizardRequestContextC s m => U.UUID -> U.UUID -> m ProjectInvitation
findProjectInvitationByProjectUuidAndUuid projectUuid uuid = do
  tenantUuid <- asks (.tenantUuid')
  createFindEntityByFn entityName [tenantQueryUuid tenantUuid, ("project_uuid", U.toString projectUuid), ("uuid", U.toString uuid)]

findValidProjectInvitationsByEmail :: WizardRequestContextC s m => String -> m [ProjectInvitation]
findValidProjectInvitationsByEmail email = do
  tenantUuid <- asks (.tenantUuid')
  let sql = fromString $ f' "SELECT * FROM %s WHERE tenant_uuid = ? AND email = ? AND expires_at > now()" [entityName]
  let params = [toField tenantUuid, toField email]
  logQuery sql params
  let action conn = query conn sql params
  runDB action

insertProjectInvitation :: WizardRequestContextC s m => ProjectInvitation -> m Int64
insertProjectInvitation = createInsertFn entityName

updateProjectInvitationByUuid :: WizardRequestContextC s m => ProjectInvitation -> m Int64
updateProjectInvitationByUuid invitation = do
  tenantUuid <- asks (.tenantUuid')
  let sql = fromString $ f' "UPDATE %s SET uuid = ?, project_uuid = ?, email = ?, perms = ?, hash = ?, invited_by = ?, expires_at = ?, created_at = ?, updated_at = ?, tenant_uuid = ? WHERE uuid = ? AND tenant_uuid = ?" [entityName]
  let params = toRow invitation ++ [toField invitation.uuid, toField tenantUuid]
  logQuery sql params
  let action conn = execute conn sql params
  runDB action

deleteProjectInvitationByUuid :: WizardRequestContextC s m => U.UUID -> m Int64
deleteProjectInvitationByUuid uuid = do
  tenantUuid <- asks (.tenantUuid')
  createDeleteEntitiesByFn entityName [tenantQueryUuid tenantUuid, ("uuid", U.toString uuid)]

deleteProjectInvitationsExpiredBefore :: WizardRequestContextC s m => UTCTime -> m Int64
deleteProjectInvitationsExpiredBefore date = do
  let sql = fromString $ f' "DELETE FROM %s WHERE expires_at < ?" [entityName]
  let params = [toField date]
  logQuery sql params
  let action conn = execute conn sql params
  runDB action
