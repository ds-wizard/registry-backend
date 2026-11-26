module Shared.Database.DAO.Project.Invitation.ProjectInvitationSendDAO where

import Control.Monad.Reader (asks)
import Data.String (fromString)
import Data.Time
import qualified Data.UUID as U
import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.ToField
import GHC.Int

import Shared.Database.DAO.WizardCommon
import Shared.Model.Context.WizardRequestContext
import Shared.Util.Logger

entityName = "project_invitation_send"

insertProjectInvitationSend :: WizardRequestContextC s m => U.UUID -> UTCTime -> m Int64
insertProjectInvitationSend userUuid createdAt = do
  tenantUuid <- asks (.tenantUuid')
  let sql = fromString $ f' "INSERT INTO %s (user_uuid, created_at, tenant_uuid) VALUES (?, ?, ?)" [entityName]
  let params = [toField userUuid, toField createdAt, toField tenantUuid]
  logQuery sql params
  let action conn = execute conn sql params
  runDB action

countProjectInvitationSendsSince :: WizardRequestContextC s m => U.UUID -> UTCTime -> m Int
countProjectInvitationSendsSince userUuid since = do
  tenantUuid <- asks (.tenantUuid')
  createCountByFn entityName "WHERE tenant_uuid = ? AND user_uuid = ? AND created_at > ?" [toField tenantUuid, toField userUuid, toField since]

deleteProjectInvitationSendsBefore :: WizardRequestContextC s m => UTCTime -> m Int64
deleteProjectInvitationSendsBefore date = do
  let sql = fromString $ f' "DELETE FROM %s WHERE created_at < ?" [entityName]
  let params = [toField date]
  logQuery sql params
  let action conn = execute conn sql params
  runDB action
