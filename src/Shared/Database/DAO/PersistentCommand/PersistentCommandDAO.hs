module Shared.Database.DAO.PersistentCommand.PersistentCommandDAO where

import Control.Monad.Reader (ask)
import qualified Data.ByteString.Char8 as BS
import qualified Data.List as L
import Data.Maybe (listToMaybe)
import Data.String (fromString)
import qualified Data.UUID as U
import Database.PostgreSQL.Simple
import Database.PostgreSQL.Simple.FromField
import Database.PostgreSQL.Simple.Notification
import Database.PostgreSQL.Simple.ToField
import Database.PostgreSQL.Simple.ToRow
import GHC.Int

import Shared.Database.DAO.Common
import Shared.Database.Mapping.PersistentCommand.LambdaInvocationResult ()
import Shared.Database.Mapping.PersistentCommand.PersistentCommand ()
import Shared.Database.Mapping.PersistentCommand.PersistentCommandSimple ()
import Shared.Integration.Aws.Lambda
import Shared.Model.Config.ServerConfig
import Shared.Model.Context.RequestContext
import Shared.Model.PersistentCommand.PersistentCommand
import Shared.Model.PersistentCommand.PersistentCommandSimple
import Shared.Util.Logger
import Shared.Util.String (trim)

entityName = "persistent_command"

channelName = "persistent_command_channel"

findPersistentCommands :: (RequestContextC s sc m, FromField identity) => m [PersistentCommand identity]
findPersistentCommands = do
  createFindEntitiesWithFieldsFn persistentCommandFields entityName

findPersistentCommandsForRetryByStates :: (RequestContextC s sc m, FromField identity) => [String] -> m [PersistentCommandSimple identity]
findPersistentCommandsForRetryByStates [] = return []
findPersistentCommandsForRetryByStates components = do
  let sql =
        fromString $
          f'
            "SELECT uuid, component, tenant_uuid, created_by \
            \FROM %s \
            \WHERE %s \
            \  AND %s \
            \ORDER BY created_at \
            \LIMIT 5 \
            \FOR UPDATE SKIP LOCKED"
            [entityName, retryCondition, componentCondition components]
  let params = components
  logQuery sql params
  let action conn = query conn sql params
  runDB action

markPersistentCommandsForLambdaRetry :: (RequestContextC s sc m, FromField identity) => [String] -> m [PersistentCommandSimple identity]
markPersistentCommandsForLambdaRetry [] = return []
markPersistentCommandsForLambdaRetry components = do
  let sql =
        fromString $
          f'
            "UPDATE %s \
            \SET lambda_invoked = true \
            \WHERE uuid IN (SELECT uuid \
            \               FROM %s \
            \               WHERE %s \
            \                 AND NOT lambda_invoked \
            \                 AND %s \
            \               ORDER BY created_at \
            \               LIMIT 5 \
            \               FOR UPDATE SKIP LOCKED) \
            \RETURNING uuid, component, tenant_uuid, created_by"
            [entityName, entityName, retryCondition, componentCondition components]
  let params = components
  logQuery sql params
  let action conn = query conn sql params
  runDB action

findPersistentCommandByUuid :: (RequestContextC s sc m, FromField identity) => U.UUID -> m (PersistentCommand identity)
findPersistentCommandByUuid uuid = createFindEntityWithFieldsByFn persistentCommandFields True entityName [("uuid", U.toString uuid)]

lockPersistentCommandByUuid :: (RequestContextC s sc m, FromField identity) => U.UUID -> m (Maybe (PersistentCommand identity))
lockPersistentCommandByUuid uuid = do
  let sql = fromString $ f' "SELECT %s FROM %s WHERE uuid = ? FOR UPDATE SKIP LOCKED" [persistentCommandFields, entityName]
  let params = [U.toString uuid]
  logQuery sql params
  let action conn = query conn sql params
  listToMaybe <$> runDB action

findPersistentCommandByUuid' :: (RequestContextC s sc m, FromField identity) => U.UUID -> m (Maybe (PersistentCommand identity))
findPersistentCommandByUuid' uuid = createFindEntityWithFieldsByFn' persistentCommandFields entityName [("uuid", U.toString uuid)]

findPersistentCommandSimpleByUuid :: (RequestContextC s sc m, FromField identity) => U.UUID -> m (PersistentCommandSimple identity)
findPersistentCommandSimpleByUuid uuid = createFindEntityWithFieldsByFn "uuid, component, tenant_uuid, created_by" False entityName [("uuid", U.toString uuid)]

insertPersistentCommand :: (RequestContextC s sc m, ToField identity) => PersistentCommand identity -> m Int64
insertPersistentCommand command = insertPersistentCommandWithQueueKey command Nothing

insertPersistentCommandWithQueueKey :: (RequestContextC s sc m, ToField identity) => PersistentCommand identity -> Maybe String -> m Int64
insertPersistentCommandWithQueueKey command mQueueKey = do
  maybe (createInsertFn entityName command) (insertQueuedPersistentCommand command) mQueueKey
  context <- ask
  case L.find (\lf -> lf.component == command.component) context.serverConfig'.persistentCommand'.lambdaFunctions of
    Just lf -> invokeLambdaFunction lf
    Nothing -> notifyPersistentCommandQueues command

insertQueuedPersistentCommand :: (RequestContextC s sc m, ToField identity) => PersistentCommand identity -> String -> m Int64
insertQueuedPersistentCommand command queueKey = do
  let sql =
        fromString $
          f'
            "INSERT INTO %s (uuid, state, component, function, body, last_error_message, attempts, max_attempts, tenant_uuid, created_by, created_at, updated_at, last_trace_uuid, queue_key) \
            \VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)"
            [entityName]
  let params = toRow command ++ [toField queueKey]
  logInsertAndUpdate sql params
  runDB (\conn -> execute conn sql params)

updatePersistentCommandByUuid :: (RequestContextC s sc m, ToField identity) => PersistentCommand identity -> m Int64
updatePersistentCommandByUuid command = do
  let sql =
        fromString $
          f'
            "UPDATE %s SET uuid = ?, state = ?, component = ?, function = ?, last_error_message = ?, attempts = ?, max_attempts = ?, tenant_uuid = ?, created_by = ?, created_at = ?, updated_at = ?, last_trace_uuid = ? WHERE uuid = ? AND tenant_uuid = ? AND state != 'DonePersistentCommandState'"
            [entityName]
  let params =
        [ toField command.uuid
        , toField command.state
        , toField command.component
        , toField command.function
        , toField command.lastErrorMessage
        , toField command.attempts
        , toField command.maxAttempts
        , toField command.tenantUuid
        , toField command.createdBy
        , toField command.createdAt
        , toField command.updatedAt
        , toField command.lastTraceUuid
        , toField command.uuid
        , toField command.tenantUuid
        ]
  logQuery sql params
  let action conn = execute conn sql params
  runDB action

updatePersistentCommandLambdaInvokedByUuid :: RequestContextC s sc m => U.UUID -> Bool -> m Int64
updatePersistentCommandLambdaInvokedByUuid uuid lambdaInvoked = do
  let sql = fromString $ f' "UPDATE %s SET lambda_invoked = ? WHERE uuid = ?" [entityName]
  let params = [toField lambdaInvoked, toField uuid]
  logQuery sql params
  let action conn = execute conn sql params
  runDB action

deletePersistentCommands :: RequestContextC s sc m => m Int64
deletePersistentCommands = createDeleteEntitiesFn entityName

deletePersistentCommandsByCreatedBy :: RequestContextC s sc m => [U.UUID] -> m Int64
deletePersistentCommandsByCreatedBy createdBys = do
  createDeleteEntityWhereInFn entityName "created_by" (fmap U.toString createdBys)

deletePersistentCommandByUuid :: RequestContextC s sc m => U.UUID -> m Int64
deletePersistentCommandByUuid uuid = do
  createDeleteEntityByFn entityName [("uuid", U.toString uuid)]

listenPersistentCommandChannel :: RequestContextC s sc m => m ()
listenPersistentCommandChannel = createChannelListener channelName

createChannelListener :: RequestContextC s sc m => String -> m ()
createChannelListener name = do
  let sql = f' "LISTEN %s" [name]
  logInfoI _CMP_DATABASE (trim sql)
  let action conn = execute_ conn (fromString sql)
  runDB action
  logInfoI _CMP_DATABASE (f' "Listening for '%s' channel" [name])

getChannelNotification :: RequestContextC s sc m => m Notification
getChannelNotification = do
  logInfoI _CMP_DATABASE "Waiting for new notification"
  notification <- runDB getNotification
  logInfoI _CMP_DATABASE (f' "Receiving notification for channel '%s'" [BS.unpack . notificationChannel $ notification])
  return notification

notifyPersistentCommandQueue :: RequestContextC s sc m => m Int64
notifyPersistentCommandQueue = do
  let sql = f' "NOTIFY %s" [channelName]
  logInfoI _CMP_DATABASE (trim sql)
  let action conn = execute_ conn (fromString sql)
  runDB action

notifyPersistentCommandQueues :: RequestContextC s sc m => PersistentCommand identity -> m Int64
notifyPersistentCommandQueues command = do
  notifyPersistentCommandQueue
  notifySpecificPersistentCommandQueue command

notifySpecificPersistentCommandQueue :: RequestContextC s sc m => PersistentCommand identity -> m Int64
notifySpecificPersistentCommandQueue command = do
  let sql = f' "NOTIFY %s__%s, '%s'" [channelName, command.component, U.toString command.uuid]
  logInfoI _CMP_DATABASE (trim sql)
  let action conn = execute_ conn (fromString sql)
  runDB action

invokeLambdaFunction :: RequestContextC s sc m => ServerConfigPersistentCommandLambda -> m Int64
invokeLambdaFunction lf = do
  invokeLambda lf.functionArn "{}"
  return 1

-- --------------------------------
-- PRIVATE
-- --------------------------------
persistentCommandFields = "uuid, state, component, function, body, last_error_message, attempts, max_attempts, tenant_uuid, created_by, created_at, updated_at, last_trace_uuid"

componentCondition :: [String] -> String
componentCondition components = f' "component IN (%s)" [generateQuestionMarks components]

retryCondition :: String
retryCondition = f' "(state = 'NewPersistentCommandState' OR (%s AND updated_at < (now() - (2 ^ attempts - 1) * INTERVAL '1 min')))" [retryableErrorCondition]

pendingCondition :: String
pendingCondition = f' "(state = 'NewPersistentCommandState' OR (%s))" [retryableErrorCondition]

retryableErrorCondition :: String
retryableErrorCondition = "state = 'ErrorPersistentCommandState' AND attempts < max_attempts"
