module Shared.Database.DAO.Common where

import Control.Exception
import Control.Monad (unless, void, when)
import Control.Monad.Except (catchError, throwError)
import Control.Monad.Reader (ask, liftIO)
import qualified Data.ByteString.Builder as BSB
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy.Char8 as BSL
import qualified Data.Char as CH
import qualified Data.List as L
import Data.Maybe
import Data.Pool
import Data.String
import qualified Data.UUID as U
import qualified Database.PostgreSQL.LibPQ as LibPQ
import Database.PostgreSQL.Simple
import qualified Database.PostgreSQL.Simple as PostgresTransaction
import Database.PostgreSQL.Simple.FromField
import Database.PostgreSQL.Simple.Internal
import Database.PostgreSQL.Simple.ToField
import Database.PostgreSQL.Simple.ToRow
import Database.PostgreSQL.Simple.Types
import GHC.Int

import Shared.Localization.Messages.Internal
import Shared.Localization.Messages.Public
import Shared.Model.Common.Page
import Shared.Model.Common.PageMetadata
import Shared.Model.Common.Pageable
import Shared.Model.Common.Sort
import Shared.Model.Config.ServerConfig
import Shared.Model.Context.RequestContext
import Shared.Model.Error.Error
import Shared.Util.ByteString (toByteString)
import Shared.Util.Logger
import Shared.Util.String (replace, toSnake, trim)

runDB :: RequestContextC s sc m => (Connection -> IO b) -> m b
runDB action = do
  context <- ask
  case context.dbConnection' of
    Just dbConnection -> handleSqlErrorIfPresent $ action dbConnection
    Nothing -> handleSqlErrorIfPresent $ withResource context.dbPool' action

runDBImmediately :: RequestContextC s sc m => (Connection -> IO b) -> m b
runDBImmediately action = do
  context <- ask
  handleSqlErrorIfPresent $ withResource context.dbPool' action

runRawDB :: RequestContextC s sc m => (LibPQ.Connection -> IO b) -> m b
runRawDB action = do
  context <- ask
  case context.dbConnection' of
    Just dbConnection -> handleSqlErrorIfPresent $ dbConnection `withConnection` action
    Nothing -> handleSqlErrorIfPresent $ withResource context.dbPool' (`withConnection` action)

handleSqlErrorIfPresent :: RequestContextC s sc m => IO b -> m b
handleSqlErrorIfPresent eResultIO = do
  context <- ask
  eResult <- liftIO . try $ eResultIO
  case eResult of
    Right result -> return result
    Left ex@SqlError {..} ->
      case ex.sqlState of
        "23505" -> do
          logWarnI _CMP_DATABASE $ f' "Unique constraint violation: %s" [show ex]
          let msg =
                if context.serverConfig'.logging'.databaseDebug
                  then _ERROR_DATABASE__UNIQUE_CONSTRAINT_VIOLATION_WITH_ERROR (BS.unpack ex.sqlErrorMsg) (BS.unpack ex.sqlErrorDetail)
                  else _ERROR_DATABASE__UNIQUE_CONSTRAINT_VIOLATION
          throwError . UserError $ msg
        _ -> throw ex

runOneEntityDB :: RequestContextC s sc m => String -> (Connection -> IO [b]) -> [(String, String)] -> m b
runOneEntityDB entityName action queryParams = do
  entities <- runDB action
  case entities of
    [] -> throwError $ NotExistsError (_ERROR_DATABASE__ENTITY_NOT_FOUND entityName queryParams)
    [entity] -> return entity
    _ ->
      throwError $
        GeneralServerError
          ( f'
              "createFindEntityByFn: find more entities found than one (entity: %s, param: %s)"
              [entityName, show (fmap snd queryParams)]
          )

runOneEntityDB' :: RequestContextC s sc m => String -> (Connection -> IO [b]) -> [(String, String)] -> m (Maybe b)
runOneEntityDB' entityName action queryParams = do
  entities <- runDB action
  case entities of
    [] -> return Nothing
    [entity] -> return . Just $ entity
    _ ->
      throwError $
        GeneralServerError
          ( f'
              "createFindEntityByFn: find more entities found than one (entity: %s, param: %s)"
              [entityName, show (fmap snd queryParams)]
          )

logQuery :: (RequestContextC s sc m, ToRow q) => Query -> q -> m ()
logQuery sql params = do
  context <- ask
  if context.serverConfig'.logging'.databaseDebug
    then do
      exploded <-
        case context.dbConnection' of
          Just dbConnection -> liftIO $ formatQuery dbConnection sql params
          Nothing -> liftIO $ withResource context.dbPool' (\c -> formatQuery c sql params)
      logInfoI _CMP_DATABASE (trim . BS.unpack $ exploded)
    else logSqlTemplate sql

logInsertAndUpdate :: (RequestContextC s sc m, ToRow q) => Query -> q -> m ()
logInsertAndUpdate sql params = do
  context <- ask
  if context.serverConfig'.logging'.databaseDebug
    then logInsertAndUpdateWithParameters sql params
    else logSqlTemplate sql

logSqlTemplate :: RequestContextC s sc m => Query -> m ()
logSqlTemplate = logInfoI _CMP_DATABASE . trim . BS.unpack . fromQuery

logInsertAndUpdateWithParameters :: (RequestContextC s sc m, ToRow q) => Query -> q -> m ()
logInsertAndUpdateWithParameters sql params = do
  context <- ask
  let sqlTemplate = replace "?" "%s" . trim . BS.unpack . fromQuery $ sql
  parameters <- liftIO $
    case context.dbConnection' of
      Just conn -> createParameters conn sql params
      Nothing -> withResource context.dbPool' (\conn -> createParameters conn sql params)
  logInfoI _CMP_DATABASE $ f' sqlTemplate (fmap showParameter parameters)
  where
    createParameters conn sql params =
      let actions = toRow params
       in traverse (buildAction conn sql actions) actions
    cutParameter param =
      if length param > 50
        then take 50 param ++ "...'"
        else param
    showParameter = cutParameter . BSL.unpack . BSB.toLazyByteString

runInTransaction :: RequestContextC s sc m => (String -> String -> m ()) -> (String -> String -> m ()) -> m a -> m a
runInTransaction logInfoFn logWarnFn action = do
  context <- ask
  when
    (isNothing context.dbConnection')
    (throwError $ GeneralServerError _ERROR_DATABASE__TRANSACTION_REQUIRED_DB_CONN)
  status <- runRawDB LibPQ.transactionStatus
  case status of
    LibPQ.TransInTrans -> do
      logInfoFn _CMP_DATABASE "Ensuring transaction"
      action
    _ -> do
      runDB PostgresTransaction.begin
      logInfoFn _CMP_DATABASE "Transaction started"
      result <- catchError action handleError
      runDB PostgresTransaction.commit
      logInfoFn _CMP_DATABASE "Transaction committed"
      return result
  where
    handleError error = do
      runDB PostgresTransaction.rollback
      logInfoFn _CMP_DATABASE "Transaction rollback"
      logWarnFn _CMP_DATABASE (show error)
      throwError error

rollbackOpenTransaction :: Connection -> IO ()
rollbackOpenTransaction connection = do
  status <- withConnection connection LibPQ.transactionStatus
  unless (status == LibPQ.TransIdle) (PostgresTransaction.rollback connection)

setLocalLockTimeout :: RequestContextC s sc m => String -> m ()
setLocalLockTimeout timeout = do
  let sql = f' "SET LOCAL lock_timeout = '%s'" [timeout]
  logInfoI _CMP_DATABASE sql
  let action conn = execute_ conn (fromString sql)
  void $ runDB action

createFindEntitiesFn :: (RequestContextC s sc m, FromRow entity) => String -> m [entity]
createFindEntitiesFn = createFindEntitiesWithFieldsFn "*"

createFindEntitiesWithFieldsFn :: (RequestContextC s sc m, FromRow entity) => String -> String -> m [entity]
createFindEntitiesWithFieldsFn fields entityName = do
  let sql = f' "SELECT %s FROM %s" [fields, entityName]
  logInfoI _CMP_DATABASE (trim sql)
  let action conn = query_ conn (fromString sql)
  runDB action

createFindEntitiesSortedFn :: (RequestContextC s sc m, FromRow entity) => String -> [Sort] -> m [entity]
createFindEntitiesSortedFn = createFindEntitiesWithFieldsSortedFn "*"

createFindEntitiesWithFieldsSortedFn :: (RequestContextC s sc m, FromRow entity) => String -> String -> [Sort] -> m [entity]
createFindEntitiesWithFieldsSortedFn fields entityName sort = do
  let sql = f' "SELECT %s FROM %s %s" [fields, entityName, mapSort sort]
  logInfoI _CMP_DATABASE (trim sql)
  let action conn = query_ conn (fromString sql)
  runDB action

createFindEntitiesByFn :: (RequestContextC s sc m, FromRow entity) => String -> [(String, String)] -> m [entity]
createFindEntitiesByFn entityName [] = createFindEntitiesFn entityName
createFindEntitiesByFn entityName queryParams = do
  let sql = fromString $ f' "SELECT * FROM %s WHERE %s" [entityName, mapToDBQuerySql queryParams]
  let params = fmap snd queryParams
  logQuery sql params
  let action conn = query conn sql params
  runDB action

createFindEntitiesWithFieldsByFn :: (RequestContextC s sc m, FromRow entity) => String -> String -> [(String, String)] -> m [entity]
createFindEntitiesWithFieldsByFn fields entityName [] = createFindEntitiesWithFieldsFn fields entityName
createFindEntitiesWithFieldsByFn fields entityName queryParams = do
  let sql = fromString $ f' "SELECT %s FROM %s WHERE %s" [fields, entityName, mapToDBQuerySql queryParams]
  let params = fmap snd queryParams
  logQuery sql params
  let action conn = query conn sql params
  runDB action

createFindEntitiesBySortedFn :: (RequestContextC s sc m, FromRow entity) => String -> [(String, String)] -> [Sort] -> m [entity]
createFindEntitiesBySortedFn = createFindEntitiesWithFieldsBySortedFn "*"

createFindEntitiesWithFieldsBySortedFn :: (RequestContextC s sc m, FromRow entity) => String -> String -> [(String, String)] -> [Sort] -> m [entity]
createFindEntitiesWithFieldsBySortedFn fields entityName [] sort = createFindEntitiesWithFieldsSortedFn fields entityName sort
createFindEntitiesWithFieldsBySortedFn fields entityName queryParams sort = do
  let sql = fromString $ f' "SELECT %s FROM %s WHERE %s %s" [fields, entityName, mapToDBQuerySql queryParams, mapSort sort]
  let params = fmap snd queryParams
  logQuery sql params
  let action conn = query conn sql params
  runDB action

createFindEntityByFn :: (RequestContextC s sc m, FromRow entity) => String -> [(String, String)] -> m entity
createFindEntityByFn = createFindEntityWithFieldsByFn "*" False

createFindEntityWithFieldsByFn :: (RequestContextC s sc m, FromRow entity) => String -> Bool -> String -> [(String, String)] -> m entity
createFindEntityWithFieldsByFn fields isForUpdate entityName queryParams = do
  let forUpdate =
        if isForUpdate
          then "FOR UPDATE"
          else ""
  let sql = fromString $ f' "SELECT %s FROM %s WHERE %s %s" [fields, entityName, mapToDBQuerySql queryParams, forUpdate]
  let params = fmap snd queryParams
  logQuery sql params
  let action conn = query conn sql params
  entities <- runDB action
  case entities of
    [] -> throwError $ NotExistsError (_ERROR_DATABASE__ENTITY_NOT_FOUND entityName queryParams)
    [entity] -> return entity
    _ ->
      throwError $
        GeneralServerError
          ( f'
              "createFindEntityByFn: find more entities found than one (entity: %s, param: %s)"
              [entityName, show (fmap snd queryParams)]
          )

createFindEntityByFn' :: (RequestContextC s sc m, FromRow entity) => String -> [(String, String)] -> m (Maybe entity)
createFindEntityByFn' = createFindEntityWithFieldsByFn' "*"

createFindEntityWithFieldsByFn' :: (RequestContextC s sc m, FromRow entity) => String -> String -> [(String, String)] -> m (Maybe entity)
createFindEntityWithFieldsByFn' fields entityName queryParams = do
  let sql = fromString $ f' "SELECT %s FROM %s WHERE %s" [fields, entityName, mapToDBQuerySql queryParams]
  let params = fmap snd queryParams
  logQuery sql params
  let action conn = query conn sql params
  entities <- runDB action
  case entities of
    [] -> return Nothing
    [entity] -> return . Just $ entity
    _ ->
      throwError $
        GeneralServerError
          ( f'
              "createFindEntityByFn: find more entities found than one (entity: %s, param: %s)"
              [entityName, show (fmap snd queryParams)]
          )

createFindEntitiesPageableQuerySortFn
  :: (RequestContextC s sc m, ToRow q, FromRow entity)
  => String
  -> String
  -> Pageable
  -> [Sort]
  -> String
  -> String
  -> q
  -> m (Page entity)
createFindEntitiesPageableQuerySortFn entityName pageLabel pageable sort fields condition conditionParams =
  -- 1. Prepare variables
  do
    let (sizeI, pageI, skip, limit) = preparePaginationVariables pageable
    -- 2. Get total count
    count <- createCountByFn entityName condition conditionParams
    -- 3. Get entities
    let sql =
          fromString $
            f'
              "SELECT %s FROM %s %s %s OFFSET %s LIMIT %s"
              [fields, entityName, condition, mapSort sort, show skip, show sizeI]
    logQuery sql conditionParams
    let action conn = query conn sql conditionParams
    entities <- runDB action
    -- 4. Constructor response
    let metadata =
          PageMetadata
            { size = sizeI
            , totalElements = count
            , totalPages = computeTotalPage count sizeI
            , number = pageI
            }
    return $ Page pageLabel metadata entities

createFindEntitiesPageableQuerySortWithComputedEntityFn
  :: (RequestContextC s sc m, ToRow q, FromRow entity)
  => String
  -> String
  -> Pageable
  -> [Sort]
  -> String
  -> String
  -> q
  -> m (Page entity)
createFindEntitiesPageableQuerySortWithComputedEntityFn withSelect pageLabel pageable sort fields condition conditionParams =
  -- 1. Prepare variables
  do
    let (sizeI, pageI, skip, limit) = preparePaginationVariables pageable
    -- 2. Get total count
    count <- createCountByWithComputedEntityFn withSelect condition conditionParams
    -- 3. Get entities
    let sql =
          fromString $
            f'
              "WITH computed_entity AS (%s) SELECT %s FROM computed_entity %s %s OFFSET %s LIMIT %s"
              [withSelect, fields, condition, mapSort sort, show skip, show sizeI]
    logQuery sql conditionParams
    let action conn = query conn sql conditionParams
    entities <- runDB action
    -- 4. Constructor response
    let metadata =
          PageMetadata
            { size = sizeI
            , totalElements = count
            , totalPages = computeTotalPage count sizeI
            , number = pageI
            }
    return $ Page pageLabel metadata entities

createFindColumnBySqlPageFn
  :: (RequestContextC s sc m, FromField entity)
  => String
  -> Pageable
  -> Query
  -> [String]
  -> Int
  -> m (Page entity)
createFindColumnBySqlPageFn pageLabel pageable sql params count =
  -- 1. Prepare variables
  do
    let (sizeI, pageI, skip, limit) = preparePaginationVariables pageable
    -- 2. Perform query
    logQuery sql params
    let action conn = query conn sql params
    entities <- runDB action
    -- 3. Constructor response
    let metadata =
          PageMetadata
            { size = sizeI
            , totalElements = count
            , totalPages = computeTotalPage count sizeI
            , number = pageI
            }
    return $ Page pageLabel metadata (concat entities)

createFindEntitiesInFn :: (RequestContextC s sc m, FromRow entity) => String -> U.UUID -> String -> [String] -> m [entity]
createFindEntitiesInFn entityName tenantUuid paramName params = do
  let sql = fromString $ f' "SELECT * FROM %s WHERE tenant_uuid = '%s' AND %s IN (%s)" [entityName, U.toString tenantUuid, paramName, generateQuestionMarks params]
  logQuery sql params
  let action conn = query conn sql params
  runDB action

createInsertFn :: (RequestContextC s sc m, ToRow entity) => String -> entity -> m Int64
createInsertFn entityName entity = do
  let sql = fromString $ f' "INSERT INTO %s VALUES (%s)" [entityName, generateQuestionMarks' entity]
  let params = entity
  logInsertAndUpdate sql params
  let action conn = execute conn sql params
  runDB action

createInsertWithoutTransactionFn :: (RequestContextC s sc m, ToRow entity) => String -> entity -> m Int64
createInsertWithoutTransactionFn entityName entity = do
  let sql = fromString $ f' "INSERT INTO %s VALUES (%s)" [entityName, generateQuestionMarks' entity]
  let params = entity
  logInsertAndUpdate sql params
  let action conn = execute conn sql params
  runDBImmediately action

createDeleteEntitiesFn :: RequestContextC s sc m => String -> m Int64
createDeleteEntitiesFn entityName = do
  let sql = f' "DELETE FROM %s" [entityName]
  logInfoI _CMP_DATABASE (trim sql)
  let action conn = execute_ conn (fromString sql)
  runDB action

createDeleteEntitiesByFn :: RequestContextC s sc m => String -> [(String, String)] -> m Int64
createDeleteEntitiesByFn entityName [] = createDeleteEntitiesFn entityName
createDeleteEntitiesByFn entityName queryParams = do
  let sql = fromString $ f' "DELETE FROM %s WHERE %s" [entityName, mapToDBQuerySql queryParams]
  let params = fmap snd queryParams
  logQuery sql params
  let action conn = execute conn sql params
  runDB action

createDeleteEntityWhereInFn :: RequestContextC s sc m => String -> String -> [String] -> m Int64
createDeleteEntityWhereInFn entityName key params = do
  let sql = fromString $ f' "DELETE FROM %s WHERE %s IN (%s)" [entityName, key, generateQuestionMarks params]
  logQuery sql params
  let action conn = execute conn sql params
  runDB action

createDeleteEntityByFn :: RequestContextC s sc m => String -> [(String, String)] -> m Int64
createDeleteEntityByFn entityName queryParams = do
  let sql = fromString $ f' "DELETE FROM %s WHERE %s" [entityName, mapToDBQuerySql queryParams]
  let params = fmap snd queryParams
  logQuery sql params
  let action conn = execute conn sql params
  runDB action

createCountFn :: RequestContextC s sc m => String -> m Int64
createCountFn entityName = do
  let sql = f' "SELECT COUNT(*) FROM %s" [entityName]
  logInfoI _CMP_DATABASE (trim sql)
  let action conn = query_ conn (fromString sql)
  result <- runDB action
  case result of
    [count] -> return . fromOnly $ count
    _ -> throwError $ GeneralServerError (f' "createCountFn: there are no selected rows or more than one" [])

createCountByFn :: (RequestContextC s sc m, ToRow q) => String -> String -> q -> m Int
createCountByFn entityName condition queryParams = do
  let sql = fromString $ f' "SELECT COUNT(*) FROM %s %s" [entityName, condition]
  let params = queryParams
  logQuery sql params
  let action conn = query conn sql params
  result <- runDB action
  case result of
    [count] -> return . fromOnly $ count
    _ -> return 0

createCountWithSqlFn :: RequestContextC s sc m => Query -> [String] -> m Int
createCountWithSqlFn sql params = do
  logQuery sql params
  let action conn = query conn sql params
  result <- runDB action
  case result of
    [count] -> return . fromOnly $ count
    _ -> return 0

createCountByWithComputedEntityFn :: (RequestContextC s sc m, ToRow q) => String -> String -> q -> m Int
createCountByWithComputedEntityFn withSelect condition queryParams = do
  let sql = fromString $ f' "WITH computed_entity AS (%s) SELECT COUNT(*) FROM computed_entity %s" [withSelect, condition]
  let params = queryParams
  logQuery sql params
  let action conn = query conn sql params
  result <- runDB action
  case result of
    [count] -> return . fromOnly $ count
    _ -> return 0

createSumByFn :: (RequestContextC s sc m, ToRow q) => String -> String -> String -> q -> m Int64
createSumByFn entityName field condition queryParams = do
  let sql = fromString $ f' "SELECT COALESCE(SUM(%s)::bigint, 0) FROM %s %s" [field, entityName, condition]
  let params = queryParams
  logQuery sql params
  let action conn = query conn sql params
  result <- runDB action
  case result of
    [count] -> return . fromOnly $ count
    _ -> return 0

generateQuestionMarks :: [a] -> String
generateQuestionMarks fields =
  let size = length fields
      generate :: Int -> String
      generate 0 = ""
      generate 1 = "?"
      generate 2 = "?,?"
      generate x = "?," ++ generate (x - 1)
   in f' "%s" [generate size]

generateQuestionMarks' :: ToRow entity => entity -> String
generateQuestionMarks' = generateQuestionMarks . fmap show . toRow

generateQuestionMarksForEntities :: ToRow entity => [entity] -> String
generateQuestionMarksForEntities entities =
  let oneRow entity = "(" ++ generateQuestionMarks' entity ++ ")"
   in L.intercalate "," . fmap oneRow $ entities

regex :: String -> String
regex query = ".*" ++ query ++ ".*"

regexM :: Maybe String -> String
regexM query = ".*" ++ fromMaybe "" query ++ ".*"

mapToDBQuerySql :: [(String, String)] -> String
mapToDBQuerySql [] = ""
mapToDBQuerySql [(queryParamKey, queryParamValue)] = queryParamKey ++ " = ? "
mapToDBQuerySql ((queryParamKey, queryParamValue) : xs) = queryParamKey ++ " = ? AND " ++ mapToDBQuerySql xs

mapToDBIdSql :: String -> Maybe String -> String
mapToDBIdSql entityName (Just _) = f' "and %s.id = ? " [entityName]
mapToDBIdSql _ Nothing = ""

mapToDBIdParams :: Maybe String -> [String]
mapToDBIdParams = maybeToList

toSortColumn :: String -> String
toSortColumn = filter isSafe . toSnake
  where
    isSafe c = CH.isAsciiLower c || CH.isDigit c || c == '_'

mapSort :: [Sort] -> String
mapSort [] = ""
mapSort xs = "ORDER BY " ++ createRecord xs
  where
    createRecord [] = ""
    createRecord [sort] = create sort
    createRecord (sort : xs) = create sort ++ ", " ++ createRecord xs
    create (Sort name order) =
      case order of
        Ascending -> f' "%s asc " [toSortColumn name]
        Descending -> f' "%s desc " [toSortColumn name]

mapSortWithPrefix :: String -> [Sort] -> String
mapSortWithPrefix _ [] = ""
mapSortWithPrefix prefix xs = "ORDER BY " ++ createRecord xs
  where
    createRecord [] = ""
    createRecord [sort] = create sort
    createRecord (sort : xs) = create sort ++ ", " ++ mapSort xs
    create (Sort name order) =
      case order of
        Ascending -> f' "%s.%s asc " [prefix, toSortColumn name]
        Descending -> f' "%s.%s desc " [prefix, toSortColumn name]

mapSortWithCustomMapping :: [Sort] -> [(String, String)] -> String
mapSortWithCustomMapping [] customMapping = ""
mapSortWithCustomMapping xs customMapping = "ORDER BY " ++ createRecord xs
  where
    createRecord [] = ""
    createRecord [sort] = create sort
    createRecord (sort : xs) = create sort ++ ", " ++ createRecord xs
    create (Sort name order) =
      let sanitize name =
            case L.find (\(cmName, value) -> cmName == name) customMapping of
              Just (cmName, cmValue) -> cmValue
              Nothing -> toSortColumn name
       in case order of
            Ascending -> f' "%s asc " [sanitize name]
            Descending -> f' "%s desc " [sanitize name]

preparePaginationVariables :: Pageable -> (Int, Int, Int, Int)
preparePaginationVariables pageable =
  let sizeI = abs . fromMaybe 20 $ pageable.size
      pageI = abs . fromMaybe 0 $ pageable.page
      skip = fromIntegral $ pageI * sizeI
      limit = fromIntegral sizeI
   in (sizeI, pageI, skip, limit)

computeTotalPage :: Int -> Int -> Int
computeTotalPage 0 0 = 0
computeTotalPage _ 0 = 1
computeTotalPage count size = ceiling $ fromIntegral count / fromIntegral size

tenantQueryUuid :: U.UUID -> (String, String)
tenantQueryUuid tenantUuid = ("tenant_uuid", U.toString tenantUuid)

tenantCondition :: String
tenantCondition = "WHERE tenant_uuid = ?"

workspaceVisibleCondition :: String
workspaceVisibleCondition = "(workspace_uuid IS NULL OR workspace_uuid = ?)"

workspaceExactCondition :: String
workspaceExactCondition = "workspace_uuid IS NOT DISTINCT FROM ?"

showAction :: Action -> String
showAction (Plain a) = BS.unpack . toByteString $ a
showAction (Escape a) = BS.unpack a
showAction (EscapeByteA a) = BS.unpack a
showAction (EscapeIdentifier a) = BS.unpack a
showAction (Many xs) = show . fmap showAction $ xs

isAndOperator :: Maybe String -> Bool
isAndOperator operator =
  operator == Just "" || operator == Just "and" || operator == Just "AND" || operator == Just "And"
