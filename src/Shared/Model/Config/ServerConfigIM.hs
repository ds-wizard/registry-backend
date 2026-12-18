module Shared.Model.Config.ServerConfigIM where

import Control.Monad (when)
import Control.Monad.Reader (liftIO)
import qualified Crypto.PubKey.RSA as RSA
import qualified Data.ByteString.Char8 as BS
import System.Environment (lookupEnv)
import System.Exit (die)
import Text.Read (readEither)

import Shared.Constant.DummyRsaPrivateKey
import Shared.Localization.Messages.Internal
import Shared.Model.Config.ServerConfig
import Shared.Util.Crypto
import Shared.Util.String

-- The prefix keeps a second database in the same config (Analytics' reporting database)
-- off the DATABASE_* variables that configure the operational one.
applyDatabaseEnv prefix serverConfig =
  applyEnvVariables
    serverConfig
    [ \c -> applyStringEnvVariable (prefix ++ "DATABASE_CONNECTION_STRING") c.connectionString (\x -> c {connectionString = x})
    , \c -> applyEnvVariable (prefix ++ "DATABASE_STRIPE_SIZE") c.stripeSize (\x -> c {stripeSize = x})
    , \c -> applyEnvVariable (prefix ++ "DATABASE_CONNECTION_TIMEOUT") c.connectionTimeout (\x -> c {connectionTimeout = x})
    , \c -> applyEnvVariable (prefix ++ "DATABASE_MAX_CONNECTIONS") c.maxConnections (\x -> c {maxConnections = x})
    , \c -> applyEnvVariable (prefix ++ "DATABASE_USE_DEV_MIGRATION") c.useDevMigration (\x -> c {useDevMigration = x})
    ]

instance FromEnv ServerConfigDatabase where
  applyEnv = applyDatabaseEnv ""

instance FromEnv ServerConfigDatabaseVacuumCleaner where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyEnvVariable "DATABASE_VACUUM_CLEANER_ENABLED" c.enabled (\x -> c {enabled = x} :: ServerConfigDatabaseVacuumCleaner)
      , \c -> applyStringEnvVariable "DATABASE_VACUUM_CLEANER_CRON" c.cron (\x -> c {cron = x} :: ServerConfigDatabaseVacuumCleaner)
      , \c -> applyEnvVariable "DATABASE_VACUUM_CLEANER_TABLES" c.tables (\x -> c {tables = x} :: ServerConfigDatabaseVacuumCleaner)
      ]

instance FromEnv ServerConfigS3 where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyStringEnvVariable "S3_URL" c.url (\x -> c {url = x} :: ServerConfigS3)
      , \c -> applyStringEnvVariable "S3_USERNAME" c.username (\x -> c {username = x})
      , \c -> applyStringEnvVariable "S3_PASSWORD" c.password (\x -> c {password = x})
      , \c -> applyStringEnvVariable "S3_BUCKET" c.bucket (\x -> c {bucket = x})
      , \c -> applyMaybeStringEnvVariable "S3_REGION" c.region (\x -> c {region = x})
      ]

instance FromEnv ServerConfigAws where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyStringEnvVariable "AWS_AWS_ACCESS_KEY_ID" c.awsAccessKeyId (\x -> c {awsAccessKeyId = x} :: ServerConfigAws)
      , \c -> applyStringEnvVariable "AWS_AWS_SECRET_ACCESS_KEY" c.awsSecretAccessKey (\x -> c {awsSecretAccessKey = x} :: ServerConfigAws)
      , \c -> applyStringEnvVariable "AWS_AWS_REGION" c.awsRegion (\x -> c {awsRegion = x} :: ServerConfigAws)
      , \c -> applyStringEnvVariable "AWS_AWS_ROLE" c.awsRole (\x -> c {awsRole = x} :: ServerConfigAws)
      ]

instance FromEnv ServerConfigSentry where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyEnvVariable "SENTRY_ENABLED" c.enabled (\x -> c {enabled = x} :: ServerConfigSentry)
      , \c -> applyStringEnvVariable "SENTRY_DSN" c.dsn (\x -> c {dsn = x})
      , \c -> applyStringEnvVariable "SENTRY_ENVIRONMENT" c.environment (\x -> c {environment = x} :: ServerConfigSentry)
      ]

instance FromEnv ServerConfigLogging where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyEnvVariable "LOGGING_LEVEL" c.level (\x -> c {level = x})
      , \c -> applyEnvVariable "LOGGING_HTTP_CLIENT_DEBUG" c.httpClientDebug (\x -> c {httpClientDebug = x})
      , \c -> applyEnvVariable "LOGGING_WEBSOCKET_DEBUG" c.websocketDebug (\x -> c {websocketDebug = x})
      ]

instance FromEnv ServerConfigMultiTenancy where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyEnvVariable "MULTI_TENANCY_ENABLED" c.enabled (\x -> c {enabled = x} :: ServerConfigMultiTenancy)
      , \c -> applyMaybeStringEnvVariable "MULTI_TENANCY_DOMAIN" c.domain (\x -> c {domain = x})
      , \c -> applyEnvVariable "MULTI_TENANCY_PUBLIC_REGISTRATION_ENABLED" c.publicRegistrationEnabled (\x -> c {publicRegistrationEnabled = x})
      ]

instance FromEnv ServerConfigPersistentCommand where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyEnvVariable "PERSISTENT_COMMAND_LISTENER_JOB_ENABLED" c.listenerJob.enabled (\x -> c {listenerJob = c.listenerJob {enabled = x}} :: ServerConfigPersistentCommand)
      , \c -> applyEnvVariable "PERSISTENT_COMMAND_RETRY_JOB_ENABLED" c.retryJob.enabled (\x -> c {retryJob = c.retryJob {enabled = x}} :: ServerConfigPersistentCommand)
      , \c -> applyStringEnvVariable "PERSISTENT_COMMAND_RETRY_JOB_CRON" c.retryJob.cron (\x -> c {retryJob = c.retryJob {cron = x}} :: ServerConfigPersistentCommand)
      , \c -> applyEnvVariable "PERSISTENT_COMMAND_RETRY_LAMBDA_JOB_ENABLED" c.retryLambdaJob.enabled (\x -> c {retryLambdaJob = c.retryLambdaJob {enabled = x}} :: ServerConfigPersistentCommand)
      , \c -> applyStringEnvVariable "PERSISTENT_COMMAND_RETRY_LAMBDA_JOB_CRON" c.retryLambdaJob.cron (\x -> c {retryLambdaJob = c.retryLambdaJob {cron = x}} :: ServerConfigPersistentCommand)
      ]

instance FromEnv ServerConfigAuditLog where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyEnvVariable "EVENT_BRIDGE_PUBLISHING_ENABLED" c.eventBridgePublishingEnabled (\x -> c {eventBridgePublishingEnabled = x} :: ServerConfigAuditLog)
      ]

instance FromEnv ServerConfigUserEmailLink where
  applyEnv serverConfig =
    applyEnvVariables
      serverConfig
      [ \c -> applyEnvVariable "USER_EMAIL_LINK_CLEAN_ENABLED" c.clean.enabled (\x -> c {clean = c.clean {enabled = x}} :: ServerConfigUserEmailLink)
      , \c -> applyStringEnvVariable "USER_EMAIL_LINK_CLEAN_CRON" c.clean.cron (\x -> c {clean = c.clean {cron = x}} :: ServerConfigUserEmailLink)
      ]

-- --------------------------------------------------------------------------------------------------------------
-- --------------------------------------------------------------------------------------------------------------
class FromEnv config where
  applyEnv :: config -> IO config

applyEnvVariables :: serverConfig -> [serverConfig -> IO serverConfig] -> IO serverConfig
applyEnvVariables serverConfig =
  foldl
    ( \scIO fn -> do
        sc <- scIO
        fn sc
    )
    (return serverConfig)

applyStringEnvVariable :: String -> String -> (String -> serverConfig) -> IO serverConfig
applyStringEnvVariable envVariableName oldValue updateFn = do
  envVariable <- liftIO $ lookupEnv envVariableName
  case envVariable of
    Just envVariable -> do
      print $ f' "Config: Applying env variable %s" [envVariableName]
      return . updateFn $ envVariable
    Nothing -> return $ updateFn oldValue

applyEnvVariable :: Read value => String -> value -> (value -> serverConfig) -> IO serverConfig
applyEnvVariable envVariableName oldValue updateFn = do
  envVariable <- liftIO $ lookupEnv envVariableName
  case envVariable of
    Just envVariableS ->
      case readEither envVariableS of
        Right envVariable -> do
          print $ f' "Config: Applying env variable %s" [envVariableName]
          return . updateFn $ envVariable
        Left _ -> do
          print $ f' "Config: Failed to decode env variable '%s'" [envVariableName]
          return $ updateFn oldValue
    Nothing -> return $ updateFn oldValue

applyMaybeStringEnvVariable :: String -> Maybe String -> (Maybe String -> serverConfig) -> IO serverConfig
applyMaybeStringEnvVariable envVariableName oldValue updateFn = do
  envVariable <- liftIO $ lookupEnv envVariableName
  case envVariable of
    Just envVariable -> do
      print $ f' "Config: Applying env variable %s" [envVariableName]
      return . updateFn . Just $ envVariable
    Nothing -> return $ updateFn oldValue

applyRSAPrivateKeyEnvVariable :: String -> RSA.PrivateKey -> (RSA.PrivateKey -> serverConfig) -> IO serverConfig
applyRSAPrivateKeyEnvVariable envVariableName oldValue updateFn = do
  envVariable <- liftIO $ lookupEnv envVariableName
  case envVariable of
    Just envVariable ->
      case readRSAPrivateKey . BS.pack $ envVariable of
        Just privateKey -> do
          print $ f' "Config: Applying env variable %s" [envVariableName]
          return . updateFn $ privateKey
        Nothing -> die (f' "Config: %s" [_ERROR_SERVICE_CONFIG__VALIDATION_ENV_RSA_PRIVATE_KEY_FORMAT envVariableName])
    Nothing -> return $ updateFn oldValue

warnTestRsaPrivateKey :: RSA.PrivateKey -> IO ()
warnTestRsaPrivateKey privateKey =
  when (isTestRsaPrivateKey privateKey) (print $ f' "Config: Warning: %s" [_WARNING_SERVICE_CONFIG__TEST_RSA_PRIVATE_KEY])
