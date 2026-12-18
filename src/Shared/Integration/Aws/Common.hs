module Shared.Integration.Aws.Common where

import qualified Amazonka as AWS
import qualified Amazonka.Auth as AWSAuth
import Control.Concurrent (killThread)
import Control.Exception (catch)
import Control.Monad.Reader (ask, liftIO)
import Control.Monad.Trans.Resource (ResourceT)
import qualified Data.ByteString.Char8 as BS
import Data.Functor.Identity (Identity (..), runIdentity)
import Data.IORef (readIORef)
import Data.Int
import qualified Data.Text as T
import Data.Time
import Data.Time.Clock.POSIX
import Network.HTTP.Client (Manager, managerModifyRequest, newManager)
import Network.HTTP.Client.TLS (tlsManagerSettings)

import Shared.Integration.Http.Common.HttpClientFactory (redactSensitiveHeaders)
import Shared.Model.Config.ServerConfig
import Shared.Model.Context.RequestContext

runAwsRequest :: String -> String -> String -> (AWSAuth.Env -> ResourceT IO response) -> IO response
runAwsRequest awsAccessKeyId awsSecretAccessKey awsRegion function = do
  manager <- newManager tlsManagerSettings {managerModifyRequest = return . redactSensitiveHeaders}
  envWithoutRegion <- AWS.newEnvFromManager manager (awsCredentials awsAccessKeyId awsSecretAccessKey)
  let env = envWithoutRegion {AWS.region = AWS.Region' (T.pack awsRegion)}
  AWS.runResourceT (function env)

awsCredentials :: String -> String -> AWS.EnvNoAuth -> IO AWS.Env
awsCredentials "" _ = awsDefaultCredentials
awsCredentials awsAccessKeyId awsSecretAccessKey =
  return . AWSAuth.fromKeys (AWSAuth.AccessKey $ BS.pack awsAccessKeyId) (AWSAuth.SecretKey $ BS.pack awsSecretAccessKey)

awsDefaultCredentials :: AWS.EnvNoAuth -> IO AWS.Env
awsDefaultCredentials env = do
  envWithAuth <- foldr1 orElse [AWSAuth.fromKeysEnv env, AWSAuth.fromFileEnv env, AWSAuth.fromContainerEnv env]
  authEnv <- withoutRefresh (runIdentity envWithAuth.auth)
  return envWithAuth {AWS.auth = Identity (AWS.Auth authEnv)}
  where
    orElse provider next = provider `catch` \(_ :: AWSAuth.AuthError) -> next
    withoutRefresh (AWS.Ref thread ref) = readIORef ref <* killThread thread
    withoutRefresh (AWS.Auth authEnv) = return authEnv

discoverAwsAuth :: Manager -> IO AWS.AuthEnv
discoverAwsAuth manager = do
  env <- AWS.newEnvFromManager manager awsDefaultCredentials
  AWSAuth.withAuth (runIdentity env.auth) return

runAwsRequestWithContext :: RequestContextC s sc m => (AWSAuth.Env -> ResourceT IO response) -> m response
runAwsRequestWithContext function = do
  context <- ask
  liftIO $
    runAwsRequest
      context.serverConfig'.aws'.awsAccessKeyId
      context.serverConfig'.aws'.awsSecretAccessKey
      context.serverConfig'.aws'.awsRegion
      function

utcTimeToAwsTime :: UTCTime -> Int64
utcTimeToAwsTime = floor . (1000 *) . nominalDiffTimeToSeconds . utcTimeToPOSIXSeconds
