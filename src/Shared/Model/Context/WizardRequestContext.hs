module Shared.Model.Context.WizardRequestContext where

import Control.Concurrent.MVar (MVar)
import qualified Data.Map.Strict as M
import qualified Data.UUID as U
import Database.PostgreSQL.Simple (Connection)
import GHC.Records
import Network.HTTP.Client (Manager)
import Servant.Client (ClientEnv)

import Shared.Api.Resource.User.UserDTO
import Shared.Model.AuditLog.AuditLogSource
import Shared.Model.Automation.AutomationEvent
import Shared.Model.Automation.AutomationHook
import Shared.Model.Cache.ServerCache
import Shared.Model.Config.WizardServerConfig
import Shared.Model.Context.ProgressReporter
import Shared.Model.Context.RequestContext
import Shared.Model.Context.Scope
import Shared.Model.Mcp.McpTool
import Shared.Model.Tenant.Limit.TenantLimitBundleChange
import Shared.Model.User.RoleSimple
import Shared.Model.Websocket.WebsocketRegistry

class
  ( RequestContextType context ServerConfig
  , HasField "currentUser'" context (Maybe UserDTO)
  , HasField "identityEmail'" context (Maybe String)
  , HasField "cache'" context ServerCache
  , HasField "registryClient'" context ClientEnv
  , HasField "restrictedHttpClientManager'" context Manager
  , HasField "shutdownFlag'" context (MVar ())
  , HasField "scope'" context Scope
  , HasField "tenantMultiWorkspace'" context Bool
  , HasField "workspaceRoles'" context (M.Map U.UUID RoleSimple)
  , HasField "auditLogEnabled'" context Bool
  , HasField "auditLogSource'" context AuditLogSource
  , HasField "websocketRegistry'" context WebsocketRegistry
  , HasField "nodeUuid'" context U.UUID
  , HasField "progressReporter'" context ProgressReporter
  , HasField "workspaceRolePermissions'" context [String]
  ) =>
  WizardRequestContextType context
  where
  setTenantUuid :: U.UUID -> context -> context
  setCurrentUser :: Maybe UserDTO -> context -> context
  setTraceUuid :: U.UUID -> context -> context
  setDbConnection :: Maybe Connection -> context -> context
  setAuditLogSource :: AuditLogSource -> context -> context
  setScope :: Scope -> context -> context
  setProgressReporter :: ProgressReporter -> context -> context

class (RequestContextC context ServerConfig m, WizardRequestContextType context) => WizardRequestContextC context m | m -> context where
  runRequestContextWithRequestContext :: m a -> context -> IO (Either String a)
  findTenantLimits :: U.UUID -> m TenantLimitBundleChange
  emitEvent :: AutomationEvent -> m ()
  runAutomationHook :: AutomationHook -> m AutomationHookDecision
  checkMcpToolAvailable :: McpTool m -> m ()
