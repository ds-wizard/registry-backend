module Shared.Model.Project.Invitation.ProjectInvitation where

import Data.Time
import qualified Data.UUID as U
import GHC.Generics

data ProjectInvitation = ProjectInvitation
  { uuid :: U.UUID
  , projectUuid :: U.UUID
  , email :: String
  , perms :: [String]
  , hash :: String
  , invitedBy :: Maybe U.UUID
  , expiresAt :: UTCTime
  , createdAt :: UTCTime
  , updatedAt :: UTCTime
  , tenantUuid :: U.UUID
  }
  deriving (Generic, Eq, Show)
