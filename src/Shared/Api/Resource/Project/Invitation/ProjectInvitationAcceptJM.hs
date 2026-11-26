module Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptJM where

import Data.Aeson

import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptDTO
import Shared.Util.Aeson

instance FromJSON ProjectInvitationAcceptDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectInvitationAcceptDTO where
  toJSON = genericToJSON jsonOptions
