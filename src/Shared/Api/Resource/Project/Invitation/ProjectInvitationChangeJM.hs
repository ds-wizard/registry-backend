module Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeJM where

import Data.Aeson

import Shared.Api.Resource.Project.Invitation.ProjectInvitationChangeDTO
import Shared.Util.Aeson
import Shared.Util.JsonSchema

instance FromJSON ProjectInvitationChangeDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectInvitationChangeDTO where
  toJSON = genericToJSON jsonOptions

instance JsonSchema ProjectInvitationChangeDTO where
  jsonSchema = genericJsonSchema jsonOptions
