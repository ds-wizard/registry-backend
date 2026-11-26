module Shared.Api.Resource.Project.Invitation.ProjectInvitationJM where

import Data.Aeson

import Shared.Api.Resource.Project.Invitation.ProjectInvitationDTO
import Shared.Api.Resource.User.UserSuggestionJM ()
import Shared.Util.Aeson

instance FromJSON ProjectInvitationDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectInvitationDTO where
  toJSON = genericToJSON jsonOptions
