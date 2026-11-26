module Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoJM where

import Data.Aeson

import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoDTO
import Shared.Model.Project.Invitation.ProjectInvitationState
import Shared.Util.Aeson

instance FromJSON ProjectInvitationInfoDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectInvitationInfoDTO where
  toJSON = genericToJSON jsonOptions

instance FromJSON ProjectInvitationInviterDTO where
  parseJSON = genericParseJSON jsonOptions

instance ToJSON ProjectInvitationInviterDTO where
  toJSON = genericToJSON jsonOptions

instance FromJSON ProjectInvitationState

instance ToJSON ProjectInvitationState
