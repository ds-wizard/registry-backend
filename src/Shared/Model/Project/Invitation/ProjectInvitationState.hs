module Shared.Model.Project.Invitation.ProjectInvitationState where

import GHC.Generics

data ProjectInvitationState
  = ValidProjectInvitationState
  | ExpiredProjectInvitationState
  | DisabledProjectInvitationState
  deriving (Show, Eq, Generic, Read)
