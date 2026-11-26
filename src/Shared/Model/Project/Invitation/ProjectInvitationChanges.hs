module Shared.Model.Project.Invitation.ProjectInvitationChanges where

import GHC.Generics

import Shared.Model.Project.Invitation.ProjectInvitation

data ProjectInvitationChanges = ProjectInvitationChanges
  { added :: [ProjectInvitation]
  , changed :: [ProjectInvitation]
  , removed :: [ProjectInvitation]
  }
  deriving (Generic, Eq, Show)
