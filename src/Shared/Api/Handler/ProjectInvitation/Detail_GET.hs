module Shared.Api.Handler.ProjectInvitation.Detail_GET where

import Servant

import Shared.Api.Handler.Common
import Shared.Api.Handler.WizardCommon
import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationInfoJM ()
import Shared.Model.Context.TransactionState
import Shared.Service.Project.Invitation.ProjectInvitationService

type Detail_GET =
  Header "Host" String
    :> "project-invitations"
    :> Capture "hash" String
    :> Get '[SafeJSON] (Headers '[Header "x-trace-uuid" String] ProjectInvitationInfoDTO)

detail_GET :: WizardHandlerC s sm r rm => Maybe String -> String -> sm (Headers '[Header "x-trace-uuid" String] ProjectInvitationInfoDTO)
detail_GET mServerUrl hash =
  runInUnauthService mServerUrl NoTransaction $ addTraceUuidHeader =<< getProjectInvitationByHash hash
