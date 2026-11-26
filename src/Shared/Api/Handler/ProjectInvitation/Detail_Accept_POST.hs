module Shared.Api.Handler.ProjectInvitation.Detail_Accept_POST where

import Servant

import Shared.Api.Handler.Common
import Shared.Api.Handler.WizardCommon
import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptDTO
import Shared.Api.Resource.Project.Invitation.ProjectInvitationAcceptJM ()
import Shared.Model.Context.TransactionState
import Shared.Service.Project.Invitation.ProjectInvitationService

type Detail_Accept_POST =
  Header "Authorization" String
    :> Header "Host" String
    :> "project-invitations"
    :> Capture "hash" String
    :> "accept"
    :> Verb 'POST 200 '[SafeJSON] (Headers '[Header "x-trace-uuid" String] ProjectInvitationAcceptDTO)

detail_accept_POST
  :: WizardHandlerC s sm r rm
  => Maybe String
  -> Maybe String
  -> String
  -> sm (Headers '[Header "x-trace-uuid" String] ProjectInvitationAcceptDTO)
detail_accept_POST mTokenHeader mServerUrl hash =
  getAuthServiceExecutor mTokenHeader mServerUrl $ \runInAuthService ->
    runInAuthService Transactional $ addTraceUuidHeader =<< acceptProjectInvitation hash
