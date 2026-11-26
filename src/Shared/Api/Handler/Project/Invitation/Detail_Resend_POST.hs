module Shared.Api.Handler.Project.Invitation.Detail_Resend_POST where

import qualified Data.UUID as U
import Servant

import Shared.Api.Handler.Common
import Shared.Api.Handler.WizardCommon
import Shared.Model.Context.TransactionState
import Shared.Service.Project.Invitation.ProjectInvitationService

type Detail_Resend_POST =
  Header "Authorization" String
    :> Header "Host" String
    :> "projects"
    :> Capture "projectUuid" U.UUID
    :> "invitations"
    :> Capture "invitationUuid" U.UUID
    :> "resend"
    :> Verb POST 204 '[SafeJSON] (Headers '[Header "x-trace-uuid" String] NoContent)

detail_resend_POST
  :: WizardHandlerC s sm r rm
  => Maybe String
  -> Maybe String
  -> U.UUID
  -> U.UUID
  -> sm (Headers '[Header "x-trace-uuid" String] NoContent)
detail_resend_POST mTokenHeader mServerUrl projectUuid invitationUuid =
  getAuthServiceExecutor mTokenHeader mServerUrl $ \runInAuthService ->
    runInAuthService Transactional $
      addTraceUuidHeader =<< do
        resendProjectInvitation projectUuid invitationUuid
        return NoContent
