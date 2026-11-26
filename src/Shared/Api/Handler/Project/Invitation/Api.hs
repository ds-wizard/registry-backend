module Shared.Api.Handler.Project.Invitation.Api where

import Servant
import Servant.Swagger.Tags

import Shared.Api.Handler.Project.Invitation.Detail_Resend_POST
import Shared.Api.Handler.WizardCommon

type InvitationAPI =
  Tags "Project Invitation"
    :> Detail_Resend_POST

invitationApi :: Proxy InvitationAPI
invitationApi = Proxy

invitationServer :: WizardHandlerC s sm r rm => ServerT InvitationAPI sm
invitationServer = detail_resend_POST
