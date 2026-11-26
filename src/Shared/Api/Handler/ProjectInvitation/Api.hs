module Shared.Api.Handler.ProjectInvitation.Api where

import Servant
import Servant.Swagger.Tags

import Shared.Api.Handler.ProjectInvitation.Detail_Accept_POST
import Shared.Api.Handler.ProjectInvitation.Detail_GET
import Shared.Api.Handler.WizardCommon

type ProjectInvitationAPI =
  Tags "Project Invitation"
    :> ( Detail_GET
           :<|> Detail_Accept_POST
       )

projectInvitationApi :: Proxy ProjectInvitationAPI
projectInvitationApi = Proxy

projectInvitationServer :: WizardHandlerC s sm r rm => ServerT ProjectInvitationAPI sm
projectInvitationServer = detail_GET :<|> detail_accept_POST
