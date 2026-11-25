module Shared.Api.Handler.Project.Detail_Prefill_POST where

import qualified Data.UUID as U
import Servant

import Shared.Api.Handler.Common
import Shared.Api.Handler.WizardCommon
import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillJM ()
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestJM ()
import Shared.Model.Context.TransactionState
import Shared.Service.Project.Prefill.ProjectPrefillService

type Detail_Prefill_POST =
  Header "Authorization" String
    :> Header "Host" String
    :> ReqBody '[SafeJSON] ProjectPrefillRequestDTO
    :> "projects"
    :> Capture "uuid" U.UUID
    :> "prefill"
    :> Post '[SafeJSON] (Headers '[Header "x-trace-uuid" String] ProjectPrefillDTO)

detail_prefill_POST
  :: WizardHandlerC s sm r rm
  => Maybe String
  -> Maybe String
  -> ProjectPrefillRequestDTO
  -> U.UUID
  -> sm (Headers '[Header "x-trace-uuid" String] ProjectPrefillDTO)
detail_prefill_POST mTokenHeader mServerUrl reqDto uuid =
  getMaybeAuthServiceExecutor mTokenHeader mServerUrl $ \runInAuthService ->
    runInAuthService NoTransaction $ addTraceUuidHeader =<< computeProjectPrefill uuid reqDto
