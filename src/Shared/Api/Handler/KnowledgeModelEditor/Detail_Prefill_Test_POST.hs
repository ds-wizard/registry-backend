module Shared.Api.Handler.KnowledgeModelEditor.Detail_Prefill_Test_POST where

import qualified Data.UUID as U
import Servant

import Shared.Api.Handler.Common
import Shared.Api.Handler.WizardCommon
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestJM ()
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultJM ()
import Shared.Model.Context.TransactionState
import Shared.Service.KnowledgeModel.Editor.Prefill.EditorPrefillService

type Detail_Prefill_Test_POST =
  Header "Authorization" String
    :> Header "Host" String
    :> ReqBody '[SafeJSON] KnowledgeModelEditorPrefillTestRequestDTO
    :> "knowledge-model-editors"
    :> Capture "uuid" U.UUID
    :> "prefill"
    :> "test"
    :> Post '[SafeJSON] (Headers '[Header "x-trace-uuid" String] KnowledgeModelEditorPrefillTestResultDTO)

detail_prefill_test_POST
  :: WizardHandlerC s sm r rm
  => Maybe String
  -> Maybe String
  -> KnowledgeModelEditorPrefillTestRequestDTO
  -> U.UUID
  -> sm (Headers '[Header "x-trace-uuid" String] KnowledgeModelEditorPrefillTestResultDTO)
detail_prefill_test_POST mTokenHeader mServerUrl reqDto uuid =
  getAuthServiceExecutor mTokenHeader mServerUrl $ \runInAuthService ->
    runInAuthService Transactional $ addTraceUuidHeader =<< testEditorPrefill uuid reqDto
