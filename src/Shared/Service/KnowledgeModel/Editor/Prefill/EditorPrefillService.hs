module Shared.Service.KnowledgeModel.Editor.Prefill.EditorPrefillService where

import Control.Monad.Except (MonadError, throwError)
import Control.Monad.Reader (liftIO)
import Data.Aeson
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import qualified Data.UUID as U

import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultDTO
import Shared.Constant.Project
import Shared.Localization.Messages.KnowledgeModel.Public (_ERROR_VALIDATION__KM_EVENT_PREFILL_UNSUPPORTED_TARGET)
import Shared.Localization.Messages.WizardPublic (_ERROR_VALIDATION__QUESTION_ABSENCE, _WARNING_PREFILL__TOO_MANY_ITEMS)
import Shared.Model.Context.WizardRequestContext
import Shared.Model.Error.Error
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Model.KnowledgeModel.KnowledgeModelUtil
import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Model.Project.ProjectReply
import Shared.Service.KnowledgeModel.Editor.EditorAcl
import Shared.Service.KnowledgeModel.Editor.EditorUtil
import Shared.Service.Project.Prefill.PrefillInterpreter
import Shared.Service.Project.Prefill.PrefillRenderer
import Shared.Util.List (headSafe)
import Shared.Util.Uuid

testEditorPrefill :: WizardRequestContextC s m => U.UUID -> KnowledgeModelEditorPrefillTestRequestDTO -> m KnowledgeModelEditorPrefillTestResultDTO
testEditorPrefill editorUuid reqDto = do
  checkPermissionToEditor editorUuid
  (_, km) <- findEditorKnowledgeModel editorUuid []
  question <- findPrefillTestQuestion km reqDto.questionUuid
  output <- liftIO $ renderPrefillTemplate reqDto.template reqDto.item
  (value, warnings) <- liftIO $ toPrefillTestValue projectEventBatchLimit (interpretPrefill km question output)
  return KnowledgeModelEditorPrefillTestResultDTO {output = either (const Nothing) Just output, value = value, warnings = warnings}

findPrefillTestQuestion :: MonadError AppError m => KnowledgeModel -> U.UUID -> m Question
findPrefillTestQuestion km questionUuid =
  case M.lookup questionUuid (getQuestionsM km) of
    Just question
      | isPrefillTarget question -> return question
      | otherwise -> throwError . UserError $ _ERROR_VALIDATION__KM_EVENT_PREFILL_UNSUPPORTED_TARGET
    Nothing -> throwError . UserError $ _ERROR_VALIDATION__QUESTION_ABSENCE

renderPrefillTemplate :: String -> Value -> IO (Either String String)
renderPrefillTemplate template item = fromMaybe (Left "No output") . headSafe <$> renderPrefillTemplates [template] item

toPrefillTestValue :: Int -> PrefillOutcome -> IO (Maybe ReplyValue, [LocaleRecord])
toPrefillTestValue _ (PrefillValue value warnings) = return (Just value, warnings)
toPrefillTestValue limit (PrefillItems elements) = do
  uuids <- traverse (const generateUuid) (take limit elements)
  return (Just (ItemListReply uuids), [_WARNING_PREFILL__TOO_MANY_ITEMS limit | length elements > limit])
toPrefillTestValue _ (PrefillFailure warnings) = return (Nothing, warnings)
toPrefillTestValue _ PrefillEmpty = return (Nothing, [])
