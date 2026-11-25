module Shared.Service.KnowledgeModel.Editor.Event.EditorEventPrefillValidation where

import qualified Data.Map.Strict as M
import qualified Data.UUID as U

import Shared.Localization.Messages.KnowledgeModel.Public
import Shared.Model.KnowledgeModel.Event.KnowledgeModelEvent
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelEntityKind
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Model.KnowledgeModel.KnowledgeModelUtil
import Shared.Model.Localization.LocaleRecord
import Shared.Service.KnowledgeModel.Editor.Event.EditorEventStructureValidation

validateEventPrefill :: KnowledgeModel -> KnowledgeModel -> KnowledgeModelEvent -> [(String, LocaleRecord)]
validateEventPrefill km nextKm event =
  filter (`notElem` getPrefillErrors km event.entityUuid) (getPrefillErrors nextKm event.entityUuid)

getPrefillErrors :: KnowledgeModel -> U.UUID -> [(String, LocaleRecord)]
getPrefillErrors km uuid =
  case M.lookup uuid (getQuestionsM km) of
    Just question -> maybe [] (fmap ((,) "content.prefill") . prefillErrors km question) (getPrefill question)
    Nothing -> []

prefillErrors :: KnowledgeModel -> Question -> QuestionPrefill -> [LocaleRecord]
prefillErrors km question prefill
  | not (isPrefillTarget question) = [_ERROR_VALIDATION__KM_EVENT_PREFILL_UNSUPPORTED_TARGET]
  | otherwise = maybe [absenceError sourceUuid [QuestionEntityKind]] (sourceErrors km question) mSource ++ chainErrors km question
  where
    sourceUuid = prefill.sourceQuestionUuid
    mSource = M.lookup sourceUuid (getQuestionsM km)

sourceErrors :: KnowledgeModel -> Question -> Question -> [LocaleRecord]
sourceErrors km question source
  | not (isPrefillSource source) = [_ERROR_VALIDATION__KM_EVENT_PREFILL_INVALID_SOURCE sourceUuid]
  | not (isInPrefillScope km question source) = [_ERROR_VALIDATION__KM_EVENT_PREFILL_OUT_OF_SCOPE sourceUuid]
  | isPrefilledIntegration source = [_ERROR_VALIDATION__KM_EVENT_PREFILL_CHAIN sourceUuid]
  | otherwise = []
  where
    sourceUuid = U.toString (getUuid source)

chainErrors :: KnowledgeModel -> Question -> [LocaleRecord]
chainErrors km question
  | isPrefilledIntegration question && any (isPrefilledFrom (getUuid question)) (getQuestionsL km) =
      [_ERROR_VALIDATION__KM_EVENT_PREFILL_CHAIN (U.toString (getUuid question))]
  | otherwise = []

isInPrefillScope :: KnowledgeModel -> Question -> Question -> Bool
isInPrefillScope km question source = getUuid question /= getUuid source && maybe False reachesContainer (prefillContainer parentMap source)
  where
    parentMap = makeParentMap km
    reachesContainer container =
      case break (== container) (getAncestorUuids parentMap (getUuid question)) of
        (between, _ : _) -> not (any (isItListQuestion km) between)
        _ -> False

prefillContainer :: KMParentMap -> Question -> Maybe U.UUID
prefillContainer _ (ListQuestion' source) = Just source.uuid
prefillContainer parentMap source = M.lookup (getUuid source) parentMap
