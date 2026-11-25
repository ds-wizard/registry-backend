module Shared.Database.Migration.Development.KnowledgeModel.Data.Editor.KnowledgeModelEditorPrefills where

import Data.Aeson
import qualified Data.UUID as U

import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestRequestDTO
import Shared.Api.Resource.KnowledgeModel.Editor.KnowledgeModelEditorPrefillTestResultDTO
import Shared.Constant.Project
import Shared.Database.Migration.Development.KnowledgeModel.Data.AnswersAndFollowUpQuestions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Editor.KnowledgeModelEditors
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Database.Migration.Development.Tenant.Data.WizardTenants
import Shared.Localization.Messages.WizardPublic
import Shared.Model.KnowledgeModel.Editor.KnowledgeModelEditorEvent
import Shared.Model.KnowledgeModel.Editor.KnowledgeModelEditorList
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Project.ProjectReply
import Shared.Model.Tenant.Tenant
import Shared.Service.KnowledgeModel.Editor.EditorMapper

amsterdamKnowledgeModelEditorPrefillEvents :: [KnowledgeModelEditorEvent]
amsterdamKnowledgeModelEditorPrefillEvents = fmap (toKnowledgeModelEditorEvent amsterdamKnowledgeModelEditorList.uuid defaultTenant.uuid) chapterPrefillEvents

amsterdamPrefillTestEvents :: [KnowledgeModelEditorEvent]
amsterdamPrefillTestEvents = fmap (toKnowledgeModelEditorEvent amsterdamKnowledgeModelEditorList.uuid defaultTenant.uuid) [a_km1_ch2_q4, a_km1_ch3_q13, a_km1_ch3_q14]

amsterdamPrefillTest :: KnowledgeModelEditorPrefillTestRequestDTO
amsterdamPrefillTest =
  KnowledgeModelEditorPrefillTestRequestDTO
    { questionUuid = question1.uuid
    , template = "{{ item.orcid }}"
    , item = object ["name" .= ("Jane Doe" :: String), "orcid" .= ("0000-0002-1825-0097" :: String)]
    }

amsterdamPrefillTestResult :: KnowledgeModelEditorPrefillTestResultDTO
amsterdamPrefillTestResult =
  KnowledgeModelEditorPrefillTestResultDTO
    { output = Just "0000-0002-1825-0097"
    , value = Just (StringReply "0000-0002-1825-0097")
    , warnings = []
    }

amsterdamOptionsPrefillTest :: KnowledgeModelEditorPrefillTestRequestDTO
amsterdamOptionsPrefillTest =
  KnowledgeModelEditorPrefillTestRequestDTO
    { questionUuid = question2.uuid
    , template = "{{ item.id }}"
    , item = object ["id" .= q2_answerNo.uuid]
    }

amsterdamOptionsPrefillTestResult :: KnowledgeModelEditorPrefillTestResultDTO
amsterdamOptionsPrefillTestResult =
  KnowledgeModelEditorPrefillTestResultDTO
    { output = Just (U.toString q2_answerNo.uuid)
    , value = Just (AnswerReply q2_answerNo.uuid)
    , warnings = []
    }

amsterdamUnknownAnswerPrefillTest :: KnowledgeModelEditorPrefillTestRequestDTO
amsterdamUnknownAnswerPrefillTest =
  KnowledgeModelEditorPrefillTestRequestDTO
    { questionUuid = question2.uuid
    , template = "{{ item.name }}"
    , item = object ["name" .= ("Jane Doe" :: String)]
    }

amsterdamUnknownAnswerPrefillTestResult :: KnowledgeModelEditorPrefillTestResultDTO
amsterdamUnknownAnswerPrefillTestResult =
  KnowledgeModelEditorPrefillTestResultDTO
    { output = Just "Jane Doe"
    , value = Nothing
    , warnings = [_WARNING_PREFILL__UNKNOWN_ANSWER "Jane Doe" question2.title]
    }

amsterdamListPrefillTest :: KnowledgeModelEditorPrefillTestRequestDTO
amsterdamListPrefillTest =
  KnowledgeModelEditorPrefillTestRequestDTO
    { questionUuid = question4.uuid
    , template = "[\"{{ item.first }}\", \"{{ item.second }}\"]"
    , item = object ["first" .= ("Alice" :: String), "second" .= ("Bob" :: String)]
    }

amsterdamTooManyItemsPrefillTest :: KnowledgeModelEditorPrefillTestRequestDTO
amsterdamTooManyItemsPrefillTest =
  KnowledgeModelEditorPrefillTestRequestDTO
    { questionUuid = question4.uuid
    , template = "{{ item.members | tojson }}"
    , item = object ["members" .= replicate (projectEventBatchLimit + 1) (object [])]
    }

amsterdamFailingPrefillTest :: KnowledgeModelEditorPrefillTestRequestDTO
amsterdamFailingPrefillTest =
  KnowledgeModelEditorPrefillTestRequestDTO
    { questionUuid = question1.uuid
    , template = "{{ item.name | unknown_filter }}"
    , item = object ["name" .= ("Jane Doe" :: String)]
    }
