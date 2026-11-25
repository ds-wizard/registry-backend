module Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents where

import qualified Data.UUID as U

import Shared.Database.Migration.Development.KnowledgeModel.Data.Chapters
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Model.KnowledgeModel.Event.KnowledgeModelEvent
import Shared.Model.KnowledgeModel.Event.KnowledgeModelEventField
import Shared.Model.KnowledgeModel.Event.Question.QuestionEvent
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Util.Date
import Shared.Util.Uuid

prefillEvents :: [KnowledgeModelEvent]
prefillEvents = chapterPrefillEvents ++ listPrefillEvents ++ itemPrefillEvents

chapterPrefillEvents :: [KnowledgeModelEvent]
chapterPrefillEvents =
  [ a_km1_ch1_chapterSource
  , e_km1_ch1_q1_prefill
  , e_km1_ch1_q2_prefill
  , e_km1_ch1_ansYes1_fuq1_ansYes3_fuq2_prefill
  ]

listPrefillEvents :: [KnowledgeModelEvent]
listPrefillEvents = [a_km1_ch2_listSource, e_km1_ch2_q4_prefill, e_km1_ch2_q4_it1_q6_prefill]

itemPrefillEvents :: [KnowledgeModelEvent]
itemPrefillEvents = [a_km1_ch2_q4_it1_q5_itemSource, e_km1_ch2_q4_it1_q7_prefill]

chapterSourceQuestionUuid :: U.UUID
chapterSourceQuestionUuid = u' "2e1b8d63-4a5f-4c9b-8d72-1f3a6b8c9d01"

listSourceQuestionUuid :: U.UUID
listSourceQuestionUuid = u' "2e1b8d63-4a5f-4c9b-8d72-1f3a6b8c9d02"

itemSourceQuestionUuid :: U.UUID
itemSourceQuestionUuid = u' "2e1b8d63-4a5f-4c9b-8d72-1f3a6b8c9d03"

lockedPrefillFrom :: U.UUID -> QuestionPrefill
lockedPrefillFrom sourceUuid = QuestionPrefill {sourceQuestionUuid = sourceUuid, template = "{{ item.name }}", integrationOnly = True}

editablePrefillFrom :: U.UUID -> QuestionPrefill
editablePrefillFrom sourceUuid = QuestionPrefill {sourceQuestionUuid = sourceUuid, template = "{{ item.id }}", integrationOnly = False}

listSourcePrefill :: QuestionPrefill
listSourcePrefill = QuestionPrefill {sourceQuestionUuid = listSourceQuestionUuid, template = "{{ item.members | tojson }}", integrationOnly = True}

listItemPrefill :: QuestionPrefill
listItemPrefill = QuestionPrefill {sourceQuestionUuid = question4.uuid, template = "{{ item.role }}", integrationOnly = True}

a_km1_ch1_chapterSource :: KnowledgeModelEvent
a_km1_ch1_chapterSource =
  a_km1_ch3_q9
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c01"
    , parentUuid = chapter1.uuid
    , entityUuid = chapterSourceQuestionUuid
    , createdAt = dt'' 2019 1 1 1
    }

e_km1_ch1_q1_prefill :: KnowledgeModelEvent
e_km1_ch1_q1_prefill =
  e_km1_ch1_q1
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c02"
    , content = EditQuestionEvent' . EditValueQuestionEvent' $ e_km1_ch1_q1__content {validations = NothingChanged, prefill = ChangedValue (Just (lockedPrefillFrom chapterSourceQuestionUuid))}
    , createdAt = dt'' 2019 1 1 2
    }

e_km1_ch1_q2_prefill :: KnowledgeModelEvent
e_km1_ch1_q2_prefill =
  e_km1_ch1_q2
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c03"
    , content = EditQuestionEvent' . EditOptionsQuestionEvent' $ e_km1_ch1_q2__content {prefill = ChangedValue (Just (editablePrefillFrom chapterSourceQuestionUuid))}
    , createdAt = dt'' 2019 1 1 3
    }

e_km1_ch1_ansYes1_fuq1_ansYes3_fuq2_prefill :: KnowledgeModelEvent
e_km1_ch1_ansYes1_fuq1_ansYes3_fuq2_prefill =
  e_km1_ch1_ansYes1_fuq1_ansYes3_fuq2_2
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c04"
    , content =
        EditQuestionEvent' . EditOptionsQuestionEvent' $
          e_km1_ch1_ansYes1_fuq1_ansYes3_fuq2_2__content {prefill = ChangedValue (Just (lockedPrefillFrom chapterSourceQuestionUuid))}
    , createdAt = dt'' 2019 1 1 4
    }

a_km1_ch2_listSource :: KnowledgeModelEvent
a_km1_ch2_listSource =
  a_km1_ch3_q15
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c05"
    , parentUuid = chapter2.uuid
    , entityUuid = listSourceQuestionUuid
    , createdAt = dt'' 2019 1 1 5
    }

e_km1_ch2_q4_prefill :: KnowledgeModelEvent
e_km1_ch2_q4_prefill =
  e_km1_ch2_q4
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c06"
    , content = EditQuestionEvent' . EditListQuestionEvent' $ e_km1_ch2_q4__content {prefill = ChangedValue (Just listSourcePrefill)}
    , createdAt = dt'' 2019 1 1 6
    }

e_km1_ch2_q4_it1_q6_prefill :: KnowledgeModelEvent
e_km1_ch2_q4_it1_q6_prefill =
  e_km1_ch2_q4_it1_q6
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c07"
    , content = EditQuestionEvent' . EditOptionsQuestionEvent' $ e_km1_ch2_q4_it1_q6__content {prefill = ChangedValue (Just listItemPrefill)}
    , createdAt = dt'' 2019 1 1 7
    }

a_km1_ch2_q4_it1_q5_itemSource :: KnowledgeModelEvent
a_km1_ch2_q4_it1_q5_itemSource =
  a_km1_ch3_q15
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c08"
    , parentUuid = q4_it1_question5.uuid
    , entityUuid = itemSourceQuestionUuid
    , createdAt = dt'' 2019 1 1 8
    }

e_km1_ch2_q4_it1_q7_prefill :: KnowledgeModelEvent
e_km1_ch2_q4_it1_q7_prefill =
  e_km1_ch1_q1
    { uuid = u' "1d0a7c52-3f4e-4b8a-9c61-0e2f5a7b8c09"
    , parentUuid = q4_it1_question5.uuid
    , entityUuid = q4_it1_q5_it2_question7.uuid
    , content = EditQuestionEvent' . EditValueQuestionEvent' $ e_km1_ch1_q1__content {validations = NothingChanged, prefill = ChangedValue (Just (lockedPrefillFrom itemSourceQuestionUuid))}
    , createdAt = dt'' 2019 1 1 9
    }
