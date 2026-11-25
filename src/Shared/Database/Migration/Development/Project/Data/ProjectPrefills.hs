module Shared.Database.Migration.Development.Project.Data.ProjectPrefills where

import Data.Aeson
import qualified Data.UUID as U

import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Api.Resource.Project.Prefill.ProjectPrefillRequestDTO
import Shared.Database.Migration.Development.KnowledgeModel.Data.AnswersAndFollowUpQuestions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Chapters
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Database.Migration.Development.Project.Data.ProjectReplies
import Shared.Localization.Messages.WizardPublic
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.ProjectReply
import Shared.Model.Project.ProjectUtil

projectPrefillItem :: ProjectPrefillItemDTO
projectPrefillItem =
  ProjectPrefillItemDTO
    { value = "Jane Doe"
    , raw = object ["name" .= ("Jane Doe" :: String), "orcid" .= ("0000-0002-1825-0097" :: String)]
    }

projectPrefillSingleRequest :: ProjectPrefillRequestDTO
projectPrefillSingleRequest = SinglePrefillMode {sourcePath = fst rQ9, item = projectPrefillItem}

projectPrefillClearRequest :: ProjectPrefillRequestDTO
projectPrefillClearRequest = ClearPrefillMode {sourcePath = fst rQ9}

projectPrefillDto :: ProjectPrefillDTO
projectPrefillDto =
  ProjectPrefillDTO
    { changes = [projectPrefillChange]
    , freshness = [projectPrefillFreshness, toProjectPrefillFreshness rQ1]
    }

projectPrefillChange :: ProjectPrefillChangeDTO
projectPrefillChange =
  ProjectPrefillChangeDTO
    { path = fst rQ1
    , kind = OverwritePrefillChangeKind
    , current = Just (snd rQ1).value
    , value = Just (StringReply "0000-0002-1825-0097")
    , group = Nothing
    , warnings = []
    }

projectPrefillFreshness :: ProjectPrefillFreshnessDTO
projectPrefillFreshness = toProjectPrefillFreshness rQ9

projectPrefillNoDependentsDto :: ProjectPrefillDTO
projectPrefillNoDependentsDto = ProjectPrefillDTO {changes = [], freshness = [projectPrefillFreshness]}

-- ------------------------------------------------------------------------
projectPrefillChapterSourceItem :: ProjectPrefillItemDTO
projectPrefillChapterSourceItem =
  ProjectPrefillItemDTO
    { value = "Jane Doe"
    , raw = object ["name" .= ("0000-0002-1825-0097" :: String), "id" .= q2_answerNo.uuid]
    }

projectPrefillChapterSourceRequest :: ProjectPrefillRequestDTO
projectPrefillChapterSourceRequest = SinglePrefillMode {sourcePath = chapterSourceQuestionPath, item = projectPrefillChapterSourceItem}

projectPrefillChapterSourceDto :: ProjectPrefillDTO
projectPrefillChapterSourceDto =
  ProjectPrefillDTO
    { changes =
        [ ProjectPrefillChangeDTO
            { path = fst rQ1
            , kind = LockedPrefillChangeKind
            , current = Just (snd rQ1).value
            , value = Just (StringReply "0000-0002-1825-0097")
            , group = Nothing
            , warnings = []
            }
        , ProjectPrefillChangeDTO
            { path = fst rQ2
            , kind = OverwritePrefillChangeKind
            , current = Just (snd rQ2).value
            , value = Just (AnswerReply q2_answerNo.uuid)
            , group = Nothing
            , warnings = []
            }
        , ProjectPrefillChangeDTO
            { path = fst unused_rQ2_aYes_fuQ1_aYes_fuq2
            , kind = WarningPrefillChangeKind
            , current = Nothing
            , value = Nothing
            , group = Nothing
            , warnings = [_WARNING_PREFILL__UNKNOWN_ANSWER "0000-0002-1825-0097" q2_aYes_fuq1_aYes_fuQuestion2Edited.title]
            }
        ]
    , freshness =
        [ ProjectPrefillFreshnessDTO {path = chapterSourceQuestionPath, current = Nothing}
        , toProjectPrefillFreshness rQ1
        , toProjectPrefillFreshness rQ2
        , ProjectPrefillFreshnessDTO {path = fst unused_rQ2_aYes_fuQ1_aYes_fuq2, current = Nothing}
        ]
    }

-- ------------------------------------------------------------------------
projectPrefillListSourceItem :: ProjectPrefillItemDTO
projectPrefillListSourceItem =
  ProjectPrefillItemDTO
    { value = "Lab"
    , raw = object ["members" .= [object ["role" .= q4_it1_q6_answerYes.uuid]]]
    }

projectPrefillListSourceRequest :: ProjectPrefillRequestDTO
projectPrefillListSourceRequest = SinglePrefillMode {sourcePath = listSourceQuestionPath, item = projectPrefillListSourceItem}

projectPrefillListSourceDto :: U.UUID -> ProjectPrefillDTO
projectPrefillListSourceDto newItemUuid =
  ProjectPrefillDTO
    { changes =
        [ ProjectPrefillChangeDTO
            { path = fst rQ4
            , kind = LockedPrefillChangeKind
            , current = Just (snd rQ4).value
            , value = Just (ItemListReply [newItemUuid])
            , group = Nothing
            , warnings = []
            }
        , ProjectPrefillChangeDTO
            { path = createReplyKey [chapter2.uuid, question4.uuid, newItemUuid, q4_it1_question6.uuid]
            , kind = LockedPrefillChangeKind
            , current = Nothing
            , value = Just (AnswerReply q4_it1_q6_answerYes.uuid)
            , group = Just newItemUuid
            , warnings = []
            }
        , projectPrefillReferenceChange
        ]
    , freshness =
        [ ProjectPrefillFreshnessDTO {path = listSourceQuestionPath, current = Nothing}
        , toProjectPrefillFreshness rQ4
        , toProjectPrefillFreshness rQ13
        ]
    }

projectPrefillReferenceChange :: ProjectPrefillChangeDTO
projectPrefillReferenceChange =
  ProjectPrefillChangeDTO
    { path = fst rQ13
    , kind = ClearReferencePrefillChangeKind
    , current = Just (snd rQ13).value
    , value = Nothing
    , group = Nothing
    , warnings = [projectPrefillWarning]
    }

projectPrefillWarning :: LocaleRecord
projectPrefillWarning = _WARNING_PREFILL__REFERENCE_CLEARED question13.title

projectPrefillListSourceClearRequest :: ProjectPrefillRequestDTO
projectPrefillListSourceClearRequest = ClearPrefillMode {sourcePath = listSourceQuestionPath}

projectPrefillListSourceClearDto :: ProjectPrefillDTO
projectPrefillListSourceClearDto =
  ProjectPrefillDTO
    { changes =
        [ ProjectPrefillChangeDTO
            { path = fst rQ4
            , kind = LockedPrefillChangeKind
            , current = Just (snd rQ4).value
            , value = Just (ItemListReply [])
            , group = Nothing
            , warnings = []
            }
        ]
    , freshness = [ProjectPrefillFreshnessDTO {path = listSourceQuestionPath, current = Nothing}, toProjectPrefillFreshness rQ4]
    }

toProjectPrefillFreshness :: ReplyTuple -> ProjectPrefillFreshnessDTO
toProjectPrefillFreshness (path, reply) = ProjectPrefillFreshnessDTO {path = path, current = Just reply.value}
