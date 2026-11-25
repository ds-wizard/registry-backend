module Shared.Database.Migration.Development.Project.Data.ProjectReplies where

import qualified Data.Map.Strict as M
import Data.Maybe (fromJust)
import Data.Time
import qualified Data.UUID as U

import Shared.Database.Migration.Development.KnowledgeModel.Data.AnswersAndFollowUpQuestions
import Shared.Database.Migration.Development.KnowledgeModel.Data.Chapters
import Shared.Database.Migration.Development.KnowledgeModel.Data.Choices
import Shared.Database.Migration.Development.KnowledgeModel.Data.Event.KnowledgeModelPrefillEvents
import Shared.Database.Migration.Development.KnowledgeModel.Data.Questions
import Shared.Database.Migration.Development.User.Data.WizardUsers
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.Project.ProjectReply
import Shared.Model.Project.ProjectUtil
import qualified Shared.Service.User.WizardUserMapper as UM
import Shared.Util.Uuid

fReplies :: M.Map String Reply
fReplies =
  M.fromList
    [ rQ1
    , rQ2
    , rQ2_aYes_fuQ1
    , rQ3
    , rQ4
    , rQ4_it1_q5
    , rQ4_it1_q5_it1_question7
    , rQ4_it1_q5_it1_question8
    , rQ4_it1_q6
    , rQ4_it2_q5
    , rQ4_it2_q6
    , rQ9
    , rQ10
    ]

fRepliesWithUpdated :: M.Map String Reply
fRepliesWithUpdated =
  M.fromList
    [ rQ1Updated
    , rQ2
    , rQ2_aYes_fuQ1
    , rQ3
    , rQ4
    , rQ4_it1_q5
    , rQ4_it1_q5_it1_question7
    , rQ4_it1_q5_it1_question8
    , rQ4_it1_q6
    , rQ4_it2_q5
    , rQ4_it2_q6
    , rQ9
    , rQ10
    ]

fRepliesWithDeleted :: M.Map String Reply
fRepliesWithDeleted =
  M.fromList
    [ rQ2
    , rQ2_aYes_fuQ1
    , rQ3
    , rQ4
    , rQ4_it1_q5
    , rQ4_it1_q5_it1_question7
    , rQ4_it1_q5_it1_question8
    , rQ4_it1_q6
    , rQ4_it2_q5
    , rQ4_it2_q6
    , rQ9
    , rQ10
    ]

fRepliesEdited :: M.Map String Reply
fRepliesEdited = M.fromList [rQ1, rQ2, rQ2_aYes_fuQ1, rQ3, rQ9, rQ10]

fRepliesWithDeletedItem :: M.Map String Reply
fRepliesWithDeletedItem = M.fromList [rQ1, rQ2, rQ2_aYes_fuQ1, rQ3, rQ4WithDeletedItem, rQ4_it2_q5, rQ4_it2_q6, rQ9, rQ10]

fRepliesWithDeletedNestedItem :: M.Map String Reply
fRepliesWithDeletedNestedItem = M.fromList [rQ1, rQ2, rQ2_aYes_fuQ1, rQ3, rQ4, rQ4_it1_q5WithDeletedItem, rQ4_it1_q6, rQ4_it2_q5, rQ4_it2_q6, rQ9, rQ10]

rQ1 :: ReplyTuple
rQ1 =
  ( createReplyKey [chapter1.uuid, question1.uuid]
  , Reply
      { value = StringReply {sValue = "Reply to 1st question"}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 0
      , provenance = Nothing
      }
  )

rQ1Prefilled :: ReplyTuple
rQ1Prefilled =
  ( fst rQ1
  , Reply
      { value = StringReply {sValue = "0000-0002-1825-0097"}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 25
      , provenance = Just rQ9Provenance
      }
  )

rQ1Updated :: ReplyTuple
rQ1Updated =
  ( createReplyKey [chapter1.uuid, question1.uuid]
  , Reply
      { value = StringReply {sValue = "Updated Reply to 1st question"}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 1
      , provenance = Nothing
      }
  )

rQ2 :: ReplyTuple
rQ2 =
  ( createReplyKey [chapter1.uuid, question2.uuid]
  , Reply
      { value = AnswerReply {aValue = q2_answerYes.uuid}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 2
      , provenance = Nothing
      }
  )

rQ2_aYes_fuQ1 :: ReplyTuple
rQ2_aYes_fuQ1 =
  ( createReplyKey [chapter1.uuid, question2.uuid, q2_answerYes.uuid, q2_aYes_fuQuestion1.uuid]
  , Reply
      { value = AnswerReply {aValue = q2_aYes_fuq1_answerNo.uuid}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 3
      , provenance = Nothing
      }
  )

unused_rQ2_aYes_fuQ1_aYes_fuq2 :: ReplyTuple
unused_rQ2_aYes_fuQ1_aYes_fuq2 =
  ( createReplyKey
      [ chapter1.uuid
      , question2.uuid
      , q2_answerYes.uuid
      , q2_aYes_fuQuestion1.uuid
      , q2_aYes_fuq1_answerYes.uuid
      , q2_aYes_fuq1_aYes_fuQuestion2.uuid
      ]
  , Reply
      { value = AnswerReply {aValue = q2_aYes_fuq1_aYes_fuq2_answerNo.uuid}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 4
      , provenance = Nothing
      }
  )

rQ3 :: ReplyTuple
rQ3 =
  ( createReplyKey [chapter2.uuid, question3.uuid]
  , Reply
      { value = AnswerReply {aValue = q3_answerNo.uuid}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 5
      , provenance = Nothing
      }
  )

-- ------------------------------------------------------------
rQ4 :: ReplyTuple
rQ4 =
  ( createReplyKey [chapter2.uuid, question4.uuid]
  , Reply
      { value = ItemListReply {ilValue = [rQ4_it1, rQ4_it2]}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 6
      , provenance = Nothing
      }
  )

rQ4_it1 :: U.UUID
rQ4_it1 = u' "97e42df3-f0f6-40f8-83ab-375a1340e8ab"

rQ4WithDeletedItem :: ReplyTuple
rQ4WithDeletedItem =
  ( fst rQ4
  , Reply
      { value = ItemListReply {ilValue = [rQ4_it2]}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 23
      , provenance = Nothing
      }
  )

rQ4_it1_q5 :: ReplyTuple
rQ4_it1_q5 =
  ( createReplyKey [chapter2.uuid, question4.uuid, rQ4_it1, q4_it1_question5.uuid]
  , Reply
      { value = ItemListReply {ilValue = [rQ4_it1_q5_it1]}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 7
      , provenance = Nothing
      }
  )

rQ4_it1_q5_it1 :: U.UUID
rQ4_it1_q5_it1 = u' "12c243e0-f300-4178-ae4e-0b30d01c6f73"

rQ4_it1_q5WithDeletedItem :: ReplyTuple
rQ4_it1_q5WithDeletedItem =
  ( fst rQ4_it1_q5
  , Reply
      { value = ItemListReply {ilValue = []}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 24
      , provenance = Nothing
      }
  )

rQ4_it1_q5_it1_question7 :: ReplyTuple
rQ4_it1_q5_it1_question7 =
  ( createReplyKey
      [ chapter2.uuid
      , question4.uuid
      , rQ4_it1
      , q4_it1_question5.uuid
      , rQ4_it1_q5_it1
      , q4_it1_q5_it2_question7.uuid
      ]
  , Reply
      { value = StringReply {sValue = "Ai1: q5: Ai1: Reply to 7th question"}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 8
      , provenance = Nothing
      }
  )

rQ4_it1_q5_it1_question8 :: ReplyTuple
rQ4_it1_q5_it1_question8 =
  ( createReplyKey
      [ chapter2.uuid
      , question4.uuid
      , rQ4_it1
      , q4_it1_question5.uuid
      , rQ4_it1_q5_it1
      , q4_it1_q5_it2_question8.uuid
      ]
  , Reply
      { value = StringReply {sValue = "Ai1: q5: Ai1: Reply to 8th question"}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 9
      , provenance = Nothing
      }
  )

rQ4_it1_q6 :: ReplyTuple
rQ4_it1_q6 =
  ( createReplyKey [chapter2.uuid, question4.uuid, rQ4_it1, q4_it1_question6.uuid]
  , Reply
      { value = AnswerReply {aValue = q4_it1_q6_answerNo.uuid}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 10
      , provenance = Nothing
      }
  )

-- ------------------------------------------------------------
rQ4_it2 :: U.UUID
rQ4_it2 = u' "aed4bcbc-0c63-4bf6-b954-4561e92babfa"

rQ4_it2_q5 :: ReplyTuple
rQ4_it2_q5 =
  ( createReplyKey [chapter2.uuid, question4.uuid, rQ4_it2, q4_it1_question5.uuid]
  , Reply
      { value = ItemListReply {ilValue = []}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 11
      , provenance = Nothing
      }
  )

rQ4_it2_q6 :: ReplyTuple
rQ4_it2_q6 =
  ( createReplyKey [chapter2.uuid, question4.uuid, rQ4_it2, q4_it1_question6.uuid]
  , Reply
      { value = AnswerReply {aValue = q4_it1_q6_answerNo.uuid}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 12
      , provenance = Nothing
      }
  )

-- ------------------------------------------------------------
rQ9 :: ReplyTuple
rQ9 =
  ( createReplyKey [chapter3.uuid, question9.uuid]
  , Reply
      { value = IntegrationReply {iValue = r9IntType}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 13
      , provenance = Nothing
      }
  )

r9IntType :: IntegrationReplyType
r9IntType = PlainType rQ9Value

rQ9Value :: String
rQ9Value = "Plain reply to 9st question"

rQ9Provenance :: ProjectEventProvenance
rQ9Provenance = PrefillProvenanceType {sourcePath = fst rQ9, integrationUuid = question9.integrationUuid}

chapterSourceQuestionPath :: String
chapterSourceQuestionPath = createReplyKey [chapter1.uuid, chapterSourceQuestionUuid]

chapterSourceProvenance :: ProjectEventProvenance
chapterSourceProvenance = PrefillProvenanceType {sourcePath = chapterSourceQuestionPath, integrationUuid = question9.integrationUuid}

listSourceQuestionPath :: String
listSourceQuestionPath = createReplyKey [chapter2.uuid, listSourceQuestionUuid]

listSourceProvenance :: ProjectEventProvenance
listSourceProvenance = PrefillProvenanceType {sourcePath = listSourceQuestionPath, integrationUuid = question15.integrationUuid}

itemSourceQuestionPath :: String
itemSourceQuestionPath = createReplyKey [chapter2.uuid, question4.uuid, rQ4_it1, q4_it1_question5.uuid, rQ4_it1_q5_it1, itemSourceQuestionUuid]

itemSourceProvenance :: ProjectEventProvenance
itemSourceProvenance = PrefillProvenanceType {sourcePath = itemSourceQuestionPath, integrationUuid = question15.integrationUuid}

rQ9WithNewType :: ReplyTuple
rQ9WithNewType =
  ( createReplyKey [chapter3.uuid, question9.uuid]
  , Reply
      { value = StringReply {sValue = rQ9Value}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 14
      , provenance = Nothing
      }
  )

-- ------------------------------------------------------------------------
rQ10 :: ReplyTuple
rQ10 =
  ( createReplyKey [chapter3.uuid, question11.uuid]
  , Reply
      { value = MultiChoiceReply {mcValue = [q11_choice2.uuid]}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 16
      , provenance = Nothing
      }
  )

-- ------------------------------------------------------------------------
rQ13 :: ReplyTuple
rQ13 =
  ( createReplyKey [chapter3.uuid, question13.uuid]
  , Reply
      { value = ItemSelectReply {isValue = rQ4_it1}
      , createdBy = Just . UM.toSuggestion . UM.toSimple $ userAlbert
      , createdAt = UTCTime (fromJust $ fromGregorianValid 2018 1 21) 26
      , provenance = Nothing
      }
  )
