module Shared.Service.Project.Prefill.PrefillScope where

import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.UUID as U

import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Model.KnowledgeModel.KnowledgeModelUtil
import Shared.Model.Project.ProjectUtil

originatingSourcePath :: KnowledgeModel -> String -> Maybe String
originatingSourcePath km path = do
  (prefix, questionUuid) <- readReplyKey path >>= L.unsnoc
  prefill <- M.lookup questionUuid (getQuestionsM km) >>= getPrefill
  findSourcePath km prefill.sourceQuestionUuid (containerPaths prefix)

containerPaths :: [U.UUID] -> [[U.UUID]]
containerPaths prefix = reverse [take size prefix | size <- [1, 3 .. length prefix]]

findSourcePath :: KnowledgeModel -> U.UUID -> [[U.UUID]] -> Maybe String
findSourcePath _ _ [] = Nothing
findSourcePath km sourceUuid (containerPath : outer)
  | sourceUuid `elem` children = integrationSourcePath km containerPath sourceUuid
  | otherwise = maybe (findSourcePath km sourceUuid outer) (listSourcePath km sourceUuid containerPath) mItemList
  where
    (children, mItemList) = containerChildren km containerPath

listSourcePath :: KnowledgeModel -> U.UUID -> [U.UUID] -> ListQuestion -> Maybe String
listSourcePath km sourceUuid itemPath list
  | list.uuid == sourceUuid = L.unsnoc itemPath >>= originatingSourcePath km . createReplyKey . fst
  | otherwise = Nothing

containerChildren :: KnowledgeModel -> [U.UUID] -> ([U.UUID], Maybe ListQuestion)
containerChildren km [chapterUuid] = (maybe [] (.questionUuids) (M.lookup chapterUuid (getChaptersM km)), Nothing)
containerChildren km containerPath =
  case reverse containerPath of
    childUuid : questionUuid : _ -> questionChildren km questionUuid childUuid
    _ -> ([], Nothing)

questionChildren :: KnowledgeModel -> U.UUID -> U.UUID -> ([U.UUID], Maybe ListQuestion)
questionChildren km questionUuid childUuid =
  case M.lookup questionUuid (getQuestionsM km) of
    Just (ListQuestion' list) -> (list.itemTemplateQuestionUuids, Just list)
    _ -> (maybe [] (.followUpUuids) (M.lookup childUuid (getAnswersM km)), Nothing)

integrationSourcePath :: KnowledgeModel -> [U.UUID] -> U.UUID -> Maybe String
integrationSourcePath km containerPath sourceUuid =
  case M.lookup sourceUuid (getQuestionsM km) of
    Just (IntegrationQuestion' _) -> Just (createReplyKey (containerPath ++ [sourceUuid]))
    _ -> Nothing

findPrefillTargets :: KnowledgeModel -> String -> U.UUID -> [(String, Question)]
findPrefillTargets km sourcePath sourceUuid =
  case readReplyKey sourcePath >>= L.unsnoc of
    Just (containerPath, _) -> collectTargets km sourceUuid containerPath (filter (/= sourceUuid) . fst $ containerChildren km containerPath)
    Nothing -> []

findItemTargets :: KnowledgeModel -> String -> U.UUID -> ListQuestion -> [(String, Question)]
findItemTargets km listPath itemUuid list =
  maybe [] (\path -> collectTargets km list.uuid (path ++ [itemUuid]) list.itemTemplateQuestionUuids) (readReplyKey listPath)

collectTargets :: KnowledgeModel -> U.UUID -> [U.UUID] -> [U.UUID] -> [(String, Question)]
collectTargets km sourceUuid containerPath questionUuids =
  concat [questionTargets km sourceUuid (containerPath ++ [getUuid question]) question | Just question <- fmap (`M.lookup` getQuestionsM km) questionUuids]

questionTargets :: KnowledgeModel -> U.UUID -> [U.UUID] -> Question -> [(String, Question)]
questionTargets km sourceUuid path question =
  [(createReplyKey path, question) | isPrefilledFrom sourceUuid question, isPrefillTarget question] ++ followUpTargets km sourceUuid path question

followUpTargets :: KnowledgeModel -> U.UUID -> [U.UUID] -> Question -> [(String, Question)]
followUpTargets km sourceUuid path (OptionsQuestion' question) =
  concat [collectTargets km sourceUuid (path ++ [answer.uuid]) answer.followUpUuids | Just answer <- fmap (`M.lookup` getAnswersM km) question.answerUuids]
followUpTargets _ _ _ _ = []
