module Shared.Service.Project.Prefill.PrefillRenderer where

import Data.Aeson
import Data.Maybe (catMaybes, isNothing)
import Data.Traversable (mapAccumM)

import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Service.Project.Prefill.PrefillInterpreter
import Shared.Service.Project.Prefill.PrefillScope
import Shared.Util.Jinja (renderJinjaMultiple)
import Shared.Util.Uuid

renderPrefillTemplates :: [String] -> Value -> IO [Either String String]
renderPrefillTemplates [] _ = return []
renderPrefillTemplates templates item =
  padRenderResults (length templates) <$> renderJinjaMultiple (fmap withoutAutoescape templates) (object ["item" .= item])

withoutAutoescape :: String -> String
withoutAutoescape template = "{% autoescape false %}" ++ template ++ "{% endautoescape %}"

padRenderResults :: Int -> [Either String String] -> [Either String String]
padRenderResults count [Left message] = replicate count (Left message)
padRenderResults _ results = results

renderPrefillTargets :: KnowledgeModel -> Int -> Value -> [(String, Question)] -> IO [PrefillTarget]
renderPrefillTargets km limit item targets = snd <$> renderTargets km limit item targets

renderTargets :: KnowledgeModel -> Int -> Value -> [(String, Question)] -> IO (Int, [PrefillTarget])
renderTargets km remaining item targets = do
  outputs <- renderPrefillTemplates (fmap (prefillTemplate . snd) targets) item
  mapAccumM (expandTarget km) remaining (zipWith (toPrefillTarget km) targets outputs)

expandTarget :: KnowledgeModel -> Int -> PrefillTarget -> IO (Int, PrefillTarget)
expandTarget km remaining target =
  case (target.question, target.outcome) of
    (ListQuestion' list, PrefillItems elements) -> do
      (remaining', mItems) <- mapAccumM (renderItem km target.path list) remaining elements
      return (remaining', target {items = catMaybes mItems, itemsDropped = any isNothing mItems})
    _ -> return (remaining, target)

renderItem :: KnowledgeModel -> String -> ListQuestion -> Int -> Value -> IO (Int, Maybe PrefillItem)
renderItem km listPath list remaining element
  | remaining <= 0 = return (remaining, Nothing)
  | otherwise = do
      itemUuid <- generateUuid
      (remaining', targets) <- renderTargets km (remaining - 1) element (findItemTargets km listPath itemUuid list)
      return (remaining', Just PrefillItem {uuid = itemUuid, targets = targets})

toPrefillTarget :: KnowledgeModel -> (String, Question) -> Either String String -> PrefillTarget
toPrefillTarget km (path, question) output = newPrefillTarget path question (interpretPrefill km question output)

emptyPrefillTarget :: (String, Question) -> PrefillTarget
emptyPrefillTarget (path, question) = newPrefillTarget path question PrefillEmpty

newPrefillTarget :: String -> Question -> PrefillOutcome -> PrefillTarget
newPrefillTarget path question outcome = PrefillTarget {path = path, question = question, outcome = outcome, items = [], itemsDropped = False}

prefillTemplate :: Question -> String
prefillTemplate = maybe "" (.template) . getPrefill
