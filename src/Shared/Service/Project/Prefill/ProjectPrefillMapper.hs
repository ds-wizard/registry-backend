module Shared.Service.Project.Prefill.ProjectPrefillMapper where

import Control.Applicative ((<|>))
import Data.Char (isSpace)
import Data.Either (isRight)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.UUID as U

import Shared.Api.Resource.Project.Prefill.ProjectPrefillDTO
import Shared.Localization.Messages.WizardPublic
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Model.Localization.LocaleRecord
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Model.Project.ProjectReply
import Shared.Model.Project.ProjectUtil
import Shared.Service.Project.Event.ProjectEventValidation (findQuestionByPath)

toProjectPrefillDTO :: KnowledgeModel -> Int -> M.Map String Reply -> String -> [PrefillTarget] -> ProjectPrefillDTO
toProjectPrefillDTO km limit replies sourcePath targets =
  ProjectPrefillDTO
    { changes = concatMap (toChanges limit replies sourcePath Nothing) targets ++ references
    , freshness = fmap (toFreshnessDTO replies) (sourcePath : fmap (.path) targets ++ fmap (.path) references)
    }
  where
    references = toReferenceChanges km replies (concatMap (removedItems replies) targets)

toChanges :: Int -> M.Map String Reply -> String -> Maybe U.UUID -> PrefillTarget -> [ProjectPrefillChangeDTO]
toChanges limit replies sourcePath group target
  | isLocked target.question && target.itemsDropped = [warningChange limit mCurrent group target]
  | isLocked target.question = lockedChanges mCurrent group target ++ concatMap (itemChanges limit replies sourcePath group) target.items
  | otherwise = editableChanges limit mCurrent sourcePath group target ++ concatMap (addItemChanges limit replies sourcePath group target) target.items
  where
    mCurrent = M.lookup target.path replies

lockedChanges :: Maybe Reply -> Maybe U.UUID -> PrefillTarget -> [ProjectPrefillChangeDTO]
lockedChanges mCurrent group target =
  case (setValue target, mCurrent, outcomeWarnings target.outcome) of
    (Just value, _, warnings) -> [toChangeDTO target.path LockedPrefillChangeKind mCurrent (Just value) group warnings]
    (Nothing, Just _, warnings) -> [toChangeDTO target.path LockedPrefillChangeKind mCurrent (clearValue target.question) group warnings]
    (Nothing, Nothing, []) -> []
    (Nothing, Nothing, warnings) -> [toChangeDTO target.path WarningPrefillChangeKind Nothing Nothing group warnings]

editableChanges :: Int -> Maybe Reply -> String -> Maybe U.UUID -> PrefillTarget -> [ProjectPrefillChangeDTO]
editableChanges limit mCurrent sourcePath group target =
  case (target.outcome, targetWarnings limit target) of
    (PrefillValue value warnings, _) -> [toChangeDTO target.path (fillKind sourcePath mCurrent) mCurrent (Just value) group warnings]
    (_, []) -> []
    _ -> [warningChange limit mCurrent group target]

warningChange :: Int -> Maybe Reply -> Maybe U.UUID -> PrefillTarget -> ProjectPrefillChangeDTO
warningChange limit mCurrent group target = toChangeDTO target.path WarningPrefillChangeKind mCurrent Nothing group (targetWarnings limit target)

addItemChanges :: Int -> M.Map String Reply -> String -> Maybe U.UUID -> PrefillTarget -> PrefillItem -> [ProjectPrefillChangeDTO]
addItemChanges limit replies sourcePath group target item =
  toChangeDTO target.path AddItemPrefillChangeKind (M.lookup target.path replies) (Just (ItemListReply [item.uuid])) itemGroup []
    : itemChanges limit replies sourcePath group item
  where
    itemGroup = group <|> Just item.uuid

itemChanges :: Int -> M.Map String Reply -> String -> Maybe U.UUID -> PrefillItem -> [ProjectPrefillChangeDTO]
itemChanges limit replies sourcePath group item = concatMap (toChanges limit replies sourcePath (group <|> Just item.uuid)) item.targets

toChangeDTO :: String -> ProjectPrefillChangeKind -> Maybe Reply -> Maybe ReplyValue -> Maybe U.UUID -> [LocaleRecord] -> ProjectPrefillChangeDTO
toChangeDTO path kind mCurrent value group warnings =
  ProjectPrefillChangeDTO
    { path = path
    , kind = kind
    , current = fmap (.value) mCurrent
    , value = value
    , group = group
    , warnings = warnings
    }

toFreshnessDTO :: M.Map String Reply -> String -> ProjectPrefillFreshnessDTO
toFreshnessDTO replies path = ProjectPrefillFreshnessDTO {path = path, current = fmap (.value) (M.lookup path replies)}

setValue :: PrefillTarget -> Maybe ReplyValue
setValue target =
  case target.outcome of
    PrefillValue value _ -> Just value
    _
      | null target.items -> Nothing
      | otherwise -> Just (ItemListReply (fmap (.uuid) target.items))

clearValue :: Question -> Maybe ReplyValue
clearValue (ListQuestion' _) = Just (ItemListReply [])
clearValue _ = Nothing

targetWarnings :: Int -> PrefillTarget -> [LocaleRecord]
targetWarnings limit target = outcomeWarnings target.outcome ++ [_WARNING_PREFILL__TOO_MANY_ITEMS limit | target.itemsDropped]

outcomeWarnings :: PrefillOutcome -> [LocaleRecord]
outcomeWarnings (PrefillValue _ warnings) = warnings
outcomeWarnings (PrefillFailure warnings) = warnings
outcomeWarnings _ = []

fillKind :: String -> Maybe Reply -> ProjectPrefillChangeKind
fillKind sourcePath mCurrent
  | maybe True (isFillable sourcePath) mCurrent = FillPrefillChangeKind
  | otherwise = OverwritePrefillChangeKind

isFillable :: String -> Reply -> Bool
isFillable sourcePath reply = isEmptyReply reply.value || fmap (.sourcePath) reply.provenance == Just sourcePath

isEmptyReply :: ReplyValue -> Bool
isEmptyReply (StringReply value) = all isSpace value
isEmptyReply (IntegrationReply (PlainType value)) = all isSpace value
isEmptyReply (ItemListReply []) = True
isEmptyReply (MultiChoiceReply []) = True
isEmptyReply _ = False

isLocked :: Question -> Bool
isLocked = maybe False (.integrationOnly) . getPrefill

removedItems :: M.Map String Reply -> PrefillTarget -> [(String, U.UUID)]
removedItems replies target =
  case target.question of
    ListQuestion' _ | isLocked target.question && not target.itemsDropped -> itemsOf replies target.path
    _ -> []

itemsOf :: M.Map String Reply -> String -> [(String, U.UUID)]
itemsOf replies path =
  case M.lookup path replies of
    Just Reply {value = ItemListReply itemUuids} -> [(path ++ "." ++ U.toString itemUuid, itemUuid) | itemUuid <- itemUuids]
    _ -> []

toReferenceChanges :: KnowledgeModel -> M.Map String Reply -> [(String, U.UUID)] -> [ProjectPrefillChangeDTO]
toReferenceChanges km replies removed =
  [ toChangeDTO path ClearReferencePrefillChangeKind (Just reply) Nothing Nothing [_WARNING_PREFILL__REFERENCE_CLEARED (questionTitle km path)]
  | (path, reply@Reply {value = ItemSelectReply itemUuid}) <- M.toList replies
  , itemUuid `elem` removedUuids
  , not (any (isUnder path) itemPaths)
  , isRight (findQuestionByPath km Nothing path)
  ]
  where
    itemPaths = fmap fst removed
    removedUuids = fmap snd removed ++ fmap snd (concat [itemsOf replies path | path <- M.keys replies, any (isUnder path) itemPaths])

isUnder :: String -> String -> Bool
isUnder path itemPath = (itemPath ++ ".") `L.isPrefixOf` path

questionTitle :: KnowledgeModel -> String -> String
questionTitle km path = maybe "" getTitle (readReplyKey path >>= fmap snd . L.unsnoc >>= (`M.lookup` getQuestionsM km))
