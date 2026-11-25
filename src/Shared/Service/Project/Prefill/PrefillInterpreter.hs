module Shared.Service.Project.Prefill.PrefillInterpreter where

import Control.Monad (mfilter)
import Data.Aeson
import Data.Aeson.Types (Parser, emptyArray, parseMaybe)
import Data.Char (isSpace)
import Data.Either (partitionEithers)
import qualified Data.List as L
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.UUID as U
import qualified Data.Vector as V

import Shared.Localization.Messages.WizardPublic
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Model.KnowledgeModel.KnowledgeModelLenses
import Shared.Model.Project.Prefill.PrefillTarget
import Shared.Model.Project.ProjectReply
import Shared.Service.Project.Event.ProjectReplyValueValidation
import Shared.Util.JSON (eitherDecodeFromString)

interpretPrefill :: KnowledgeModel -> Question -> Either String String -> PrefillOutcome
interpretPrefill _ _ (Left message) = PrefillFailure [_WARNING_PREFILL__TEMPLATE_FAILED message]
interpretPrefill km question (Right output)
  | isNoValue trimmed = PrefillEmpty
  | otherwise = interpretOutput km question trimmed
  where
    trimmed = strip output

isNoValue :: String -> Bool
isNoValue output = null output || eitherDecodeFromString output == Right emptyArray

interpretOutput :: KnowledgeModel -> Question -> String -> PrefillOutcome
interpretOutput _ question@(ValueQuestion' _) output = interpretValue question output
interpretOutput _ (OptionsQuestion' question) output = interpretAnswer question output
interpretOutput _ (MultiChoiceQuestion' question) output = withJson output (interpretChoices question output)
interpretOutput km (IntegrationQuestion' question) output = interpretIntegration km question output
interpretOutput _ (ListQuestion' _) output = withJson output (interpretItems output)
interpretOutput _ _ _ = PrefillFailure []

interpretValue :: Question -> String -> PrefillOutcome
interpretValue question output = either (PrefillFailure . pure) (const (PrefillValue reply [])) (validateReplyValue question reply)
  where
    reply = StringReply output

interpretAnswer :: OptionsQuestion -> String -> PrefillOutcome
interpretAnswer question output =
  case mfilter (`elem` question.answerUuids) (U.fromString output) of
    Just answerUuid -> PrefillValue (AnswerReply answerUuid) []
    Nothing -> PrefillFailure [_WARNING_PREFILL__UNKNOWN_ANSWER output question.title]

interpretChoices :: MultiChoiceQuestion -> String -> Value -> PrefillOutcome
interpretChoices question output (Array values) =
  case traverse textValue (V.toList values) of
    Just entries -> choiceOutcome question (partitionEithers (fmap (toChoice question) entries))
    Nothing -> PrefillFailure [_WARNING_PREFILL__UNEXPECTED_JSON "an array of choice UUIDs" output]
interpretChoices _ output _ = PrefillFailure [_WARNING_PREFILL__UNEXPECTED_JSON "an array of choice UUIDs" output]

toChoice :: MultiChoiceQuestion -> String -> Either String U.UUID
toChoice question entry = maybe (Left entry) Right (mfilter (`elem` question.choiceUuids) (U.fromString entry))

choiceOutcome :: MultiChoiceQuestion -> ([String], [U.UUID]) -> PrefillOutcome
choiceOutcome question (unknown, []) = PrefillFailure (fmap (`_WARNING_PREFILL__UNKNOWN_CHOICE` question.title) unknown)
choiceOutcome question (unknown, known) =
  PrefillValue (MultiChoiceReply (L.nub known)) (fmap (`_WARNING_PREFILL__UNKNOWN_CHOICE` question.title) unknown)

interpretIntegration :: KnowledgeModel -> IntegrationQuestion -> String -> PrefillOutcome
interpretIntegration km question output =
  case eitherDecodeFromString output of
    Right (Object item) -> maybe unexpected (\reply -> PrefillValue (IntegrationReply reply) []) (parseMaybe parseIntegrationType item)
    _
      | allowsCustomReply km question.integrationUuid -> PrefillValue (IntegrationReply (PlainType output)) []
      | otherwise -> PrefillFailure [_WARNING_PREFILL__CUSTOM_REPLY_DISABLED output question.title]
  where
    unexpected = PrefillFailure [_WARNING_PREFILL__UNEXPECTED_JSON "an object with value and raw" output]

parseIntegrationType :: Object -> Parser IntegrationReplyType
parseIntegrationType item = IntegrationType <$> item .: "value" <*> item .: "raw"

allowsCustomReply :: KnowledgeModel -> U.UUID -> Bool
allowsCustomReply km integrationUuid =
  case M.lookup integrationUuid (getIntegrationsM km) of
    Just (ApiIntegration' integration) -> integration.allowCustomReply
    _ -> False

interpretItems :: String -> Value -> PrefillOutcome
interpretItems _ (Array values) = PrefillItems (V.toList values)
interpretItems output _ = PrefillFailure [_WARNING_PREFILL__UNEXPECTED_JSON "an array" output]

withJson :: String -> (Value -> PrefillOutcome) -> PrefillOutcome
withJson output interpret = either (const (PrefillFailure [_WARNING_PREFILL__INVALID_JSON output])) interpret (eitherDecodeFromString output)

textValue :: Value -> Maybe String
textValue (String text) = Just (T.unpack text)
textValue _ = Nothing

strip :: String -> String
strip = L.dropWhileEnd isSpace . dropWhile isSpace
