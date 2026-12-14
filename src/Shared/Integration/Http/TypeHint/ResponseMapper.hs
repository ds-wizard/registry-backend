module Shared.Integration.Http.TypeHint.ResponseMapper (
  toRetrieveTypeHintsResponse,
  toTypeHintTestResponse,
  toTypeHintTestResponseError,
  maskSecretsInResponse,
) where

import Data.Aeson
import qualified Data.ByteString.Lazy as BSL
import Data.Either (rights)
import Data.List (lookup)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import qualified Data.Text.Encoding as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TL
import Network.HTTP.Client
import Network.HTTP.Types.Header (hContentType)
import Network.HTTP.Types.Status (statusCode)
import Prelude hiding (lookup)

import Shared.Integration.Http.Common.ResponseMapper
import Shared.Integration.Resource.TypeHint.TypeHintIDTO
import Shared.Model.KnowledgeModel.KnowledgeModel
import Shared.Util.Jinja (renderJinjaBatch)
import Shared.Util.Secret (redactSecretValues)
import Shared.Util.String (splitOn)

toRetrieveTypeHintsResponse :: ApiIntegration -> Response BSL.ByteString -> IO (Either String [TypeHintIDTO])
toRetrieveTypeHintsResponse intConfig response = do
  case extractResponseBody response >>= extractNestedField listField >>= convertToArray of
    Left err -> return . Left . show $ err
    Right records' -> do
      let recordsInItems = fmap (\v -> object ["item" .= v]) records'
      values <- renderJinjaBatch intConfig.responseItemTemplate recordsInItems
      valuesForSelect <- case intConfig.responseItemTemplateForSelection of
        Just templateForSelection -> (fmap . fmap . fmap $ Just) $ renderJinjaBatch templateForSelection recordsInItems
        Nothing -> return $ fmap (const (Right Nothing)) recordsInItems
      return . Right . rights . fmap mapRecord . filter filterRecord $ zip3 valuesForSelect values records'
  where
    listField =
      case intConfig.responseListField of
        Just responseListField -> splitOn "." responseListField
        Nothing -> []
    filterRecord :: (Either String (Maybe String), Either String String, Value) -> Bool
    filterRecord (_, Right "", _) = False
    filterRecord (Right (Just ""), _, _) = False
    filterRecord _ = True
    mapRecord :: (Either String (Maybe String), Either String String, Value) -> Either String TypeHintIDTO
    mapRecord (Left err, _, _) = Left err
    mapRecord (_, Left err, _) = Left err
    mapRecord (Right valueForSelection, Right value, record) =
      Right $ TypeHintIDTO {valueForSelection = valueForSelection, value = value, raw = record}

toTypeHintTestResponseError :: TypeHintRequest -> String -> TypeHintExchange
toTypeHintTestResponseError testRequest message =
  TypeHintExchange
    { request = testRequest
    , response =
        RequestFailedTypeHintResponse' $
          RequestFailedTypeHintResponse
            { message = message
            }
    }

toTypeHintTestResponse :: TypeHintRequest -> Response BSL.ByteString -> TypeHintExchange
toTypeHintTestResponse testRequest httpResponse
  | 200 <= status && status < 300 =
      TypeHintExchange
        { request = testRequest
        , response =
            SuccessTypeHintResponse' $
              SuccessTypeHintResponse
                { status = status
                , contentType = contentType
                , body = body
                }
        }
  | otherwise =
      TypeHintExchange
        { request = testRequest
        , response =
            RemoteErrorTypeHintResponse' $
              RemoteErrorTypeHintResponse
                { status = status
                , contentType = contentType
                , body = body
                }
        }
  where
    status = statusCode . responseStatus $ httpResponse
    contentType = fmap (T.unpack . T.decodeUtf8) $ lookup hContentType (responseHeaders httpResponse)
    body = TL.unpack . TL.decodeUtf8 $ responseBody httpResponse

maskSecretsInResponse :: M.Map String String -> TypeHintExchange -> TypeHintExchange
maskSecretsInResponse secrets exchange = exchange {response = maskResponse exchange.response}
  where
    maskResponse (SuccessTypeHintResponse' response) = SuccessTypeHintResponse' response {body = redactSecretValues secrets response.body}
    maskResponse (RemoteErrorTypeHintResponse' response) = RemoteErrorTypeHintResponse' response {body = redactSecretValues secrets response.body}
    maskResponse (RequestFailedTypeHintResponse' response) = RequestFailedTypeHintResponse' response {message = redactSecretValues secrets response.message}
