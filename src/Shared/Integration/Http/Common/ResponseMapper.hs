module Shared.Integration.Http.Common.ResponseMapper (
  extractResponseHeader,
  extractResponseBody,
  extractNestedField,
  extractNestedStringField,
  extractStringField,
  extractIntField,
  convertToArray,
  toResponseErrorMessage,
) where

import Control.Exception (SomeException, displayException, fromException)
import Data.Aeson
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Char8 as BS
import qualified Data.ByteString.Lazy as BSL
import qualified Data.CaseInsensitive as CI
import qualified Data.List as L
import Data.Scientific (floatingOrInteger, toBoundedInteger)
import Data.String (fromString)
import qualified Data.Text as T
import qualified Data.Vector as Vector
import Network.HTTP.Client (HttpException (..), HttpExceptionContent (..), Response (..), responseHeaders)

import Shared.Localization.Messages.Internal
import Shared.Model.Error.Error

extractResponseHeader :: String -> Response BSL.ByteString -> Maybe String
extractResponseHeader headerName response =
  case L.find (\(h, _) -> h == (CI.mk . BS.pack $ headerName)) . responseHeaders $ response of
    Just (_, headerValue) -> Just . BS.unpack $ headerValue
    Nothing -> Nothing

extractResponseBody :: FromJSON a => Response BSL.ByteString -> Either AppError a
extractResponseBody response =
  case eitherDecode . responseBody $ response of
    Right body -> Right body
    Left error -> Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_DESERIALIZE_RESPONSE_BODY error

extractNestedField :: [String] -> Value -> Either AppError Value
extractNestedField [] response = Right response
extractNestedField (k : ks) (Object obj) =
  case KM.lookup (fromString k) obj of
    Just field -> extractNestedField ks field
    Nothing -> Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_NESTED_FIELDS (k : ks)
extractNestedField keys _ = Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_NESTED_FIELDS keys

extractNestedStringField :: [String] -> Value -> Either AppError String
extractNestedStringField [k] response = extractStringField k response
extractNestedStringField (k : ks) (Object obj) =
  case KM.lookup (fromString k) obj of
    Just field -> extractNestedStringField ks field
    Nothing -> Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_NESTED_FIELDS (k : ks)
extractNestedStringField keys _ = Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_NESTED_FIELDS keys

extractStringField :: String -> Value -> Either AppError String
extractStringField fieldName (Object obj) =
  case KM.lookup (fromString fieldName) obj of
    Just (String val) -> Right . T.unpack $ val
    Just (Number val) ->
      case floatingOrInteger val of
        Right float -> Right . show $ float
        Left int -> Right . show $ int
    Just (Bool val) -> Right . show $ val
    Just Null -> Right "null"
    _ -> Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_STRING_FIELD fieldName
extractStringField fieldName _ = Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_STRING_FIELD fieldName

extractIntField :: String -> Value -> Either AppError Int
extractIntField fieldName (Object obj) =
  case KM.lookup (fromString fieldName) obj of
    Just (Number val) ->
      case toBoundedInteger val of
        Just val -> Right val
        Nothing -> Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_NESTED_FIELDS fieldName
    _ -> Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_NESTED_FIELDS fieldName
extractIntField fieldName _ = Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__UNABLE_TO_EXTRACT_INTEGER_FIELD fieldName

convertToArray :: Value -> Either AppError [Value]
convertToArray (Array array) = Right . Vector.toList $ array
convertToArray Null = Right []
convertToArray _ = Left . GeneralServerError $ _ERROR_INTEGRATION_COMMON__FIELD_IS_NOT_ARRAY

toResponseErrorMessage :: SomeException -> String
toResponseErrorMessage e =
  case fromException e of
    Just (HttpExceptionRequest _ content) -> describeContent content
    Just (InvalidUrlException url reason) ->
      "Invalid URL: " ++ url ++ " (" ++ reason ++ ")."
    Nothing -> displayException e
  where
    describeContent :: HttpExceptionContent -> String
    describeContent (StatusCodeException resp _) =
      "HTTP error code returned: " ++ show (responseStatus resp) ++ "."
    describeContent (TooManyRedirects _) =
      "Too many redirects: the server responded with too many redirects for a request."
    describeContent OverlongHeaders =
      "Response headers too large: too many total bytes in the HTTP header were returned by the server."
    describeContent ResponseTimeout =
      "Response timed out: the server took too long to return a response."
    describeContent ConnectionTimeout =
      "Connection timed out: attempting to connect to the server timed out."
    describeContent (ConnectionFailure _) =
      "Connection failure: the service does not exist or is not reachable."
    describeContent (InvalidStatusLine _) =
      "Invalid status line: the status line returned by the server could not be parsed."
    describeContent (InvalidHeader bs) =
      "Invalid header: the given response header '" ++ BS.unpack bs ++ "' could not be parsed."
    describeContent (InvalidRequestHeader bs) =
      "Invalid request header: the given request header " ++ BS.unpack bs ++ " is not compliant."
    describeContent (InternalException _) =
      "Internal exception: an exception was raised by an underlying library when performing the request."
    describeContent (ProxyConnectException host port status) =
      "Proxy connect failed: " ++ BS.unpack host ++ ":" ++ show port ++ " - " ++ show status ++ "."
    describeContent NoResponseDataReceived =
      "No response data received."
    describeContent TlsNotSupported =
      "TLS is not supported by the HTTP manager."
    describeContent (WrongRequestBodyStreamSize expected actual) =
      "Request body size mismatch: expected " ++ show expected ++ ", got " ++ show actual ++ "."
    describeContent (ResponseBodyTooShort expected actual) =
      "Response body too short: expected " ++ show expected ++ ", got " ++ show actual ++ "."
    describeContent InvalidChunkHeaders =
      "Invalid chunk headers: a chunked response body had invalid headers."
    describeContent IncompleteHeaders =
      "Incomplete headers received: an incomplete set of response headers were returned."
    describeContent (InvalidDestinationHost bs) =
      "Invalid destination host: " ++ BS.unpack bs
    describeContent (HttpZlibException _) =
      "Zlib exception: an exception was thrown when inflating a response body."
    describeContent (InvalidProxyEnvironmentVariable name val) =
      "Invalid proxy environment variable " ++ T.unpack name ++ " = " ++ T.unpack val ++ "."
    describeContent ConnectionClosed =
      "Connection already closed."
    describeContent (InvalidProxySettings txt) =
      "Invalid proxy settings: " ++ T.unpack txt ++ "."
    describeContent TooManyHeaderFields =
      "Too many header fields: the server returned too many header fields in the response."
