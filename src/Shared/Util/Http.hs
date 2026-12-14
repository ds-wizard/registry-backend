module Shared.Util.Http where

import qualified Data.ByteString.Char8 as BS
import Data.CaseInsensitive (mk)
import Data.Char (isAscii, isPrint)
import Data.List (find)
import Network.HTTP.Types (Header, Status, urlEncode)
import qualified Network.URI.Encode as URI
import Network.Wai (Request (..), Response)
import Network.Wai.Internal (Response (..))

import Shared.Util.String (f', trim)

encodeUrl :: String -> String
encodeUrl url = BS.unpack $ urlEncode True (BS.pack url)

attachmentContentDisposition :: String -> String
attachmentContentDisposition fileName = f' "attachment; filename=\"%s\"; filename*=UTF-8''%s" [trim (filter isFallbackChar name), URI.encode name]
  where
    name = trim fileName
    isFallbackChar c = isAscii c && isPrint c && c /= '"' && c /= '\\'

findHeader :: String -> [Header] -> Maybe String
findHeader headerNameToFind headers =
  case find (\(headerName, headerValue) -> headerName == (mk . BS.pack $ headerNameToFind)) headers of
    Just (_, headerValue) -> Just . BS.unpack $ headerValue
    Nothing -> Nothing

extractPath :: Request -> String
extractPath request = (BS.unpack . rawPathInfo $ request) ++ (BS.unpack . maskQueryString . rawQueryString $ request)

-- The credentials that arrive in a query: the token of a websocket, the authorization code and ID token of an
-- OpenID callback, the SAML response of a redirect binding and the hash of a password reset, activation or e-mail change link
maskQueryString :: BS.ByteString -> BS.ByteString
maskQueryString = BS.intercalate "&" . fmap mask . BS.split '&'
  where
    mask param =
      case BS.breakSubstring "=" param of
        (name, value) | not (BS.null value) && mk (BS.dropWhile (== '?') name) `elem` maskedParams -> name <> "=***"
        _ -> param
    maskedParams = ["Authorization", "code", "id_token", "hash", "SAMLResponse"]

extractMethod :: Request -> String
extractMethod = BS.unpack . requestMethod

processHeaderInMiddleware :: (Request -> Status -> [Header] -> [Header]) -> Request -> Response -> Response
processHeaderInMiddleware processFunction request (ResponseFile status headers b1 b2) =
  let modifiedHeaders = processFunction request status headers
   in ResponseFile status modifiedHeaders b1 b2
processHeaderInMiddleware processFunction request (ResponseBuilder status headers b) =
  let modifiedHeaders = processFunction request status headers
   in ResponseBuilder status modifiedHeaders b
processHeaderInMiddleware processFunction request (ResponseStream status headers b) =
  let modifiedHeaders = processFunction request status headers
   in ResponseStream status modifiedHeaders b
processHeaderInMiddleware processFunction request r@(ResponseRaw _ _) = r
