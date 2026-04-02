{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE OverloadedStrings #-}

module Types where
import Lib
import Text.Printf (printf)
import Data.Maybe (fromMaybe)
import qualified Data.Map as M
import Data.List.Split (splitOn)
import qualified Data.ByteString.Lazy.UTF8 as B


-- data CompressionScheme = GZIP
--   deriving Eq

-- instance Show CompressionScheme where
--   show GZIP = "gzip"

-- data Header = ContentType String | ContentLength Int | AcceptEncoding CompressionScheme
--   deriving Eq

-- instance Show Header where
--   show (ContentType typ) = "Content-Type: " ++ typ
--   show (ContentLength i) = "Content-Length: " ++ show i
--   show (AcceptEncoding schm) = "Accept-Encoding: " ++ show schm


data RequestType = GET | POST | DELETE deriving (Eq, Show)

data Request = Request {
  reqType :: RequestType,
  reqPath :: FilePath,
  httpVersion :: String,
  reqHeaders :: M.Map String String,
  reqBody :: Maybe String
} deriving (Show)

data Response = Response {
  httpVersion :: String,
  statusCode :: Int,
  statusMsg :: String,
  resHeaders :: M.Map String String,
  resBody :: Maybe B.ByteString
}

renderResponse :: Response -> B.ByteString
renderResponse res =
  "HTTP/" <> B.fromString res.httpVersion <> " " <> 
    B.fromString (show res.statusCode) <> " " <>
    B.fromString res.statusMsg <> "\r\n" <>
    B.fromString (showHeaders res.resHeaders) <>
    fromMaybe "" res.resBody
instance Show Response where
  show res =
    printf "HTTP/%s %d %s\r\n%s%s"
      res.httpVersion
      res.statusCode
      res.statusMsg
      (showHeaders res.resHeaders)
      (B.toString $ fromMaybe "" res.resBody)

showHeaders :: M.Map String String -> String
showHeaders =  concat . (++ ["\r\n"]) . map toHeader . M.toList
  where
    toHeader :: (String, String) -> String
    toHeader (k,v) = k ++ ": " ++ v ++ "\r\n"


okResponse :: Response
okResponse = Response {
  httpVersion = "1.1",
  statusCode = 200,
  statusMsg = "OK",
  resHeaders = M.empty,
  resBody = Nothing
}

requestHeader :: Request -> String -> Maybe String
requestHeader req k = M.lookup k req.reqHeaders

requestEncodings :: Request -> [String]
requestEncodings req = 
  case requestHeader req "Accept-Encoding" of
    Nothing   -> []
    Just encs -> trim <$> splitOn "," encs

addResponseHeaders :: Response -> [(String,String)] -> Response
addResponseHeaders res flds = 
  res {
    resHeaders = M.union (M.fromList flds) res.resHeaders
  }

addResponseHeader :: Response -> (String,String) -> Response
addResponseHeader res (k,v) = addResponseHeaders res [(k,v)]

octetBodyResponse :: B.ByteString -> Response
octetBodyResponse body = res { resBody = Just body }
  where
    res = addResponseHeaders
            okResponse 
            [("Content-Type", "application/octet-stream"),
             ("Content-Length", show (B.length body))]

plainTextBodyResponse :: B.ByteString -> Response             
plainTextBodyResponse body = 
  addResponseHeader 
    (octetBodyResponse body)
    ("Content-Type", "text/plain")


msgReponse :: String -> Response
msgReponse msg = okResponse {
  statusMsg = msg,
  resHeaders = M.empty
}

notFoundResponse :: Response
notFoundResponse = Response {
  httpVersion = "1.1",
  statusCode = 404,
  statusMsg = "Not Found",
  resHeaders = M.empty,
  resBody = Nothing
}
