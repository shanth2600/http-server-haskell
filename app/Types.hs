{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Types where

import Text.Printf (printf)
import Data.Maybe (fromMaybe)
import Network.Socket ( PortNumber )
import Data.List (intercalate)

data Header = ContentType String | ContentLength Int
  deriving Eq

instance Show Header where
  show (ContentType typ) = "Content-Type: " ++ typ
  show (ContentLength i) = "Content-Length: " ++ show i

data Response = Response {
  httpVersion :: String,
  httpStatusCode :: Int,
  httpMsg :: Maybe String,
  httpHeaders :: [Header],
  httpResponse :: Maybe String
}

data RequestType = GET | POST | DELETE deriving (Eq, Show)

data Request = Request {
  reqType :: RequestType,
  reqPath :: FilePath,
  httpVersion :: String,
  hostAddr :: Maybe (String, PortNumber),
  userAgent :: Maybe String,
  httpHeaders :: [Header],
  mediaType :: String,
  reqBody :: String
} deriving (Show)

instance Show Response where
  show res =
    printf "HTTP/%s %d %s\r\n%s\r\n%s\r\n"
      res.httpVersion
      res.httpStatusCode
      (fromMaybe "" res.httpMsg)
      (showHeaders res.httpHeaders)
      (fromMaybe "" res.httpResponse)

showHeaders :: [Header] -> String
showHeaders = (++ "\r\n") . intercalate "\r\n" . map show


okResponse :: Response
okResponse = Response {
  httpVersion = "1.1",
  httpStatusCode = 200,
  httpMsg = Just "OK",
  httpHeaders = [],
  httpResponse = Nothing
}


msgReponse :: String -> Response
msgReponse msg = okResponse {
  httpResponse = Just msg,
  httpHeaders = [ContentType "text/plain", ContentLength (length msg)]
}

notFoundResponse :: Response
notFoundResponse = Response {
  httpVersion = "1.1",
  httpStatusCode = 404,
  httpMsg = Just "Not Found",
  httpHeaders = [],
  httpResponse = Nothing
}
