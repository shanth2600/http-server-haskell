{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Types where

import Text.Printf (printf)
import Data.Maybe (fromMaybe)
import Network.Socket ( SockAddr, PortNumber )


data Response = Response {
  httpVersion :: String,
  httpStatusCode :: Int,
  httpMsg :: Maybe String,
  httpHeaders :: [String]
}

data RequestType = GET | POST | DELETE deriving (Eq, Show)

data Request = Request {
  reqType :: RequestType,
  reqPath :: FilePath,
  httpVersion :: String,
  hostAddr :: (String, PortNumber),
  userAgent :: Maybe String,
  mediaType :: String,
  reqBody :: String
} deriving (Show)

instance Show Response where
  show res =
    printf "HTTP/%s %d %s\r\n%s\r\n"
      res.httpVersion
      res.httpStatusCode
      (fromMaybe "" res.httpMsg)
      ("" :: String)

okResponse :: Response
okResponse = Response {
  httpVersion = "1.1",
  httpStatusCode = 200,
  httpMsg = Just "OK",
  httpHeaders = []
}

notFoundResponse :: Response
notFoundResponse = Response {
  httpVersion = "1.1",
  httpStatusCode = 404,
  httpMsg = Just "Not Found",
  httpHeaders = []
}
