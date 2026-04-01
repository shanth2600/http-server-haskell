{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Parser where

import qualified Data.ByteString.Char8 as BC
import Types
import Text.Parser.Char
import Text.Parsec
    ( manyTill,
      (<|>),
      many1,
      runParser,
      try,
      ParseError,
      sepBy,
      Parsec,
      sepBy1
    )

import Network.Socket ( SockAddr (..), PortNumber )
import Data.List (intercalate)
import Text.Parser.Combinators (many)
import Text.Parsec.Combinator (optionMaybe)

type Parser = Parsec BC.ByteString ()


requestType :: Parser RequestType
requestType =
  (string "GET" >> return GET)       <|>
  (string "POST" >> return POST)     <|>
  (string "DELETE" >> return DELETE)

hostAddr' :: Parser (String,PortNumber)
hostAddr' = do
  _ <- string "Host: "
  url <- url'
  port <- many1 digit <* try (string "\r\n")
  return (url, read port :: PortNumber)

-- 127.0.0.1:4221
-- http://localhost:4221

url' :: Parser String  
url' = do
  proto <- optionMaybe (string "http")  <> optionMaybe (string "s")
  case proto of
    Nothing -> domain
    Just proto' ->  pure proto' <> string "://" <> domain
  where
    domain :: Parser String
    domain = intercalate "." <$> many1 alphaNum `sepBy` char '.' <* char ':'

line :: Parser String
line = manyTill anyChar (try (string "\r\n"))

userAgent' :: Parser String
userAgent' = do
  _ <- string "User-Agent: "
  many (noneOf "\r\n") <* string "\r\n"

httpVersion' :: Parser String
httpVersion' = do
  lhs <- manyTill alphaNum (char '/')
  rhs <- verNo <* try (string "\r\n")
  return $ lhs ++ "/" ++ rhs
  where
    verNo :: Parser String
    verNo = many1 alphaNum <> string "." <> many1 alphaNum

reqPath' :: Parser FilePath
reqPath' = do
  _ <- char '/'
  path <- intercalate "/" <$> many (noneOf " ") `sepBy` string "/" <* space
  return $ "/" ++ path

header' :: Parser Header
header' = 
  try (ContentType <$> (string "Content-Type: " *> line)) <|>
  ContentLength <$> (string "Content-Length: " *> (read <$> line))

headers' :: Parser [Header]  
headers' = many header' <* string "\r\n"

request :: Parser Request
request = do
  reqTy <- requestType <* space
  path <- reqPath'
  httpVer <- httpVersion'
  hostAd <- optionMaybe hostAddr'
  _ <- optionMaybe $ string "Accept: */*\r\n"
  usrAgt <- optionMaybe userAgent'
  hdrs <- headers'
  body <- many anyChar
  return $
    Request { reqType = reqTy,
              reqPath = path,
              httpVersion = httpVer,
              hostAddr = hostAd,
              userAgent = usrAgt,
              httpHeaders = hdrs,
              mediaType = "",
              reqBody = body
            }

parseRequest :: BC.ByteString -> Either ParseError Request
parseRequest = runParser request () ""

-- testParse :: Either ParseError Request
testParse = runParser (many header') () "" ""
-- testParse = runParser request () "" "GET /rasberry HTTP/1.1\r\nHost: http://localhost:4221\r\nUser-Agent: curl/8.7.1\r\nAccept: */*\r\n\r\n"