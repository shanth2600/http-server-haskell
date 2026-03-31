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
  -- _ <- char ':'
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


userAgent' :: Parser String
userAgent' = do
  _ <- string "User-Agent: "
  agt <- many1 alphaNum <* string "/"
  ver <- agtVer <* string "\r\n"
  return $ agt ++ "/" ++ ver
  where
    agtVer :: Parser String
    agtVer = intercalate "." <$> many1 digit `sepBy1` string "."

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
  path <- intercalate "/" <$> many (alphaNum <|> char '.') `sepBy` string "/"
  _ <- space
  return $ "/" ++ path

request :: Parser Request
request = do
  reqTy <- requestType
  _ <- space
  path <- reqPath'
  httpVer <- httpVersion'
  hostAd <- hostAddr'
  usrAgt <- userAgent'
  _ <- many anyChar
  return $
    Request { reqType = reqTy,
              reqPath = path,
              httpVersion = httpVer,
              hostAddr = hostAd,
              userAgent = usrAgt,
              mediaType = "",
              reqBody = ""
            }

parseRequest :: BC.ByteString -> Either ParseError Request
parseRequest = runParser request () ""

testParse :: Either ParseError Request
testParse = runParser request () "" "GET /rasberry HTTP/1.1\r\nHost: 127.0.0.1:4221\r\nUser-Agent: curl/8.7.1\r\nAccept: */*\r\n\r\n"
-- testParse = runParser request () "" "GET /rasberry HTTP/1.1\r\nHost: http://localhost:4221\r\nUser-Agent: curl/8.7.1\r\nAccept: */*\r\n\r\n"