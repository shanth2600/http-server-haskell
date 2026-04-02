{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DuplicateRecordFields #-}

module Parser where

import qualified Data.ByteString.Char8 as BC
import Types
import Text.Parser.Char
import Text.Parsec
    ( manyTill,
      optionMaybe,
      many,
      (<|>),
      many1,
      runParser,
      try,
      ParseError,
      sepBy,
      Parsec
    )

import Data.List (intercalate)
import Data.List.Split (splitOn)
import qualified Data.Map as M
import Data.Char (isSpace)

type Parser = Parsec BC.ByteString ()


requestType :: Parser RequestType
requestType =
  (string "GET" >> return GET)       <|>
  (string "POST" >> return POST)     <|>
  (string "DELETE" >> return DELETE)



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


headers' :: Parser (M.Map String String)
headers' = do
  hdrsStr <- manyTill anyChar (try $ string "\r\n\r\n")
  prs <- mapM (toPair . splitOn ":") . splitOn "\r\n" $ hdrsStr
  return $ maybe M.empty M.fromList (sequence prs)
  where
    toPair :: [String] -> Parser (Maybe (String,String))
    toPair [k,v] = return $ Just (k, trim v)
    toPair (k:v) = return $ Just (k, trim . intercalate ":" $ v)
    toPair [] = return Nothing
    trim = dropWhile isSpace



request :: Parser Request
request = do
  reqTy <- requestType <* space
  path <- reqPath'
  httpVer <- httpVersion'
  hdrs <- headers'
  body' <- optionMaybe $ many anyChar
  return $
    Request { reqType = reqTy,
              reqPath = path,
              httpVersion = httpVer,
              reqHeaders = hdrs,
              reqBody = body'
            }

parseRequest :: BC.ByteString -> Either ParseError Request
parseRequest = runParser request () ""

-- testParse :: Either ParseError Request
testParse = runParser request () "" "GET /echo/pineapple HTTP/1.1\r\nHost: localhost:4221\r\nUser-Agent: curl/8.7.1\r\nAccept: */*\r\nAccept-Encoding: gzip\r\n\r\n"
-- testParse = runParser request () "" "GET /rasberry HTTP/1.1\r\nHost: http://localhost:4221\r\nUser-Agent: curl/8.7.1\r\nAccept: */*\r\n\r\n"