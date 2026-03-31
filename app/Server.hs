{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}
{- HLINT ignore "Use camelCase" -}

module Server where

import Control.Monad (forever)
import qualified Data.ByteString.Char8 as BC
import Network.Socket
import Network.Socket.ByteString (sendAll, recv)
import System.IO (BufferMode (NoBuffering), hSetBuffering, stdout, stderr)

import Debug.Trace

import Types
import Parser
import Data.List (isPrefixOf)
import Data.Char (isSpace)
import System.Exit (die)

req_size_limit :: Int
req_size_limit = 4096

processPath :: Request -> FilePath -> IO Response
processPath req path = die ("lol")
  -- | path == "/"                     = return okResponse
  -- | "/echo/" `isPrefixOf` path      = 
  --   let msg = takeUntil isSpace . strip "/echo/" $ path
  --   in return (msgReponse msg)
  -- | "/user-agent" `isPrefixOf` path =
  --   return $ handleMaybeMessage req.userAgent
  -- | otherwise                       = return notFoundResponse
  where
    handleMaybeMessage :: Maybe String -> Response
    handleMaybeMessage = maybe notFoundResponse msgReponse
    strip :: String -> String -> String
    strip pre = drop (length pre)
    takeUntil :: (a -> Bool) -> [a] -> [a]
    takeUntil p = foldr (\x ys -> x : if p x then [] else ys) []
  


handleRequest :: BC.ByteString -> IO Response
handleRequest reqStr =
  trace (show reqStr) $
  case parseRequest reqStr of
    Left _    -> return notFoundResponse
    Right req -> processPath req req.reqPath
    


run :: IO ()
run = do
    -- Disable output buffering
    hSetBuffering stdout NoBuffering
    hSetBuffering stderr NoBuffering

    -- You can use print statements as follows for debugging, they'll be visible when running tests.
    BC.putStrLn "Logs from your program will appear here"

    -- TODO: Uncomment the code below to pass first stage
    let host = "127.0.0.1"
        port = "4221"
    
    BC.putStrLn $ "Listening on " <> BC.pack host <> ":" <> BC.pack port
    
    -- Get address information for the given host and port
    addrInfo <- getAddrInfo Nothing (Just host) (Just port)
    
    serverSocket <- socket (addrFamily $ head addrInfo) Stream defaultProtocol
    setSocketOption serverSocket ReuseAddr 1
    bind serverSocket $ addrAddress $ head addrInfo
    listen serverSocket 5
    
    -- Accept connections and handle them forever
    forever $ do
        (clientSocket, clientAddr) <- accept serverSocket        
        BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr) <> "."
        -- Handle the clientSocket as needed...
        req <- recv clientSocket req_size_limit
        resp <- handleRequest req
        sendAll clientSocket (BC.pack . show $ resp)
    
        close clientSocket
