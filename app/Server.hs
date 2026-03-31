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
import System.Exit (die)

req_size_limit :: Int
req_size_limit = 4096


handleRequest :: BC.ByteString -> IO Response
handleRequest reqStr = trace (show reqStr) $
  case parseRequest reqStr of
    Left _ -> return notFoundResponse
    Right req -> case reqPath req of
      "/" -> return okResponse
      _   -> return notFoundResponse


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
