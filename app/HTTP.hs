{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}

module HTTP where

import Data.Maybe (fromMaybe)
import Control.Monad (forever)
import qualified Data.ByteString.Char8 as BC
import Network.Socket
import Network.Socket.ByteString (sendAll)
import System.IO (BufferMode (NoBuffering), hSetBuffering, stdout, stderr)
import Text.Printf (printf)

data Response = Response {
  httpVersion :: String,
  httpStatusCode :: Int,
  httpMsg :: Maybe String,
  httpHeaders :: [String]
}

instance Show Response where
  show res = 
    printf "HTTP/%s %d %s\r\n%s\r\n" 
      (res.httpVersion)
      (res.httpStatusCode)
      (fromMaybe "" res.httpMsg)
      ("" :: String)

okResponse :: Response 
okResponse = Response {
  httpVersion = "1.1",
  httpStatusCode = 200,
  httpMsg = Just "OK",
  httpHeaders = []
}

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
    bind serverSocket $ addrAddress $ head addrInfo
    listen serverSocket 5
    
    -- Accept connections and handle them forever
    forever $ do
        (clientSocket, clientAddr) <- accept serverSocket
        BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr) <> "."
        -- Handle the clientSocket as needed...
        sendAll clientSocket (BC.pack . show $ okResponse)
    
        close clientSocket
