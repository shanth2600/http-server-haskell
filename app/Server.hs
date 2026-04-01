{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}
{- HLINT ignore "Use if" -}
{- HLINT ignore "Use camelCase" -}

module Server where

import Lib (Options (..), Server, ServerError (..), directory)

import Control.Concurrent
import Control.Monad (forever)
import Control.Monad.Except
import Control.Monad.Reader
import qualified Data.ByteString.Char8 as BC
import Network.Socket
import Network.Socket.ByteString (sendAll, recv)
import System.IO (BufferMode (NoBuffering), hSetBuffering, stdout, stderr)
import System.Directory
import System.FilePath ((</>))


import Types
import Parser
import Data.List (isPrefixOf)
import Data.Char (isSpace)

req_size_limit :: Int
req_size_limit = 4096


processPath :: Request -> Server Response
processPath req
  | path == "/"                     = return okResponse
  | "/echo/" `isPrefixOf` path      = 
    let msg = takeUntil isSpace . strip "/echo/" $ path
    in return (msgReponse msg)
  | "/user-agent" `isPrefixOf` path =
    return $ handleMaybeMessage req.userAgent
  | "/files/" `isPrefixOf` path     = handleFiles req (strip "/files/" path)
  | otherwise                       = return notFoundResponse
  where
    path = req.reqPath
    handleMaybeMessage :: Maybe String -> Response
    handleMaybeMessage = maybe notFoundResponse msgReponse
    strip :: String -> String -> String
    strip pre = drop (length pre)
    takeUntil :: (a -> Bool) -> [a] -> [a]
    takeUntil p = foldr (\x ys -> x : if p x then [] else ys) []
  

handleFiles :: Request -> FilePath -> Server Response
handleFiles req fl = do
  dir <- handleDirectoryOpt
  let fullPath = dir </> fl
  case req.reqType of
    GET -> do
      guardFileExists fullPath
      contents <- liftIO $ readFile fullPath
      return $ (msgReponse contents) {
        httpHeaders = 
          [ContentType "application/octet-stream",
           ContentLength (length contents)
          ] 
      }
    POST -> do
      _ <- liftIO $ writeFile fullPath req.reqBody
      return Response {
        httpVersion = "1.1",
        httpStatusCode = 201,
        httpMsg = Just "Created",
        httpHeaders = [],
        httpResponse = Nothing
      }
    _ -> throwError InvalidRequest
    where
      guardFileExists :: FilePath -> Server ()
      guardFileExists filePath = do
        fileExists <- liftIO $ doesFileExist filePath
        if fileExists then return () else throwError FileNotFoundError
      handleDirectoryOpt :: Server FilePath
      handleDirectoryOpt = 
        directory >>= 
          maybe (throwError FileNotFoundError) return
        
          

handleRequest :: Options -> BC.ByteString -> IO Response
handleRequest opts reqStr =
  case parseRequest reqStr of
    Left _    -> return notFoundResponse
    Right req -> runServer (processPath req)
  where
    runServer server = do
      res <- runReaderT (runExceptT server) opts
      case res of
        Left _ -> return notFoundResponse
        Right res' -> return res'
    


run :: Options -> IO ()
run opts = do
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
    forever $
      forkIO $ do
        (clientSocket, clientAddr) <- accept serverSocket        
        BC.putStrLn $ "Accepted connection from " <> BC.pack (show clientAddr) <> "."
        -- Handle the clientSocket as needed...
        req <- recv clientSocket req_size_limit
        resp <- handleRequest opts req
        sendAll clientSocket (BC.pack . show $ resp)
    
        close clientSocket
