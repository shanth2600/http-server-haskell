{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE OverloadedRecordDot #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -Wno-ambiguous-fields #-}
{- HLINT ignore "Use if" -}
{- HLINT ignore "Use camelCase" -}

module Server where

import Lib

import Control.Concurrent ( forkFinally ) 
import Control.Monad.Extra (forever, ifM, (<=<))
import Control.Monad.Except ( runExceptT, MonadError(throwError), ExceptT )
import Control.Monad.Reader ( MonadIO(liftIO) )
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Lazy.UTF8 as B
import Network.Socket
    ( setSocketOption,
      accept,
      bind,
      listen,
      socket,
      close,
      defaultProtocol,
      AddrInfo(addrAddress, addrFamily),
      getAddrInfo,
      SocketOption(ReuseAddr),
      SocketType(Stream) )
import Network.Socket.ByteString (sendAll, recv)
import System.IO (BufferMode (NoBuffering), hSetBuffering, stdout, stderr)
import System.Directory ( doesFileExist )
import System.FilePath ((</>))
import qualified Data.Map as M
import Codec.Compression.GZip ( compress )


import Types
    ( Response(..),
      Request(reqBody, reqPath, reqType),
      RequestType(POST, GET),
      renderResponse,
      okResponse,
      requestHeader,
      requestEncodings,
      addResponseHeader,
      octetBodyResponse,
      plainTextBodyResponse,
      notFoundResponse,
      HTTPAction(..) )
import Parser ( parseRequest )
import Data.List (isPrefixOf)
import Data.Char (isSpace)
import Data.Functor (void)
import Data.Maybe (fromMaybe)

import Debug.Trace
import Control.Monad.RWS (RWST(..), modify)


req_size_limit :: Int
req_size_limit = 4096

preProcess :: Request -> Server Request
preProcess req =
  handleClose req >> return req


handleClose :: Request -> Server ()          
handleClose req =
  case requestHeader req "Connection" of
    Just "close" -> modify setCloseConnectionFlag
    _            -> return ()

servePathWithCompression :: Request -> Server Response
servePathWithCompression req
  | null encs          = servePath req
  | "gzip" `elem` encs =  do
      res <- servePath req
      let res' = addResponseHeader res ("Content-Encoding","gzip") in
        return $ compressBody res'
  | otherwise          = return okResponse
  where
    encs = requestEncodings req
    compressBody :: Response -> Response
    compressBody res = 
      let body' = maybe "" compress res.resBody 
          res' = addResponseHeader res ("Content-Length", show (B.length body'))
      in res' { resBody = Just body' }


servePath :: Request -> Server Response
servePath req
  | path == "/"           = return okResponse
  | matches "/echo/"      = 
    let msg = takeUntil isSpace . strip "/echo/" $ path
    in return (plainTextBodyResponse $ B.fromString msg)
  | matches "/user-agent" =
    trace (show $ handleMaybeMessage (requestHeader req "User-Agent")) $
    return $ handleMaybeMessage (requestHeader req "User-Agent")
  | matches "/files/"     = serveFiles req (strip "/files/" path)
  | otherwise             = return notFoundResponse
  where
    matches :: String -> Bool
    matches = (`isPrefixOf` path)
    path = req.reqPath
    handleMaybeMessage :: Maybe String -> Response
    handleMaybeMessage = maybe notFoundResponse (plainTextBodyResponse . B.fromString)
    strip :: String -> String -> String
    strip pre = drop (length pre)
    takeUntil :: (a -> Bool) -> [a] -> [a]
    takeUntil p = foldr (\x ys -> x : if p x then [] else ys) []
  

serveFiles :: Request -> FilePath -> Server Response
serveFiles req fl = do
  dir <- handleDirectoryOpt
  let fullPath = dir </> fl
  case req.reqType of
    GET -> do
      guardFileExists fullPath
      contents <- liftIO $ BC.readFile fullPath
      return $ octetBodyResponse (BC.fromStrict contents)
    POST -> do
      _ <- liftIO $ writeFile fullPath (fromMaybe "" req.reqBody)
      return Response {
        httpVersion = "1.1",
        statusCode = 201,
        statusMsg = "Created",
        resHeaders = M.empty,
        resBody = Nothing
      }
    _ -> throwError InvalidRequest
    where
      guardFileExists :: FilePath -> Server ()
      guardFileExists filePath = do
        ifM (liftIO $ doesFileExist filePath)
          (return ())
          (throwError FileNotFoundError)
      handleDirectoryOpt :: Server FilePath
      handleDirectoryOpt = 
        directory >>= 
          maybe (throwError FileNotFoundError) return

        
          

handleRequest :: Options -> BC.ByteString -> IO HTTPAction
handleRequest opts reqStr =
  handle404 (parseRequest reqStr) (runServer . (servePathWithCompression <=< preProcess))
  where
    runServer :: Monad m => ExceptT e (RWST Options w Flags m) Response -> m HTTPAction
    runServer server = do
      (res,flgs,_) <- runRWST (runExceptT server) opts defaultFlags
      case res of
        Left _               -> return $ HTTPRespond notFoundResponse
        Right res'           -> return $
          if flgs.closeConnection
            then HTTPCloseConnection $ addClosingHeader res'
            else HTTPRespond res'
    handle404 :: Either a b -> (b -> IO HTTPAction) -> IO HTTPAction
    handle404 sum' handler = either (const $ return (HTTPRespond notFoundResponse)) handler sum'
    addClosingHeader :: Response -> Response
    addClosingHeader = (`addResponseHeader` ("Connection","close"))

    
    


run :: Options -> IO ()
run opts = do
    -- Disable output buffering
    hSetBuffering stdout NoBuffering
    hSetBuffering stderr NoBuffering

    -- You can use print statements as follows for debugging, they'll be visible when running tests.
    BC.putStrLn "Logs from your program will appear here"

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
        -- Handle the clientSocket as needed...'
        void $ forkFinally 
                (handleConnection clientSocket)
                (\r -> do
                    case r of
                      Left e  -> putStrLn $ "client thread failed: " ++ show e
                      Right _ -> pure ()
                )
  where
    handleConnection clientSocket = go
      where 
        sendResponse response = sendAll clientSocket (BC.toStrict $ renderResponse response)
        go = do 
          req <- recv clientSocket req_size_limit
          if BC.null req
            then close clientSocket
            else do
              resp <- handleRequest opts req
              case resp of
                HTTPCloseConnection resp' -> do
                  sendResponse resp'; close clientSocket
                HTTPRespond resp'   -> do
                  sendResponse resp'; go

