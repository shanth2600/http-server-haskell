{- HLINT ignore "Use newtype instead of data" -}
module Lib where

import Control.Monad.Reader
import Control.Monad.Except
import Data.Char (isSpace)

data Options = Options {
  optDir :: Maybe FilePath
} deriving Show

type Server a = ExceptT ServerError (ReaderT Options IO) a

directory :: Server (Maybe FilePath)
directory = asks optDir

data ServerError = FileNotFoundError | InvalidRequest | CloseConnection

trim :: String -> String
trim = dropWhile isSpace