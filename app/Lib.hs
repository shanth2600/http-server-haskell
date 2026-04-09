{- HLINT ignore "Use newtype instead of data" -}
module Lib where

import Control.Monad.RWS
import Control.Monad.Reader
import Control.Monad.Except
import Data.Char (isSpace)

data Options = Options {
  optDir :: Maybe FilePath
} deriving Show

data Flags = Flags {
  closeConnection :: Bool
} deriving Show

defaultFlags :: Flags
defaultFlags = Flags { closeConnection = False }

setCloseConnectionFlag :: Flags -> Flags
setCloseConnectionFlag flgs = flgs { closeConnection = True }

type Server a = ExceptT ServerError (RWST Options () Flags IO) a

directory :: Server (Maybe FilePath)
directory = asks optDir

data ServerError = FileNotFoundError | InvalidRequest

trim :: String -> String
trim = dropWhile isSpace