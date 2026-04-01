{- HLINT ignore "Use newtype instead of data" -}
module Lib where

data Options = Options {
  optDir :: Maybe FilePath
} deriving Show