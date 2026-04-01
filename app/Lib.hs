{- HLINT ignore "Use newtype instead of data" -}
module Lib where

data Options = Options {
  optDir :: FilePath
} deriving Show