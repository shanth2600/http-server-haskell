
module Main (main) where

import Server (run)
import Lib (Options (..))
import Options.Applicative

parseOptions :: Parser Options
parseOptions =
  Options <$>
    optional (strOption
      ( long "directory"
      <> metavar "DIRECTORY"
      <> help "Directory path for files to serve"
      ))

main :: IO ()
main = do
  opts <- execParser optParser
  run opts
  where
    optParser = 
      info parseOptions
           (fullDesc <> progDesc "An HTTP Server")