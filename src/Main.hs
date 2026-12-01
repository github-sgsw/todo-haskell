module Main where

import Commands
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import GHC.Generics
import Task

loadTasks :: FilePath -> IO (Either String [Task])
loadTasks path = eitherDecode <$> BL.readFile path

main :: IO ()
main = do
  tasks <- loadTasks "assets/todo.json"
  -- input <- getLine
  -- print . checkCommand . parseCommand $ input
  print tasks
