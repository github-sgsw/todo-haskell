module Main where

import Commands
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import Task

loadTasks :: IO (Either String [Task])
loadTasks = eitherDecode <$> BL.readFile "assets/todo.json"

main :: IO ()
main = do
  print "haskell todo list"
  print "enter command"
  input <- getLine
  case checkCommand . parseCommand $ input of
    Left message -> putStrLn message
    Right cmd -> do
      loaded <- loadTasks
      case loaded of
        Left _ -> putStrLn "jsonファイルの読み込みに失敗しました"
        Right tasks -> putStrLn $ command cmd tasks
