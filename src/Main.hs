module Main where

import Commands
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import Parse
import System.IO
import Task

loadTasks :: IO (Either String [Task])
loadTasks = eitherDecode <$> BL.readFile "assets/todo.json"

saveTasks :: [Task] -> IO ()
saveTasks = BL.writeFile "assets/todo.json" . encode

loop :: [Task] -> IO ()
loop tasks = do
  putStr "enter command -> "
  hFlush stdout
  input <- getLine
  case checkCommand . parseCommand $ input of
    Left message -> do
      putStrLn $ formatParseError message
      loop tasks
    Right cmd ->
      case runCommand cmd tasks of
        Quit -> putStrLn "終了します"
        CommandResult newTasks message -> do
          putStrLn message
          if newTasks /= tasks then saveTasks newTasks else pure ()
          loop newTasks

main :: IO ()
main = do
  putStrLn "Haskell ToDo Tools"
  loaded <- loadTasks
  case loaded of
    Left _ -> putStrLn "jsonファイルの読み込みに失敗しました"
    Right tasks -> loop tasks
