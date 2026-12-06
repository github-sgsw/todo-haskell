{-# LANGUAGE OverloadedRecordDot #-}

module Main where

import Commands
import Control.Monad.State
import Data.Aeson
import qualified Data.ByteString.Lazy as BL
import Parse
import System.IO
import Task

loadTasks :: IO (Either String [Task])
loadTasks = eitherDecode <$> BL.readFile "assets/todo.json"

saveTasks :: [Task] -> IO ()
saveTasks = BL.writeFile "assets/todo.json" . encode

loop :: TodoState -> IO ()
loop st = do
  putStr "enter command -> "
  hFlush stdout
  input <- getLine
  case checkCommand . parseCommand $ input of
    Left err -> do
      putStrLn (formatParseError err)
      loop st
    Right cmd ->
      let (result, nextSt) = runState (runCommand cmd) st
      in case result of
           Quit -> putStrLn "終了します"
           CommandResult message -> do
             putStrLn message
             if nextSt.todoTasks /= st.todoTasks then saveTasks (nextSt.todoTasks) else pure ()
             loop nextSt

main :: IO ()
main = do
  putStrLn "Haskell ToDo Tools"
  loaded <- loadTasks
  case loaded of
    Left _ -> putStrLn "jsonファイルの読み込みに失敗しました"
    Right tasks -> loop (initialTodoState tasks)
