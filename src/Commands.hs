{-# LANGUAGE OverloadedRecordDot #-}

module Commands where

import Control.Monad.State
import Data.List.Extra
import Numeric.Natural
import Parse
import Task

data Command = List | Add String | Delete TaskId | Done TaskId | Exit deriving (Eq, Show)

data CommandResult = CommandResult String | Quit deriving (Eq, Show)

data TodoState = TodoState {todoTasks :: [Task], nextTaskId :: Natural} deriving (Eq, Show)

initialTodoState :: [Task] -> TodoState
initialTodoState tasks =
  TodoState {
    todoTasks = tasks,
    nextTaskId = calcNextId tasks
  }

calcNextId :: [Task] -> Natural
calcNextId [] = 1
calcNextId ts = maximum [tid | Task (TaskId tid) _ _ <- ts] + 1

checkCommand :: (String, String) -> Either ParseError Command
checkCommand (cmd, arg) = case cmd of
  "list" -> if null arg then Right List else Left $ UnexpectedArg cmd
  "add" ->
    let title = trim arg
    in if null title then Left EmptyTitle else Right $ Add title
  "delete" -> Delete <$> parseId (trim arg)
  "done" -> Done <$> parseId (trim arg)
  "exit" -> if null arg then Right Exit else Left $ UnexpectedArg cmd
  _ -> Left $ UnknownCommand cmd

existsTask :: TodoState -> TaskId -> Bool
existsTask st tid = any (\t -> t.taskId == tid) st.todoTasks

runCommand :: Command -> State TodoState CommandResult
runCommand List = do
  st <- get
  let tasks = st.todoTasks
  pure $ CommandResult (heading ++ body tasks)
runCommand (Add title) = do
  st <- get
  let tid = TaskId (st.nextTaskId)
      newTask = generateTask tid title
  put st {todoTasks = st.todoTasks ++ [newTask], nextTaskId = st.nextTaskId + 1}
  pure $ CommandResult ("add task: " ++ title)
runCommand (Delete tid) = do
  st <- get
  if existsTask st tid then do
    modify (\s -> s {todoTasks = filter (\t -> t.taskId /= tid) (s.todoTasks)})
    pure $ CommandResult ("delete task: " ++ show tid)
  else
    pure $ CommandResult ("task not found: " ++ show tid)
runCommand (Done tid) = do
  st <- get
  if existsTask st tid then do
    modify (\s -> s {todoTasks = map (\t -> if t.taskId == tid then t {taskDone = True} else t) (s.todoTasks)})
    pure $ CommandResult ("done task: " ++ show tid)
  else
    pure $ CommandResult ("task not found: " ++ show tid)
runCommand Exit = pure Quit
