module Main where

newtype TaskId = TaskId Int deriving (Eq, Show)

data Task = Task {
  taskId :: TaskId,
  taskTitle :: String,
  taskDone :: Bool
}
  deriving (Eq, Show)

data Command = List | Add String | Delete TaskId | Done TaskId | Exit deriving (Eq, Show)

main :: IO ()
main = putStrLn "todo-list"
