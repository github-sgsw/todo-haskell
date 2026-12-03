{-# LANGUAGE MultilineStrings #-}

module Task where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Numeric.Natural

newtype TaskId = TaskId Natural deriving (Eq, Generic, Show)

data Task = Task {
  taskId :: TaskId,
  taskTitle :: String,
  taskDone :: Bool
}
  deriving (Eq, Generic, Show)

instance ToJSON TaskId
instance FromJSON TaskId

instance ToJSON Task
instance FromJSON Task

-- | todoリストの見出しを生成
heading :: String
heading =
  """
  task id | title | done
  -------------------

  """

-- | タスク一覧を文字列に変換
body :: [Task] -> String
body tasks = unlines $ map formatTask tasks

-- | タスクをコンソールに表示する際のフォーマット
formatTask :: Task -> String
formatTask (Task (TaskId tid) title done) =
  show tid ++ " | " ++ title ++ " | " ++ mark
  where
    mark = if done then "✔" else "  "

-- | タスクidを生成
generateTaskId :: [Task] -> TaskId
generateTaskId [] = TaskId 1
generateTaskId ts = TaskId $ maximum [tid | Task (TaskId tid) _ _ <- ts] + 1

-- | タスクを生成
generateTask :: TaskId -> String -> Task
generateTask tid title = Task tid title False
