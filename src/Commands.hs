module Commands where

import Data.List.Extra
import Parse
import Task

-- | コマンドの定義
data Command = List | Add String | Delete TaskId | Done TaskId | Exit deriving (Eq, Show)

-- | コマンドの実行結果
data CommandResult = CommandResult [Task] String | Quit deriving (Eq, Show)

-- | パース済みの入力からCommandを生成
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

runCommand :: Command -> [Task] -> CommandResult
-- ToDoリスト内のタスクを表示
runCommand List tasks = CommandResult tasks (heading ++ body tasks)
-- 新しいタスクを追加
runCommand (Add title) tasks = CommandResult (tasks ++ [generateTask (generateTaskId tasks) title]) ("add task: " ++ title)
-- タスクリストから指定したIDを持つタスクを削除
runCommand (Delete tid) tasks = CommandResult (filter (\task -> taskId task /= tid) tasks) ("delete task: " ++ show tid)
-- タスクリストから指定したIDを持つタスクを完了状態に変更
runCommand (Done tid) tasks = CommandResult (map (\task -> if taskId task == tid then task {taskDone = True} else task) tasks) ("done task: " ++ show tid)
-- ToDoリストアプリケーションの再帰終了用
runCommand Exit _ = Quit
