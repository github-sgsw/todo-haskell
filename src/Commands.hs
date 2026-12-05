module Commands where

import Data.List.Extra
import Numeric.Natural
import Task
import Text.Read (readMaybe)

-- | コマンドの定義
data Command = List | Add String | Delete TaskId | Done TaskId | Exit deriving (Eq, Show)

-- | コマンドの実行結果
data CommandResult = CommandResult [Task] String | Quit deriving (Eq, Show)

-- | 文字列をコマンドと引数のタプルにパース
parseCommand :: String -> (String, String)
parseCommand = word1

-- | 引数が正数かどうかをチェックしてTaskIdを生成
parseId :: String -> Either String TaskId
parseId str = case readMaybe str :: Maybe Natural of
  Just n -> Right . TaskId $ n
  Nothing -> Left "引数には正数を指定してください"

-- | パース済みの入力からCommandを生成
checkCommand :: (String, String) -> Either String Command
checkCommand (cmd, arg)
  | cmd == "list" = if null arg then Right List else Left "listに引数は不要です"
  | cmd == "add" = if not . null $ arg then Right . Add $ trim arg else Left "todoタスクのタイトルを入力してください"
  | cmd == "delete" = Delete <$> parseId (trim arg)
  | cmd == "done" = Done <$> parseId (trim arg)
  | cmd == "exit" = if null arg then Right Exit else Left "exitに引数は不要です"
  | otherwise = Left "失敗しました"

runCommand :: Command -> [Task] -> CommandResult
-- ToDoリスト内のタスクを表示
runCommand List tasks = CommandResult tasks (heading ++ body tasks)
runCommand (Add title) tasks = CommandResult (tasks ++ [generateTask (generateTaskId tasks) title]) ("add task: " ++ title)
-- タスクリストから指定したIDを持つタスクを削除
runCommand (Delete tid) tasks = CommandResult (filter (\task -> taskId task /= tid) tasks) ("delete task: " ++ show tid)
-- タスクリストから指定したIDを持つタスクを完了状態に変更
runCommand (Done tid) tasks = CommandResult (map (\task -> if taskId task == tid then task {taskDone = True} else task) tasks) ("done task: " ++ show tid)
-- ToDoリストアプリケーションの再帰終了用
runCommand Exit _ = Quit
