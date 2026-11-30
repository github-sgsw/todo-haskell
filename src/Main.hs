module Main where

import Data.Char
import Data.List.Extra
import Text.Read (readMaybe)

newtype TaskId = TaskId Int deriving (Eq, Show)

data Task = Task {
  taskId :: TaskId,
  taskTitle :: String,
  taskDone :: Bool
}
  deriving (Eq, Show)

data Command = List | Add String | Delete TaskId | Done TaskId | Exit deriving (Eq, Show)

-- | 文字列をコマンドと引数のタプルにパース
parseCommand :: String -> (String, String)
parseCommand input = break isSpace $ trim input

-- | 引数が数字かどうかをチェックしてTaskIdを生成
parseId :: String -> Either String TaskId
parseId str = case readMaybe str :: Maybe Int of
  Just n -> Right (TaskId n)
  Nothing -> Left "引数には数字を指定してください"

-- | パース済みの入力からCommandを生成
checkCommand :: (String, String) -> Either String Command
checkCommand (cmd, arg)
  | cmd == "list" = if null arg then Right (List) else Left "listに引数は不要です"
  | cmd == "add" = if not $ null arg then Right (Add (trim arg)) else Left "todoタスクのタイトルを入力してください"
  | cmd == "delete" = do
      num <- parseId $ trim arg
      Right (Delete num)
  | cmd == "done" = do
      num <- parseId $ trim arg
      Right (Done num)
  | cmd == "exit" = Right (Exit)
  | otherwise = Left "失敗しました"

main :: IO ()
main = do
  input <- getLine
  print $ checkCommand $ parseCommand input
