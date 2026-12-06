module Parse where

import Data.List.Extra
import Numeric.Natural
import Task
import Text.Read

-- | コマンド入力のパース・バリデーションエラー
data ParseError = UnknownCommand String | UnexpectedArg String | EmptyTitle | InvalidTaskId String deriving (Eq, Show)

-- | 文字列をコマンドと引数のタプルに分割
parseCommand :: String -> (String, String)
parseCommand = word1

-- | 引数が1以上の正数かどうかをチェックしてTaskIdを生成
parseId :: String -> Either ParseError TaskId
parseId str = case readMaybe str :: Maybe Natural of
  Just n | n > 0 -> Right $ TaskId n
  _ -> Left $ InvalidTaskId str

-- | ParseError を表示用メッセージに変換
formatParseError :: ParseError -> String
formatParseError (UnknownCommand cmd) = "不明なコマンドです: " ++ cmd
formatParseError (UnexpectedArg cmd) = cmd ++ " に引数は不要です"
formatParseError EmptyTitle = "todoタスクのタイトルを入力してください"
formatParseError (InvalidTaskId str) = "引数には1以上の正数を指定してください: " ++ str
