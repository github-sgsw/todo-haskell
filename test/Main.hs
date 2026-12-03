module Main where

import Commands
import Task
import Test.Tasty
import Test.Tasty.HUnit

sampleTasks :: [Task]
sampleTasks =
  [ Task (TaskId 1) "買い物" False,
    Task (TaskId 2) "ツーリング" True
  ]

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "todo-haskell"
    [ parseTests,
      commandTests,
      listCommandTests,
      addCommandTests
    ]

parseTests :: TestTree
parseTests =
  testGroup
    "parseCommand & parseId"
    [ testCase "空白ありのコマンドを分割" $ parseCommand "add shopping" @?= ("add", "shopping"),
      testCase "空白なしのコマンドを分割" $ parseCommand "list" @?= ("list", ""),
      testCase "数字文字列を TaskId に変換" $ parseId "42" @?= Right (TaskId 42),
      testCase "負数はエラー" $ parseId "-2" @?= Left "引数には正数を指定してください",
      testCase "数字以外はエラー" $ parseId "abc" @?= Left "引数には正数を指定してください",
      testCase "空白文字はエラー" $ parseId "" @?= Left "引数には正数を指定してください"
    ]

commandTests :: TestTree
commandTests =
  testGroup
    "checkCommand"
    [ testCase "list コマンド 成功" $ checkCommand ("list", "") @?= Right List,
      testCase "list コマンド 失敗" $ checkCommand ("list", "arg") @?= Left "listに引数は不要です",
      testCase "add コマンド 成功" $ checkCommand ("add", "todo title") @?= Right (Add "todo title"),
      testCase "add コマンド 失敗" $ checkCommand ("add", "") @?= Left "todoタスクのタイトルを入力してください",
      testCase "delete コマンド 成功" $ checkCommand ("delete", "1") @?= Right (Delete $ TaskId 1),
      testCase "delete コマンド 失敗" $ checkCommand ("delete", "") @?= Left "引数には正数を指定してください",
      testCase "done コマンド 成功" $ checkCommand ("done", "2") @?= Right (Done $ TaskId 2),
      testCase "done コマンド 失敗" $ checkCommand ("done", "") @?= Left "引数には正数を指定してください",
      testCase "exit コマンド 成功" $ checkCommand ("exit", "") @?= Right Exit,
      testCase "exit コマンド 失敗" $ checkCommand ("exit", "arg") @?= Left "exitに引数は不要です"
    ]
listCommandTests :: TestTree
listCommandTests =
  testGroup
    "List"
    [ testCase "タスク一覧の文字列を返却" $
        runCommand List sampleTasks @?= CommandResult sampleTasks (heading ++ "1 | 買い物 |   \n2 | ツーリング | ✔\n"),
      testCase "タスクが無い場合、見出しのみを表示" $ runCommand List [] @?= CommandResult [] heading
    ]

addCommandTests :: TestTree
addCommandTests =
  testGroup
    "Add"
    [ testCase "新しいタスクが末尾に追加され最大ID+1" $
        runCommand (Add "散歩") sampleTasks @?= CommandResult (sampleTasks ++ [Task (TaskId 3) "散歩" False]) "add task: 散歩",
      testCase "タスクが無い場合、追加するとIDは1" $
        runCommand (Add "task init") [] @?= CommandResult [Task (TaskId 1) "task init" False] "add task: task init"
    ]
