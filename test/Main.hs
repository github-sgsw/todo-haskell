module Main where

import Commands
import Parse
import Task
import Test.Tasty
import Test.Tasty.HUnit

sampleTasks :: [Task]
sampleTasks =
  [ Task (TaskId 1) "買い物" False,
    Task (TaskId 2) "ツーリング" True
  ]

deletedTasks :: [Task]
deletedTasks = [Task (TaskId 1) "買い物" False]

doneTasks :: [Task]
doneTasks =
  [ Task (TaskId 1) "買い物" True,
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
      addCommandTests,
      deleteCommandTests,
      doneCommandTests
    ]

parseTests :: TestTree
parseTests =
  testGroup
    "parseCommand & parseId"
    [ testCase "空白ありのコマンドを分割" $ parseCommand "add shopping" @?= ("add", "shopping"),
      testCase "空白なしのコマンドを分割" $ parseCommand "list" @?= ("list", ""),
      testCase "数字文字列を TaskId に変換" $ parseId "42" @?= Right (TaskId 42),
      testCase "負数はエラー" $ parseId "-2" @?= Left (InvalidTaskId "-2"),
      testCase "数字以外はエラー" $ parseId "abc" @?= Left (InvalidTaskId "abc"),
      testCase "空白文字はエラー" $ parseId "" @?= Left (InvalidTaskId "")
    ]

commandTests :: TestTree
commandTests =
  testGroup
    "checkCommand"
    [ testCase "list コマンド 成功" $ checkCommand ("list", "") @?= Right List,
      testCase "list コマンド 失敗" $ checkCommand ("list", "arg") @?= Left (UnexpectedArg "list"),
      testCase "add コマンド 成功" $ checkCommand ("add", "todo title") @?= Right (Add "todo title"),
      testCase "add コマンド 失敗" $ checkCommand ("add", "") @?= Left EmptyTitle,
      testCase "delete コマンド 成功" $ checkCommand ("delete", "1") @?= Right (Delete $ TaskId 1),
      testCase "delete コマンド 失敗" $ checkCommand ("delete", "") @?= Left (InvalidTaskId ""),
      testCase "done コマンド 成功" $ checkCommand ("done", "2") @?= Right (Done $ TaskId 2),
      testCase "done コマンド 失敗" $ checkCommand ("done", "") @?= Left (InvalidTaskId ""),
      testCase "exit コマンド 成功" $ checkCommand ("exit", "") @?= Right Exit,
      testCase "exit コマンド 失敗" $ checkCommand ("exit", "arg") @?= Left (UnexpectedArg "exit"),
      testCase "未知のコマンド 失敗" $ checkCommand ("unknown", "") @?= Left (UnknownCommand "unknown")
    ]

listCommandTests :: TestTree
listCommandTests =
  testGroup
    "List"
    [ testCase "タスク一覧の文字列を返却" $ runCommand List sampleTasks @?= CommandResult sampleTasks (heading ++ "1 | 買い物 |   \n2 | ツーリング | ✔\n"),
      testCase "タスクが無い場合、見出しのみを表示" $ runCommand List [] @?= CommandResult [] heading
    ]

addCommandTests :: TestTree
addCommandTests =
  testGroup
    "Add"
    [ testCase "新しいタスクが末尾に追加され最大ID+1" $ runCommand (Add "散歩") sampleTasks @?= CommandResult (sampleTasks ++ [Task (TaskId 3) "散歩" False]) "add task: 散歩",
      testCase "タスクが無い場合、追加するとIDは1" $ runCommand (Add "task init") [] @?= CommandResult [Task (TaskId 1) "task init" False] "add task: task init"
    ]

deleteCommandTests :: TestTree
deleteCommandTests =
  testGroup
    "Delete"
    [ testCase "指定したタスクIDを持つタスクを削除" $ runCommand (Delete $ TaskId 2) sampleTasks @?= CommandResult deletedTasks "delete task: TaskId 2",
      testCase "存在しないタスクIDの場合、何も削除しない" $ runCommand (Delete $ TaskId 3) sampleTasks @?= CommandResult sampleTasks "delete task: TaskId 3",
      testCase "タスクが無い場合、何もしない" $ runCommand (Delete $ TaskId 3) [] @?= CommandResult [] "delete task: TaskId 3"
    ]

doneCommandTests :: TestTree
doneCommandTests =
  testGroup
    "Done"
    [ testCase "指定したタスクIDを持つタスクを完了" $ runCommand (Done $ TaskId 1) sampleTasks @?= CommandResult doneTasks "done task: TaskId 1",
      testCase "既に完了のタスクに対して実行しても状態が変更されない" $ runCommand (Done $ TaskId 2) sampleTasks @?= CommandResult sampleTasks "done task: TaskId 2",
      testCase "存在しないタスクIDの場合、何もしない" $ runCommand (Done $ TaskId 3) sampleTasks @?= CommandResult sampleTasks "done task: TaskId 3",
      testCase "タスクが無い場合、何もしない" $ runCommand (Done $ TaskId 3) [] @?= CommandResult [] "done task: TaskId 3"
    ]
