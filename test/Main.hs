module Main where

import Commands
import Task
import Test.Tasty
import Test.Tasty.HUnit

main :: IO ()
main = defaultMain tests

tests :: TestTree
tests =
  testGroup
    "todo-haskell"
    [ parseTests,
      commandTests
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
    "checkCommand & runCommand"
    [ testCase "list コマンド 成功" $ checkCommand ("list", "") @?= Right List,
      testCase "list コマンド 失敗" $ checkCommand ("list", "arg") @?= Left "listに引数は不要です",
      testCase "Add コマンド 成功" $ checkCommand ("add", "todo title") @?= Right (Add "todo title"),
      testCase "Add コマンド 失敗" $ checkCommand ("add", "") @?= Left "todoタスクのタイトルを入力してください",
      testCase "Delete コマンド 成功" $ checkCommand ("delete", "1") @?= Right (Delete $ TaskId 1),
      testCase "Delete コマンド 失敗" $ checkCommand ("delete", "") @?= Left "引数には正数を指定してください",
      testCase "Done コマンド 成功" $ checkCommand ("done", "2") @?= Right (Done $ TaskId 2),
      testCase "Done コマンド 失敗" $ checkCommand ("done", "") @?= Left "引数には正数を指定してください",
      testCase "exit コマンド" $ runCommand Exit [] @?= Quit
    ]
