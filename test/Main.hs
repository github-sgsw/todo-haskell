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
    [ testCase "list コマンド" $ checkCommand ("list", "") @?= Right List,
      testCase "exit コマンド" $ runCommand Exit [] @?= Quit
    ]
