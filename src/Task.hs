{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Task where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)

newtype TaskId = TaskId Int deriving (Eq, Generic, Show)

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
