{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric, DeriveAnyClass, DerivingStrategies, OverloadedStrings #-}
module TodoSchemaV1 where

import GHC.Generics (Generic)
import Data.Text (Text)
import Kyyn.Schema

data Status = Open | InProgress | Done deriving stock (Eq, Show, Generic) deriving anyclass Contract
data Todo = Todo { title :: Text, status :: Status } deriving stock (Eq, Show, Generic) deriving anyclass Contract
todo :: AttributeDecl 'One Todo
todo = attribute "todo"

metadata :: SchemaMetadata
metadata = SchemaMetadata [RoleDecl "title" "Task" Title] [FieldRole "TodoSchemaV1.Todo" "title" "title"]
