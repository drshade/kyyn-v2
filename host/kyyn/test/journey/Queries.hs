{-# LANGUAGE OverloadedStrings #-}
module Queries where

import qualified Data.Text as Text

import Kyyn.Mandate (Caller)
import Kyyn.Root
import Kyyn.Schema
import qualified TodoSchemaV1 as Schema

type Input = Text.Text
type Result = Text.Text
type DoneResult = Bool

metadata :: SchemaMetadata
metadata = SchemaMetadata [] []

titleFor :: Caller -> Input -> Query Result
titleFor _ identity = do
  found <- lookupOne (either (error . show) id (parseEntityId identity)) todo
  pure (case found of Just (Schema.Todo title _) -> title; Nothing -> "")

isDone :: Caller -> Input -> Query DoneResult
isDone _ identity = do
  found <- lookupOne (either (error . show) id (parseEntityId identity)) todo
  pure (case found of Just (Schema.Todo _ Schema.Done) -> True; _ -> False)
