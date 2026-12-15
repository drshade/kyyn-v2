{-# LANGUAGE OverloadedStrings #-}
module Validate where

import qualified Data.Text as Text
import qualified TodoSchemaV1 as Schema
import Kyyn.Schema (entityKey)
import KyynQueryBindings
import Kyyn.Validation

validate :: Root -> ValidationReport
validate root = ValidationReport
  [ Diagnostic Error "todo.blank-title" "A todo needs a title."
      (Just (AssertionLocation (entityKey identity) "todo" (Just "title")))
  | identity <- runQueryOn root (subjects todo)
  , Just (Schema.Todo title _) <- [runQueryOn root (lookupOne identity todo)]
  , Text.null title
  ]
