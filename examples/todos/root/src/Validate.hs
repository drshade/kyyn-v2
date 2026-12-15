{-# LANGUAGE OverloadedStrings #-}
module Validate where

import qualified Data.Text as Text
import qualified TodoSchemaV1 as Schema
import Kyyn.Root
import Kyyn.Validation

validate :: Root -> ValidationReport
validate root = ValidationReport
  [ Diagnostic Error "todo.blank-title" "A todo needs a title."
      (Just (assertionLocation identity (attributeId todo) (Just "title")))
  | identity <- runQueryOn root (entities todo)
  , Just (Schema.Todo title _) <- [runQueryOn root (lookupOne identity todo)]
  , Text.null title
  ]
