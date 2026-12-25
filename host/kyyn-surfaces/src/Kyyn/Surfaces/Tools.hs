{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Surfaces.Tools (ToolOperation(..), ToolInput(..), toolListResult, toolResult, publicToolResult) where

import Kyyn.Domain.Git (GitRevision)
import Data.Aeson (Value, object, (.=))
import Data.Coerce (coerce)
import qualified Data.Text as Text
import Kyyn.Domain.Model (ModelConfiguration(..))
import Kyyn.Domain.Secret (secretNameText)
import Kyyn.Domain.Plugin (MethodName(..))
import Kyyn.Domain.Tool (ToolDescriptor(..))
import Kyyn.Surfaces.Result (Response, success)

data ToolOperation = List | ShowTool MethodName | RunTool MethodName ToolInput
data ToolInput = LocalDhall String | ReviewedJson GitRevision Value

toolListResult :: [ToolDescriptor] -> Response
toolListResult tools = success
  (object ["tools" .= [object ["name" .= (coerce name :: String),"description" .= description]
    | ToolDescriptor name description _ _ <- tools]])
  (if null tools then ["No registered tools."] else
    [coerce name ++ "  " ++ description | ToolDescriptor name description _ _ <- tools])

publicToolResult :: MethodName -> String -> Text.Text -> Text.Text -> Response
publicToolResult name description input output = success
  (object ["name" .= (coerce name :: String),"description" .= description,
    "inputType" .= input,"resultType" .= output])
  [coerce name ++ " — " ++ description,"Input: " ++ Text.unpack input,"Result: " ++ Text.unpack output]

toolResult :: MethodName -> String -> Text.Text -> Text.Text -> Maybe ModelConfiguration -> Response
toolResult name description input output configuration = success
  (object ["name" .= (coerce name :: String),"description" .= description,
    "inputType" .= input,"resultType" .= output,"model" .= fmap modelValue configuration])
  [coerce name ++ " — " ++ description,"Input: " ++ Text.unpack input,"Result: " ++ Text.unpack output,
   maybe "Model: not configured (the model field in root/kb.dhall)" modelText configuration]
  where
    modelValue (ModelConfiguration provider model credential) = object
      ["provider" .= show provider,"model" .= model,"credential" .= secretNameText credential]
    modelText (ModelConfiguration provider model credential) =
      "Model: " ++ show provider ++ "/" ++ model ++ " (secret: " ++ secretNameText credential ++ ")"
