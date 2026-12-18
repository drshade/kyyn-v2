{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Surfaces.Mcp (ReadRequest(..), definitions, decodeRequest) where

import Data.Aeson (Value(..), toJSON, object, (.=))
import qualified Data.Aeson.KeyMap as Keys
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Kyyn.Surfaces.Cli as Cli
import qualified MCP.Protocol.Types as M

-- Only this closed catalogue is callable. No argument selects a KB, caller,
-- revision, workspace, executable or arbitrary CLI command.
data ReadRequest = Discover Cli.Command | Execute String Value
data Tool = Tool Text Text [(Text,Value)] (Map.Map Text Value -> Maybe ReadRequest)

catalogue :: [Tool]
catalogue =
  [ simple "kb_show" "Read the knowledge base manifesto." (Cli.Kb Cli.ShowKb)
  , simple "schema_list" "List public types." (schema (Cli.ListSchemas Nothing))
  , named "schema_show" "Describe a type and its field roles." (\n -> schema (Cli.ShowSchema n Nothing))
  , simple "attribute_list" "List registered attributes." (attribute (Cli.ListAttributes Nothing))
  , named "attribute_show" "Describe an attribute and its projections." (\n -> attribute (Cli.ShowAttribute n Nothing))
  , simple "projection_list" "List projections with their selections and inputs." (projection (Cli.ListProjections Nothing))
  , named "projection_show" "Describe one projection." (\n -> projection (Cli.ShowProjection n Nothing))
  , simple "query_list" "List registered read-only queries." (query (Cli.ListQueries Nothing))
  , named "query_show" "Describe a query and its input and result types." (\n -> query (Cli.ShowQuery n Nothing))
  , Tool "query_execute" "Run a registered query on visible data. Supply a JSON input value, e.g. {} for an empty record."
      [nameField,("input",object [])] $ \args -> Execute <$> name args <*> Map.lookup "input" args
  ]
  where
    schema = Cli.Root . Cli.RootSchema
    attribute = Cli.Root . Cli.RootAttribute
    projection = Cli.Root . Cli.RootAssertion
    query = Cli.Root . Cli.RootQuery
    nameField = ("name",object ["type" .= String "string","minLength" .= (1 :: Int)])
    name args = case Map.lookup "name" args of
      Just (String n) | not (Text.null n) -> Just (Text.unpack n)
      _ -> Nothing
    simple key description command = Tool key description [] (const (Just (Discover command)))
    named key description command = Tool key description [nameField] (fmap (Discover . command) . name)

definition :: Tool -> M.ToolDefinition
definition (Tool key description fields _) = (M.mkToolDefinition key description shape)
  { M.toolDefinitionAnnotations = Just M.defaultToolAnnotations { M.toolReadOnlyHint = Just True } }
  where
    shape = M.schema $ M.SchemaRaw $ Keys.fromList
      [ ("type",String "object"), ("properties",toJSON (Map.fromList fields))
      , ("required",toJSON (map fst fields)), ("additionalProperties",Bool False) ]

definitions :: [M.ToolDefinition]
definitions = map definition catalogue

decodeRequest :: Text -> Map.Map Text Value -> Maybe ReadRequest
decodeRequest key args = case [tool | tool@(Tool k _ _ _) <- catalogue, key == k] of
  [Tool _ _ fields decode] | Map.keysSet args == Map.keysSet (Map.fromList fields) -> decode args
  _ -> Nothing
