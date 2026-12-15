{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Types.SchemaMetadata
  ( Affordance(..), RoleDecl(..), FieldRole(..), SchemaMetadata(..)
  ) where

import Control.Applicative ((<|>))
import Data.Text (Text)
import Data.Aeson (ToJSON(..), FromJSON(..), Value, object, (.=), (.:))
import Data.Aeson.Types (Parser)
import Kyyn.Types.Json (exactObject)

-- | A host-understood presentation role: a title, timeline value or badge.
data Affordance = Title | Timeline | Badge deriving (Eq, Show)

-- | Declare a role by name, human-readable description and presentation affordance.
data RoleDecl = RoleDecl Text Text Affordance deriving (Eq, Show)

-- | Assign a named role to a field: record type name, field name, role name.
data FieldRole = FieldRole Text Text Text | AttributeRole Text Text deriving (Eq, Show)

data SchemaMetadata = SchemaMetadata [RoleDecl] [FieldRole] deriving (Eq, Show)

instance ToJSON SchemaMetadata where
  toJSON (SchemaMetadata roles assignments) = object
    ["roles" .= [object ["name" .= name,"description" .= description,
      "affordance" .= object ["tag" .= affordanceName affordance]] | RoleDecl name description affordance <- roles],
     "fields" .= map assignment assignments]
    where
      assignment (FieldRole record field role) = object ["type" .= record,"field" .= field,"role" .= role]
      assignment (AttributeRole key role) = object ["attribute" .= key,"role" .= role]

instance FromJSON SchemaMetadata where
  parseJSON = exactObject "schema metadata" ["roles","fields"] $ \record -> SchemaMetadata
    <$> (record .: "roles" >>= traverse (exactObject "role" ["name","description","affordance"] (\role -> RoleDecl
      <$> role .: "name" <*> role .: "description" <*> (role .: "affordance" >>= parseAffordance))))
    <*> (record .: "fields" >>= traverse parseAssignment)

parseAssignment :: Value -> Parser FieldRole
parseAssignment v =
  exactObject "field role" ["type","field","role"] (\f -> FieldRole
    <$> f .: "type" <*> f .: "field" <*> f .: "role") v <|>
  exactObject "attribute role" ["attribute","role"] (\f -> AttributeRole
    <$> f .: "attribute" <*> f .: "role") v

affordanceName :: Affordance -> Text
affordanceName Title = "Title"
affordanceName Timeline = "Timeline"
affordanceName Badge = "Badge"

parseAffordance :: Value -> Parser Affordance
parseAffordance = exactObject "affordance" ["tag"] $ \record -> do
  name <- record .: "tag" :: Parser Text
  case name of
    "Title" -> pure Title
    "Timeline" -> pure Timeline
    "Badge" -> pure Badge
    _ -> fail "Unknown affordance"
