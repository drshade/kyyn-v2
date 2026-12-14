module Kyyn.Schema
  ( Contract(..), Fact(..), FactId(..), SchemaMetadata(..), RoleDecl(..), FieldRole(..)
  , AttributeDecl, attribute, Cardinality(..), EntityId, entityId, entityKey, AttributeId, attributeIdFromText, attributeKey
  , CollectionDecl(..), Affordance(..)
  ) where

import Kyyn.Attribute (AttributeDecl, attribute)
import Kyyn.Types.Assertion (Cardinality(..), EntityId, entityId, entityKey, AttributeId, attributeIdFromText, attributeKey)
import Kyyn.Contract (Contract(..))
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.SchemaMetadata
  ( SchemaMetadata(..), RoleDecl(..), FieldRole(..), CollectionDecl(..), Affordance(..) )
