{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Schema
  ( Contract(..), Fact(..), FactId(..), SchemaMetadata(..), RoleDecl(..), FieldRole(..)
  , AttributeDecl, Attribute, attribute, Cardinality(..), EntityId, entityId, entityKey, AttributeId, attributeIdFromText, attributeKey
  , CollectionDecl(..), Affordance(..)
  ) where

import Data.Text (Text)
import Kyyn.Types.Diagnostic (Diagnostic, errorDiagnostic)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Attribute (AttributeDecl, Attribute, attribute)
import Kyyn.Types.Assertion (Cardinality(..), EntityId, entityKey, AttributeId, attributeKey)
import Kyyn.Contract (Contract(..))
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.SchemaMetadata
  ( SchemaMetadata(..), RoleDecl(..), FieldRole(..), CollectionDecl(..), Affordance(..) )

-- | Check a stable subject key without requiring that the subject exists.
entityId :: Text -> Either Diagnostic EntityId
entityId = either (Left . errorDiagnostic "entity.invalid-id") Right . K.entityId

-- | Check an attribute key independently of a selected vocabulary.
attributeIdFromText :: Text -> Either Diagnostic AttributeId
attributeIdFromText = either (Left . errorDiagnostic "attribute.invalid-id") Right . K.attributeIdFromText
