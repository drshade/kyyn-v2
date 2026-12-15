{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Schema
  ( Contract(..), SchemaMetadata(..), RoleDecl(..), RoleAssignment(..)
  , AttributeDecl, Attribute, attribute, Cardinality(..), EntityId, parseEntityId, entityLiteral, entityKey
  , AttributeId, parseAttributeId, attributeKey
  , Affordance(..)
  ) where

import GHC.Stack (HasCallStack)
import Data.Text (Text)
import Kyyn.Types.Diagnostic (Diagnostic, errorDiagnostic)
import qualified Kyyn.Types.Assertion as K
import Kyyn.Attribute (AttributeDecl, Attribute, attribute)
import Kyyn.Types.Assertion (Cardinality(..), EntityId, entityKey, AttributeId, attributeKey)
import Kyyn.Contract (Contract(..))
import Kyyn.Types.SchemaMetadata
  ( SchemaMetadata(..), RoleDecl(..), RoleAssignment(..), Affordance(..) )

-- | Check a stable subject key without requiring that the subject exists.
parseEntityId :: Text -> Either Diagnostic EntityId
parseEntityId = either (Left . errorDiagnostic "entity.invalid-id") Right . K.entityId

-- | For fixed keys in authored code. An empty literal raises an error at the
-- call site. Use parseEntityId for values supplied at runtime.
entityLiteral :: HasCallStack => Text -> EntityId
entityLiteral = either (error . show) id . parseEntityId

-- | Check an attribute key independently of a selected vocabulary.
parseAttributeId :: Text -> Either Diagnostic AttributeId
parseAttributeId = either (Left . errorDiagnostic "attribute.invalid-id") Right . K.attributeIdFromText
