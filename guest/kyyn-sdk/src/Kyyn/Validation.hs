module Kyyn.Validation
  ( Diagnostic(..), Severity(..), DiagnosticLocation(..), ValidationReport(..), errorDiagnostic, assertionLocation
  ) where

import Data.Text (Text)
import Kyyn.Types.Assertion (EntityId, entityKey, AttributeId, attributeKey)
import Kyyn.Types.Diagnostic
  ( Diagnostic(..), Severity(..), DiagnosticLocation(..), ValidationReport(..), errorDiagnostic )

-- | Point at an assertion and optionally a field within its value.
assertionLocation :: EntityId -> AttributeId -> Maybe Text -> DiagnosticLocation
assertionLocation entity attribute = AssertionLocation (entityKey entity) (attributeKey attribute)
