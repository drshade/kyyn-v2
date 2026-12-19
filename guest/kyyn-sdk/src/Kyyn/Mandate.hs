-- | Pure policies over the accepted root. Use 'runQueryOn' from Kyyn.Query
-- for relationships. Combine complete grants with (<>) starting at mempty.
module Kyyn.Mandate
  ( Principal, principalKey, Acting(..), Caller(..), representedPrincipal, Policy, Mandate(..), DataMandate(..)
  , Structure(..), Assertion, Scope, none, universal, union, intersection, complement
  , fullAccess, restrict, forEntities, forAttribute, forValues
  ) where

import Kyyn.AssertionQuery (Root)
import Kyyn.Attribute (Attribute, attributeId, decodeValue)
import Kyyn.Types.Assertion (Assertion(..), EntityId)
import Kyyn.Types.Mandate hiding (Caller(..))
import Kyyn.Types.Caller (Caller(..), representedPrincipal)

type Policy = Acting -> Root -> Maybe Mandate

-- | Select assertions by subject, including proposed subjects.
forEntities :: (EntityId -> Bool) -> Scope Assertion
forEntities select = Scope (\(Assertion entity _ _) -> Right (select entity))

-- | Select all values of the named attribute.
forAttribute :: Attribute c a -> Scope Assertion
forAttribute handle = Scope (\(Assertion _ key _) -> Right (key == attributeId handle))

-- | Select typed values. A changed representation of the same attribute
-- must remain an error even when this predicate is complemented.
forValues :: Attribute c a -> (a -> Bool) -> Scope Assertion
forValues handle select = Scope $ \(Assertion _ key value) ->
  if key /= attributeId handle then Right False else
    case decodeValue handle value of
      Left _ -> Left IncompatibleValue
      Right decoded -> Right (select decoded)
