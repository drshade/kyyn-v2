module Kyyn.Domain.Mandate (LocalCaller(..), ReadDecision(..)) where

import Kyyn.Types.Assertion (Knowledge)
import Kyyn.Types.Mandate (Principal, Structure)

-- A local invocation cannot establish delegation.
data LocalCaller = Unspecified | Impersonate Principal | LocalOperator deriving (Eq, Show)

-- A finite read result and the flags for display. Never proof of write authority.
data ReadDecision = ReadDecision
  { visibleKnowledge :: Knowledge, permittedStructure :: [Structure]
  , mayManage :: Bool, mayCreate :: Bool, mayAccept :: Bool }
  deriving (Eq, Show)
