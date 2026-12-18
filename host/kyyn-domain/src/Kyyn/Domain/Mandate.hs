module Kyyn.Domain.Mandate (LocalCaller(..), ReadCaller(..), ReadDecision(..)) where

import Kyyn.Types.Assertion (Knowledge)
import Kyyn.Types.Mandate (Principal, Structure)

-- Delegated readers cannot be supplied to local write operations.
data LocalCaller = Unspecified | Impersonate Principal | LocalOperator deriving (Eq, Show)

data ReadCaller = LocalRead LocalCaller | DelegatedRead Principal Principal deriving (Eq, Show)

-- A finite read result and the flags for display. Never proof of write authority.
data ReadDecision = ReadDecision
  { visibleKnowledge :: Knowledge, permittedStructure :: [Structure]
  , mayManage :: Bool, mayCreate :: Bool, mayAccept :: Bool }
  deriving (Eq, Show)
