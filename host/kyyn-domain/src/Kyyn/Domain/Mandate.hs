module Kyyn.Domain.Mandate (LocalCaller(..), ReadCaller(..), readIdentity, ReadDecision(..)) where

import Kyyn.Types.Assertion (Knowledge)
import Kyyn.Types.Mandate (Principal, Structure)
import Kyyn.Types.Caller (Caller(..))

-- Policy-required readers cannot be supplied to local write operations.
data LocalCaller = Unspecified | Impersonate Principal | LocalOperator deriving (Eq, Show)

data ReadCaller = LocalRead LocalCaller | PolicyRequired Principal deriving (Eq, Show)

readIdentity :: ReadCaller -> Caller
readIdentity (LocalRead Unspecified) = Anonymous
readIdentity (LocalRead LocalOperator) = Operator
readIdentity (LocalRead (Impersonate who)) = Identified who
readIdentity (PolicyRequired who) = Identified who

-- A finite read result and the flags for display. Never proof of write authority.
data ReadDecision = ReadDecision
  { visibleKnowledge :: Knowledge, permittedStructure :: [Structure]
  , mayManage :: Bool, mayCreate :: Bool, mayAccept :: Bool }
  deriving (Eq, Show)
