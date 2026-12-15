module Kyyn.Domain.FactProposal (FactProposal(..), FactProposalStep(..)) where

import Data.Aeson (Value)
import Kyyn.Domain.Value (CheckedValue)
import Kyyn.Types.Evolution (Rationale)

-- | Assertion edits are checked against the selected vocabulary.
data FactProposalStep = FactProposalStep Rationale [Value] deriving (Eq, Show)
data FactProposal = FactProposal [FactProposalStep] CheckedValue deriving (Eq, Show)
