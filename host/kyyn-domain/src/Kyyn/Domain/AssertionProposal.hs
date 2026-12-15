module Kyyn.Domain.AssertionProposal (AssertionProposal(..), AssertionProposalStep(..)) where

import Data.Aeson (Value)
import Kyyn.Domain.Value (CheckedValue)
import Kyyn.Types.Evolution (Rationale)

-- | Assertion edits are checked against the selected vocabulary.
data AssertionProposalStep = AssertionProposalStep Rationale [Value] deriving (Eq, Show)
data AssertionProposal = AssertionProposal [AssertionProposalStep] CheckedValue deriving (Eq, Show)
