module Kyyn.Domain.AssertionProposal (AssertionProposal(..), AssertionProposalStep(..), AssertionEffects(..), allActions) where

import Kyyn.Types.Assertion (Changes)
import Data.Aeson (Value)
import Kyyn.Domain.Value (CheckedValue)
import Kyyn.Types.Evolution (Rationale)

-- | Assertion edits are checked against the selected vocabulary.
data AssertionProposalStep = AssertionProposalStep Rationale [Value] deriving (Eq, Show)
-- Ordered explicit edits (including replacements), then the step's net effect.
data AssertionEffects = AssertionEffects [Changes] Changes deriving (Eq, Show)

allActions :: [AssertionEffects] -> [Changes]
allActions = concatMap (\(AssertionEffects edits net) -> edits ++ [net])

data AssertionProposal = AssertionProposal [AssertionProposalStep] CheckedValue deriving (Eq, Show)
