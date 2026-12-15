{-# LANGUAGE NoFieldSelectors, DeriveGeneric, DerivingStrategies, DeriveAnyClass #-}
module Kyyn.Evolution.Proposal
  ( ProposedStep(..), RecipeProposal(..), AssertionEdit(..) ) where

import Kyyn.AssertionEdit (AssertionEdit(..))
import Kyyn.Types.Evolution (Rationale)

-- | Ordered changes sharing one explanation and its evidence citations.
data ProposedStep edits = ProposedStep Rationale [edits] deriving (Eq, Show)

-- | Proposed assertion edits and the complete next state of the selected recipe.
data RecipeProposal edits state = RecipeProposal
  { steps :: [ProposedStep edits], state :: state } deriving (Eq, Show)
