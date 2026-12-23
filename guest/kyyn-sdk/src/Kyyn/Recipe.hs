{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE DuplicateRecordFields #-}
module Kyyn.Recipe
  ( RecipeInput(..), RecipeProposal(..), ProposedStep(..), AssertionEdit(..)
  , RecipeId(..), module Kyyn.Recipe.Edit
  ) where

import Kyyn.Types.Caller (Caller)
import Kyyn.Types.KnowledgeBase (RecipeId(..))
import Kyyn.AssertionEdit (AssertionEdit(..))
import Kyyn.Types.Evolution (Rationale)
import Kyyn.Recipe.Edit

-- | The initiating caller, accepted root, invocation arguments and the selected recipe's state.
data RecipeInput root input state = RecipeInput
  { caller :: Caller, root :: root, input :: input, state :: state }
  deriving (Eq, Show)

-- | Ordered changes sharing one explanation and its evidence citations.
data ProposedStep edits = ProposedStep Rationale [edits] deriving (Eq, Show)

-- | Proposed assertion edits and the complete next state of the selected recipe.
data RecipeProposal edits state = RecipeProposal
  { steps :: [ProposedStep edits], state :: state } deriving (Eq, Show)
