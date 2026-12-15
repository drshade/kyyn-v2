{-# LANGUAGE OverloadedStrings #-}
module Kyyn.Evolution
  ( Evolution, TargetEdits, prepare, step, edit, declare, identityEvolution, Preparation, withSources, readRecipeState, migrateRecipe, retireRecipe
  , readAttributeValues, removeAttribute, migrateAttribute, Rationale(..), EvolutionFailure(..), Declaration(..), Subject(..)
  , EvidenceRef(..), EvidenceId(..), RecipeId(..)
  , KnowledgeBase, RecipeType, RecipeDefinition, assertions, onAssertions
  , openRecipe, unitRecipeType, createRecipe, updateRecipe, removeRecipe
  , module Kyyn.Edit
  ) where

import Kyyn.Types.Evolution (Rationale(..), EvolutionFailure(..), Declaration(..), Subject(..))
import Kyyn.Types.Evidence (EvidenceRef(..), EvidenceId(..))
import Kyyn.Types.KnowledgeBase (RecipeId(..))
import Kyyn.AssertionEdit (Evolution, Preparation, prepare, identityEvolution, readAttributeValues, removeAttribute, migrateAttribute)
import Kyyn.Evolution.Target (TargetEdits, step, edit, declare)
import Kyyn.Evolution.Preparation (withSources, readRecipeState, migrateRecipe, retireRecipe)
import Kyyn.Evolution.KnowledgeBase
import Kyyn.Edit
