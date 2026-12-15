{-# LANGUAGE RankNTypes, OverloadedStrings #-}
module Kyyn.Evolution.KnowledgeBase
  ( KnowledgeBase, RecipeType, RecipeDefinition
  , assertions, onAssertions, openRecipe, unitRecipeType
  , createRecipe, updateRecipe, removeRecipe
  ) where

import Control.Monad.Trans.State.Strict (StateT(..))
import Kyyn.Types.StoredShape (StoredShape(..))
import Data.Text (Text)
import Data.Aeson (Value(..))
import Kyyn.Recipe.Internal
import Kyyn.Types.KnowledgeBase (Lifetime(..), Recipe(OpenAgent), RecipeId(..), NamedRecipe(..))
import Kyyn.Types.Diagnostic (errorDiagnostic)
import Kyyn.Types.Evolution (EvolutionFailure(..))
import Kyyn.Edit (Edit)
import Kyyn.Optics (Lens, lens)

-- | Focus the domain assertions, preserving recipes even when the root type changes.
assertions :: Lens (KnowledgeBase a) (KnowledgeBase b) a b
assertions = lens (\(KnowledgeBase value _) -> value)
  (\(KnowledgeBase _ recipes) value -> KnowledgeBase value recipes)

-- | Apply a fallible domain transformation while keeping recipes unchanged.
onAssertions :: (a -> Either EvolutionFailure b)
  -> KnowledgeBase a -> Either EvolutionFailure (KnowledgeBase b)
onAssertions transform (KnowledgeBase value recipes) =
  (\after -> KnowledgeBase after recipes) <$> transform value

-- | Instructions for an open agent, with an explicit recipe state type.
openRecipe :: RecipeType state -> Text -> RecipeDefinition state
openRecipe state instructions = RecipeDefinition (OpenAgent Ordinary instructions) state

-- | The state binding for a recipe that needs no remembered state.
unitRecipeType :: RecipeType ()
unitRecipeType = RecipeType "()"
  (StoredRecord []) (\() -> Object mempty) decode
  where
    decode (Object fields) | null fields = Right ()
    decode _ = Left "Expected unit state"

-- | Create a recipe with its initial state. Refuses an existing recipe ID.
createRecipe :: RecipeId -> RecipeDefinition state -> state
  -> Edit (KnowledgeBase root) ()
createRecipe selected@(RecipeId ident) definition state = StateT $ \(KnowledgeBase root recipes) ->
  if any (\(NamedRecipe key _) -> key == selected) recipes
    then failure "recipe.duplicate" ident "Recipe already exists"
    else Right ((), KnowledgeBase root (recipes ++ [NamedRecipe selected (storeRecipe definition state)]))

-- | Update a recipe's definition and state together, optionally migrating its
-- state type. An instruction-only change uses the same type and Right.
updateRecipe :: RecipeType before -> RecipeId -> RecipeDefinition after
  -> (before -> Either EvolutionFailure after) -> Edit (KnowledgeBase root) ()
updateRecipe before selected after transform = StateT $ \(KnowledgeBase root recipes) -> do
  old <- selectedRecipe selected recipes
  value <- readRecipeState selected before old >>= transform
  let changed = storeRecipe after value
  pure ((), KnowledgeBase root [if key == selected then NamedRecipe key changed else task |
    task@(NamedRecipe key _) <- recipes])

-- | Remove a recipe and its state. Refuses a missing or ambiguous recipe ID.
removeRecipe :: RecipeId -> Edit (KnowledgeBase root) ()
removeRecipe selected = StateT $ \(KnowledgeBase root recipes) -> do
  _ <- selectedRecipe selected recipes
  pure ((), KnowledgeBase root [task | task@(NamedRecipe key _) <- recipes, key /= selected])

selectedRecipe :: RecipeId -> [NamedRecipe StoredRecipe] -> Either EvolutionFailure StoredRecipe
selectedRecipe selected@(RecipeId ident) recipes = case [value | NamedRecipe key value <- recipes, key == selected] of
  [value] -> Right value
  [] -> failure "recipe.missing" ident "Recipe does not exist"
  _ -> failure "recipe.ambiguous" ident "More than one recipe has this ID"

failure :: Text -> Text -> Text -> Either EvolutionFailure a
failure code ident message = Left (EvolutionFailure
  [errorDiagnostic code ("Recipe " <> ident <> ": " <> message)])
