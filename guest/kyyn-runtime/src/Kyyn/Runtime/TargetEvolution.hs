{-# LANGUAGE GADTs, OverloadedStrings #-}
module Kyyn.Runtime.TargetEvolution (recipeCodecs, recipeSteps, RecipeBinding(..), definitionBinding) where

import Kyyn.Types.Evolution (EvolutionFailure)
import Kyyn.Recipe.Evolution (RecipeEvolution(..))
import Control.Monad.Trans.State.Strict (StateT(..), runStateT)
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Control.Monad (unless)
import qualified Data.Text as Text
import Kyyn.Types.KnowledgeBase (Lifetime(..), Recipe(..), RecipeId(..), FlowEntryRef(..))
import Kyyn.Types.GuestBuild (RecipeReference(..))
import Kyyn.Types.StoredShape
import Kyyn.Recipe.Internal (RecipeType(..), RecipeDefinition(..))
import qualified Kyyn.Recipe.Internal as Typed
import Kyyn.Evolution.Stored
import Kyyn.Evolution.Target
-- The selected method/type reference identifies its generated codec. Open
-- instructions are data, so changing their text does not change state binding.
data RecipeBinding where
  RecipeBinding :: RecipeReference -> RecipeType state -> RecipeBinding

definitionBinding :: RecipeDefinition state -> RecipeBinding
definitionBinding (RecipeDefinition method binding@(RecipeType name _ _ _)) = RecipeBinding
  (case method of OpenAgent _ _ -> OpenState name; ClosedAgent Ordinary (FlowEntryRef flow) -> ClosedFlow flow; ClosedAgent (Interactive _) (FlowEntryRef flow) -> InteractiveFlow flow) binding

recipeCodecs :: [RecipeBinding] -> (StoredRecipe -> Either EvolutionFailure Typed.StoredRecipe,
  Typed.StoredRecipe -> Either EvolutionFailure StoredRecipe)
recipeCodecs bindings = (decodeRecipe,encodeRecipe)
  where
    key (OpenAgent _ _) (Just name) = Right (OpenState name)
    key (ClosedAgent Ordinary (FlowEntryRef name)) Nothing = Right (ClosedFlow name)
    key (ClosedAgent (Interactive _) (FlowEntryRef name)) Nothing = Right (InteractiveFlow name)
    key _ _ = failure "Invalid stored recipe definition"
    select reference = case [binding | binding@(RecipeBinding actual _) <- bindings, actual == reference] of
      [binding] -> Right binding
      _ -> failure "Recipe definition has no unique target state binding"
    decodeRecipe (StoredRecipe method authored (RecordedValue actual value)) = do
      reference <- key method authored
      RecipeBinding _ binding@(RecipeType _ shape _ decode) <- select reference
      unless (canonicalShape actual == canonicalShape shape) (failure "Recipe state shape differs from target")
      state <- either (failure . Text.pack) Right (decode value)
      pure (Typed.storeRecipe (RecipeDefinition method binding) state)
    encodeRecipe (Typed.StoredRecipe definition value) = do
      let method = Typed.recipeMethod definition
          authored = case definition of
            Typed.OpenDefinition _ _ name -> Just name
            Typed.ClosedDefinition _ _ -> Nothing
      reference <- key method authored
      RecipeBinding _ (RecipeType _ shape encode decode) <- select reference
      state <- either (failure . Text.pack) Right (decode value)
      pure (StoredRecipe method authored (RecordedValue shape (encode state)))

recipeSteps :: Text.Text -> RecipeType state -> RecipeEvolution root state -> TargetEdits root
recipeSteps identity stateType (RecipeEvolution steps) =
  foldMap (\(reason,action) -> edit reason (selected action)) steps
  where
    selected action = StateT $ \(Typed.KnowledgeBase root states) -> do
      original <- case [state | Fact (FactId name) state <- states, name == identity] of
        [state] -> Right state
        _ -> failure ("Recipe " <> identity <> " is missing or ambiguous")
      state <- Typed.readRecipeState (RecipeId identity) stateType original
      ((),(newRoot,newState)) <- runStateT action (root,state)
      let Typed.StoredRecipe definition _ = original
          changed = Typed.storeRecipe (Typed.RecipeDefinition (Typed.recipeMethod definition) stateType) newState
      pure ((),Typed.KnowledgeBase newRoot
        [Fact key (if name == identity then changed else value) | Fact key@(FactId name) value <- states])
