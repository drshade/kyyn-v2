{-# LANGUAGE GADTs, OverloadedStrings #-}
-- | Run authored and recipe steps through the same all-or-nothing evaluator.
module Kyyn.Runtime.AssertionEvolution
  ( assert, retract, withdrawOne, queryEdit, AssertionEdit(..), applyAssertionEdit
  , Preparation, readAttributeValues, migrateAttribute, removeAttribute
  , Evolution, prepare, prepareWith, identityEvolution, recipeEvolution
  , evaluateEvolution, executeEvolution
  ) where

import Control.Monad (foldM)
import Control.Monad.Trans.State.Strict (execStateT)
import Data.Aeson (Value(..), object, (.=))
import Data.Aeson.Types (parseEither)
import Data.Text (Text)
import Kyyn.AssertionQuery (CheckedHandle, Root(..), openRoot)
import Kyyn.AssertionEdit
import Kyyn.Evolution.Preparation (runPlan)
import Kyyn.Evolution.Stored
import Kyyn.Evolution.Target (TargetEdits(..), checkIds, recipeContext)
import Kyyn.Recipe.Evolution (RecipeEvolution)
import qualified Kyyn.Recipe.Internal as Typed
import Kyyn.Runtime.Evolution (rejectionValue)
import Kyyn.Runtime.Json (encodeWith)
import Kyyn.Runtime.Proposal (rationaleCodec)
import Kyyn.Runtime.Snapshot (encodeRecipes, decodeRecipes)
import Kyyn.Runtime.TargetEvolution (RecipeBinding, recipeCodecs, recipeSteps)
import Kyyn.Types.Evolution (EvolutionFailure, Rationale, declarationValue)
import Kyyn.Types.Fact (Fact(..))
import Kyyn.Types.SnapshotWire (EvolutionSnapshot(..), evolutionValue, parseEvolutionSnapshot)
import Kyyn.Types.Vocabulary (Vocabulary)

recipeEvolution :: Text -> Typed.RecipeType state -> RecipeEvolution Root state -> Evolution Root
recipeEvolution name binding = prepare (pure ()) . recipeSteps name binding

evaluateEvolution :: [CheckedHandle] -> [RecipeBinding] -> Rationale -> Evolution Root
  -> Snapshot Working -> Either EvolutionFailure (Snapshot Working,[Boundary Working])
evaluateEvolution handles bindings why (Evolution preparation finish) input = do
  (a,prepared@(Snapshot (Working vocabulary k) recipes),earlier) <- runPlan preparation input
  root <- either failure Right (openRoot vocabulary handles k)
  let (decode,encode) = recipeCodecs bindings
      convert codec (Fact key state) = Fact key <$> recipeContext key (codec state)
      record (Typed.KnowledgeBase (Root _ knowledge) states) = do
        checkIds states
        Snapshot (Working vocabulary knowledge) <$> traverse (convert encode) states
      apply (kb,before,steps) (reason,claims,action) = do
        changed <- execStateT action kb
        after <- record changed
        pure (changed,after,Observation Authored reason claims before after : steps)
      TargetEdits edits = finish a
  checkIds recipes
  kb <- Typed.KnowledgeBase root <$> traverse (convert decode) recipes
  projected <- record kb
  let projection = Observation TargetProjection why [] prepared projected
  (_,result,steps) <- foldM apply (kb,projected,[]) edits
  pure (result,earlier ++ (projection : reverse steps))

executeEvolution :: Vocabulary -> [CheckedHandle] -> [RecipeBinding] -> Rationale -> Evolution Root
  -> Value -> Either String Value
executeEvolution vocabulary handles bindings why evolution raw = do
  EvolutionSnapshot k states <- parseEither parseEvolutionSnapshot raw
  recipes <- decodeRecipes states
  let input = Snapshot (Working vocabulary k) recipes
  case evaluateEvolution handles bindings why evolution input of
    Left rejected -> rejectionValue rejected
    Right (result,observed) -> do
      final <- encode result
      steps <- traverse observation observed
      pure (object ["tag" .= String "Succeeded","value" .= object ["after" .= final,"steps" .= steps]])
  where
    encode (Snapshot (Working _ k) states) = encodeRecipes states >>= evolutionValue . EvolutionSnapshot k
    observation (Observation origin reason claims before after) = do
      old <- encode before
      new <- encode after
      pure (object ["origin" .= String (case origin of Authored -> "authored"; TargetProjection -> "target-projection"),
        "declarations" .= map (declarationValue id) claims,"rationale" .= encodeWith rationaleCodec reason,
        "before" .= old,"after" .= new])
