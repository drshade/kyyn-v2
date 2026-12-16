{-# LANGUAGE GADTs, OverloadedStrings #-}
-- | Run authored and recipe steps through the same all-or-nothing evaluator.
module Kyyn.Runtime.AssertionEvolution
  ( assert, withdraw, withdrawOne, queryEdit, AssertionEdit(..), applyAssertionEdit
  , Preparation, readAttributeValues, migrateAttribute, removeAttribute
  , Evolution, prepare, prepareWith, identityEvolution, recipeEvolution
  , targetEvolutionEntry, targetRecipeEvolutionEntry, targetProjectionEntry
  , evaluateEvolution, executeEvolution
  ) where

import Control.Monad (foldM)
import Kyyn.Contract (ProjectionError)
import Kyyn.Runtime.Entry (Entry, pureEntry)
import Kyyn.Runtime.AssertionQuery (CompiledRoot)
import Kyyn.Types.Guest (GuestEntry(..), EvolutionContracts(..), DescribedRoot(..))
import qualified Data.Aeson.KeyMap as Keys
import Data.List (sort)
import Control.Monad (unless)
import Control.Monad.Trans.State.Strict (execStateT)
import Data.Aeson (Key, Object, withObject, Value(..), object, (.=), (.:))
import Data.Aeson.Types (Parser, parseEither)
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
import Kyyn.Types.Evolution (EvolutionFailure, Rationale(..), declarationValue)
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..))
import Kyyn.Types.SnapshotWire (EvolutionSnapshot(..), evolutionValue, parseEvolutionSnapshot)
import Kyyn.Types.Vocabulary (Vocabulary)

recipeEvolution :: Text -> Typed.RecipeType state -> RecipeEvolution Root state -> Evolution Root
recipeEvolution name binding = prepare (pure ()) . recipeSteps (RecipeId name) binding

evaluateEvolution :: [CheckedHandle] -> [RecipeBinding] -> Rationale -> Evolution Root
  -> Snapshot Working -> Either EvolutionFailure (Snapshot Working,[Boundary Working])
evaluateEvolution handles bindings why (Evolution preparation finish) input = do
  (a,prepared@(Snapshot (Working vocabulary k) recipes),earlier) <- runPlan preparation input
  root <- either failure Right (openRoot vocabulary handles k)
  let (decode,encode) = recipeCodecs bindings
      convert codec (NamedRecipe key state) = NamedRecipe key <$> recipeContext key (codec state)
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

targetEvolutionEntry :: CompiledRoot -> [RecipeBinding] -> Evolution Root -> Either ProjectionError Entry
targetEvolutionEntry compiled recipes evolution =
  targetEntry "Evolution.evolution" compiled recipes (const (pure evolution)) []

targetRecipeEvolutionEntry :: CompiledRoot -> [RecipeBinding] -> Typed.RecipeType state
  -> RecipeEvolution Root state -> Either ProjectionError Entry
targetRecipeEvolutionEntry compiled recipes binding steps =
  targetEntry "Evolution.evolution" compiled recipes choose ["recipe"]
  where choose fields = (\identity -> recipeEvolution identity binding steps) <$> fields .: "recipe"

-- The host invokes this independently with the prepared snapshot.
targetProjectionEntry :: CompiledRoot -> [RecipeBinding] -> Either ProjectionError Entry
targetProjectionEntry compiled recipes =
  targetEntry "$evolution.project" compiled recipes (const (pure identityEvolution)) []

targetEntry :: Text -> CompiledRoot -> [RecipeBinding] -> (Object -> Parser (Evolution Root))
  -> [Key] -> Either ProjectionError Entry
targetEntry name compiled recipes choose extra = do
  (root@(DescribedRoot v _ _),handles) <- compiled
  let selected = TargetEvolutionContracts root
      parse = withObject "Evolution input" $ \fields -> do
        unless (sort (Keys.keys fields) == sort ("snapshot":"explanation":extra)) (fail "Invalid evolution input fields")
        (,,) <$> fields .: "snapshot" <*> fields .: "explanation" <*> choose fields
      run raw = do
        (snapshot,explanation,evolution) <- parseEither parse raw
        executeEvolution v handles recipes (Rationale explanation []) evolution snapshot
  pure (pureEntry (EvolutionEntry name selected) run)
