{-# LANGUAGE GeneralizedNewtypeDeriving, OverloadedStrings, ScopedTypeVariables, TypeApplications #-}
module Kyyn.Evolution.Preparation
  ( Working(..), Preparation, runPlan, readSnapshot, mutateSnapshot, withSources
  , readRecipeState, migrateRecipe, retireRecipe
  ) where

import Control.Monad (when)
import GHC.Stack (HasCallStack, withFrozenCallStack)
import Control.Monad.Trans.State.Strict (StateT(..), runStateT, get)
import Control.Monad.Trans.Class (lift)
import Data.Text (Text)
import Kyyn.Types.Assertion (Knowledge)
import Kyyn.Types.Vocabulary (Vocabulary)
import Kyyn.Contract (Contract)
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.KnowledgeBase (RecipeId(..), Recipe(..))
import Kyyn.Types.Evolution (EvolutionFailure(..), Rationale, Declaration)
import Kyyn.Recipe.Internal (RecipeDefinition(..), RecipeType(..))
import Kyyn.Evolution.Stored

data Working = Working Vocabulary Knowledge deriving (Eq,Show)
newtype Preparation root a = Preparation (StateT (Snapshot Working,[Boundary Working]) (Either EvolutionFailure) a)
  deriving (Functor, Applicative, Monad)
runPlan :: Preparation root a -> Snapshot Working -> Either EvolutionFailure (a,Snapshot Working,[Boundary Working])
runPlan (Preparation action) snapshot = do
  (value,(result,observations)) <- runStateT action (snapshot,[])
  pure (value,result,observations)

-- | Attach claims to exactly one mutation. Scope the observation list to
-- this action so surrounding mutations do not count and reads retain their result.
withSources :: HasCallStack => [Declaration Text] -> Preparation root a -> Preparation root a
withSources claims action = Preparation $ StateT $ \(before,prior) -> do
  let reject reason = Left (EvolutionFailure [withFrozenCallStack (declarationError reason)])
  when (null claims) (reject "withSources requires at least one declaration")
  withFrozenCallStack (checkDeclarationPaths claims)
  (value,result,observed) <- runPlan action before
  case observed of
    [Observation Authored why inner old new] ->
      pure (value,(result,prior ++ [Observation Authored why (claims ++ inner) old new]))
    _ -> reject "withSources requires exactly one preparation mutation"

readSnapshot :: (Snapshot Working -> Either EvolutionFailure a) -> Preparation root a
readSnapshot action = Preparation $ do
  (snapshot,_) <- get
  lift (action snapshot)

mutateSnapshot :: Rationale -> (Snapshot Working -> Either EvolutionFailure (Snapshot Working)) -> Preparation root ()
mutateSnapshot rationale action = Preparation $ StateT $ \(before,observations) -> do
  after <- action before
  pure ((),(after, observations ++ [Observation Authored rationale [] before after]))

required :: Eq k => Text -> k -> [(k,a)] -> Either EvolutionFailure a
required label key entries = case [value | (name,value) <- entries, name == key] of
  [value] -> Right value
  _ -> failure ("Missing or duplicate " <> label)

readRecipeState :: Contract input => RecipeId -> Preparation root input
readRecipeState (RecipeId name) = readSnapshot $ \(Snapshot _ recipes) -> do
  StoredRecipe _ _ state <- required ("recipe " <> name) (FactId name) [(ident,value) | Fact ident value <- recipes]
  decodeStored state

migrateRecipe :: Contract input => Rationale -> RecipeId -> RecipeDefinition output
  -> (input -> Either EvolutionFailure output) -> Preparation root ()
migrateRecipe rationale (RecipeId name) (RecipeDefinition method (RecipeType typeName shape encode _)) convert =
  mutateSnapshot rationale $ \(Snapshot payload recipes) -> do
    StoredRecipe _ _ state <- required ("recipe " <> name) (FactId name) [(ident,value) | Fact ident value <- recipes]
    output <- decodeStored state >>= convert
    let selected = StoredRecipe method
          (case method of OpenAgent _ _ -> Just typeName; ClosedAgent _ _ -> Nothing)
          (RecordedValue shape (encode output))
    pure (Snapshot payload
      [Fact ident (if ident == FactId name then selected else value) | Fact ident value <- recipes])

retireRecipe :: Rationale -> RecipeId -> Preparation root ()
retireRecipe rationale (RecipeId name) = mutateSnapshot rationale $ \(Snapshot payload recipes) -> do
  _ <- required ("recipe " <> name) (FactId name) [(ident,value) | Fact ident value <- recipes]
  pure (Snapshot payload [value | value@(Fact ident _) <- recipes, ident /= FactId name])
