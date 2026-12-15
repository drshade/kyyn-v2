{-# LANGUAGE GeneralizedNewtypeDeriving, OverloadedStrings, ScopedTypeVariables, TypeApplications #-}
-- Internal module; the facade exports abstract Preparation and TargetField types.
module Kyyn.Evolution.Preparation
  ( Plan, runPlan, readSnapshot, mutateSnapshot, Preparation, TargetField(..), runPreparation, withSources
  , readCollection, migrateCollection, renameCollection, removeCollection, removeFact
  , readField, migrateField, putField, renameField, removeField
  , readRecipeState, migrateRecipe, retireRecipe
  ) where

import Control.Monad (unless, when)
import GHC.Stack (HasCallStack, withFrozenCallStack)
import Control.Monad.Trans.State.Strict (StateT(..), runStateT, get)
import Control.Monad.Trans.Class (lift)
import Data.List (nub, sort)
import Data.Text (Text)
import Kyyn.Contract (Contract)
import Kyyn.Types.Fact (Fact(..), FactId(..))
import Kyyn.Types.KnowledgeBase (RecipeId(..), Recipe(..))
import Kyyn.Types.Evolution (EvolutionFailure(..), Rationale, Declaration)
import Kyyn.Edit.Internal (Collection(..))
import Kyyn.Recipe.Internal (KnowledgeBase, RecipeDefinition(..), RecipeType(..))
import Kyyn.Evolution.Stored

type Preparation = Plan Collections
newtype Plan p root a = Preparation (StateT (Snapshot p,[Boundary p]) (Either EvolutionFailure) a)
  deriving (Functor, Applicative, Monad)
-- Generated only for residual fields; output is always checked with Contract.
newtype TargetField root value = TargetField Text

runPreparation :: Preparation root a -> StoredSnapshot
  -> Either EvolutionFailure (a,StoredSnapshot,[Observation])
runPreparation = runPlan

runPlan :: Plan p root a -> Snapshot p -> Either EvolutionFailure (a,Snapshot p,[Boundary p])
runPlan (Preparation action) snapshot = do
  (value,(result,observations)) <- runStateT action (snapshot,[])
  pure (value,result,observations)

-- | Attach claims to exactly one mutation. Scope the observation list to
-- this action so surrounding mutations do not count and reads retain their result.
withSources :: HasCallStack => [Declaration Text] -> Plan p root a -> Plan p root a
withSources claims action = Preparation $ StateT $ \(before,prior) -> do
  let reject reason = Left (EvolutionFailure [withFrozenCallStack (declarationError reason)])
  when (null claims) (reject "withSources requires at least one declaration")
  withFrozenCallStack (checkDeclarationPaths claims)
  (value,result,observed) <- runPlan action before
  case observed of
    [Observation Authored why inner old new] ->
      pure (value,(result,prior ++ [Observation Authored why (claims ++ inner) old new]))
    _ -> reject "withSources requires exactly one preparation mutation"

readSnapshot :: (Snapshot p -> Either EvolutionFailure a) -> Plan p root a
readSnapshot action = Preparation $ do
  (snapshot,_) <- get
  lift (action snapshot)

mutateSnapshot :: Rationale -> (Snapshot p -> Either EvolutionFailure (Snapshot p)) -> Plan p root ()
mutateSnapshot rationale action = Preparation $ StateT $ \(before,observations) -> do
  after <- action before
  pure ((),(after, observations ++ [Observation Authored rationale [] before after]))

required :: Eq k => Text -> k -> [(k,a)] -> Either EvolutionFailure a
required label key entries = case [value | (name,value) <- entries, name == key] of
  [value] -> Right value
  _ -> failure ("Missing or duplicate " <> label)

replace :: Eq k => k -> a -> [(k,a)] -> [(k,a)]
replace key value entries = (key,value) : filter ((/= key) . fst) entries

rename :: Eq k => k -> k -> a -> [(k,a)] -> Either EvolutionFailure [(k,a)]
rename source target value entries = do
  unless (source == target || target `notElem` map fst entries) (failure "Destination already exists")
  pure (replace target value (filter ((/= source) . fst) entries))

readCollection :: Contract input => Text -> Preparation root [Fact input]
readCollection name = readSnapshot $ \(StoredSnapshot _ collections _) ->
  required ("collection " <> name) name collections >>= traverse (\(Fact _ value) -> decodeFact value)

migrateCollection :: (Contract input, Contract output)
  => Rationale -> Text -> Collection (KnowledgeBase root) output
  -> ([Fact input] -> Either EvolutionFailure [Fact output]) -> Preparation root ()
migrateCollection rationale source (Collection target _) convert = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  old <- required ("collection " <> source) source collections
  input <- traverse (\(Fact _ value) -> decodeFact value) old
  output <- convert input
  let ids values = [name | Fact (FactId name) _ <- values]
  unless (length (ids output) == length (nub (ids output)) && sort (ids old) == sort (ids output))
    (failure "Collection migration must preserve exactly the input ID set")
  values <- traverse (\member@(Fact identity _) -> Fact identity <$> encodeFact member) output
  changed <- rename source target values collections
  pure (StoredSnapshot fields changed recipes)

renameCollection :: Rationale -> Text -> Collection (KnowledgeBase root) output -> Preparation root ()
renameCollection rationale source (Collection target _) = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  value <- required ("collection " <> source) source collections
  changed <- rename source target value collections
  pure (StoredSnapshot fields changed recipes)

removeCollection :: Rationale -> Text -> Preparation root ()
removeCollection rationale name = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  _ <- required ("collection " <> name) name collections
  pure (StoredSnapshot fields (filter ((/= name) . fst) collections) recipes)

removeFact :: Rationale -> Text -> FactId -> Preparation root ()
removeFact rationale name identity = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  values <- required ("collection " <> name) name collections
  _ <- required "fact" identity [(ident,value) | Fact ident value <- values]
  pure (StoredSnapshot fields (replace name [fact | fact@(Fact ident _) <- values, ident /= identity] collections) recipes)

readField :: Contract input => Text -> Preparation root input
readField name = readSnapshot $ \(StoredSnapshot fields _ _) -> required ("field " <> name) name fields >>= decodeStored

migrateField :: (Contract input, Contract output)
  => Rationale -> Text -> TargetField root output
  -> (input -> Either EvolutionFailure output) -> Preparation root ()
migrateField rationale source (TargetField target) convert = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  value <- required ("field " <> source) source fields >>= decodeStored >>= convert >>= encodeStored
  changed <- rename source target value fields
  pure (StoredSnapshot changed collections recipes)

putField :: Contract output => Rationale -> TargetField root output -> output -> Preparation root ()
putField rationale (TargetField target) output = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  value <- encodeStored output
  pure (StoredSnapshot (replace target value fields) collections recipes)

renameField :: Rationale -> Text -> TargetField root output -> Preparation root ()
renameField rationale source (TargetField target) = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  value <- required ("field " <> source) source fields
  changed <- rename source target value fields
  pure (StoredSnapshot changed collections recipes)

removeField :: Rationale -> Text -> Preparation root ()
removeField rationale name = mutateSnapshot rationale $ \(StoredSnapshot fields collections recipes) -> do
  _ <- required ("field " <> name) name fields
  pure (StoredSnapshot (filter ((/= name) . fst) fields) collections recipes)

readRecipeState :: Contract input => RecipeId -> Plan p root input
readRecipeState (RecipeId name) = readSnapshot $ \(Snapshot _ recipes) -> do
  StoredRecipe _ _ state <- required ("recipe " <> name) (FactId name) [(ident,value) | Fact ident value <- recipes]
  decodeStored state

migrateRecipe :: Contract input => Rationale -> RecipeId -> RecipeDefinition output
  -> (input -> Either EvolutionFailure output) -> Plan p root ()
migrateRecipe rationale (RecipeId name) (RecipeDefinition method (RecipeType typeName shape encode _)) convert =
  mutateSnapshot rationale $ \(Snapshot payload recipes) -> do
    StoredRecipe _ _ state <- required ("recipe " <> name) (FactId name) [(ident,value) | Fact ident value <- recipes]
    output <- decodeStored state >>= convert
    let selected = StoredRecipe method
          (case method of OpenAgent _ _ -> Just typeName; ClosedAgent _ _ -> Nothing)
          (RecordedValue shape (encode output))
    pure (Snapshot payload
      [Fact ident (if ident == FactId name then selected else value) | Fact ident value <- recipes])

retireRecipe :: Rationale -> RecipeId -> Plan p root ()
retireRecipe rationale (RecipeId name) = mutateSnapshot rationale $ \(Snapshot payload recipes) -> do
  _ <- required ("recipe " <> name) (FactId name) [(ident,value) | Fact ident value <- recipes]
  pure (Snapshot payload [value | value@(Fact ident _) <- recipes, ident /= FactId name])
