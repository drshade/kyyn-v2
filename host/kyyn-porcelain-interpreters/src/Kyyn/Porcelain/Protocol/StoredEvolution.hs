{-# LANGUAGE OverloadedRecordDot #-}
-- | Execute a captured target guest against immutable stored data. No old code
-- or historical contract participates in evaluation or projection verification.
module Kyyn.Porcelain.Protocol.StoredEvolution (executeStoredEvolution) where

import Kyyn.Domain.EvolutionScope (Claim)
import Kyyn.Types.Wire (decodeWire)
import Control.Monad (unless, forM_)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.Aeson (object, (.=))
import Kyyn.Domain.Vocabulary (vocabularyId)
import Kyyn.Plumbing.Capability.DhallHandling (encodeValue)
import Kyyn.Types.Assertion.Snapshot (snapshotValue)
import Kyyn.Porcelain.Protocol.AssertionEvolution (readReply, states, EvolutionSource(..), checkEvolution)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Contract (rootType)
import Kyyn.Domain.CompiledProgram (CompiledProgram)
import Kyyn.Domain.CompiledEntry (compiledEntries, entryDescription)
import Kyyn.Domain.Guest (CheckedGuest, checkedEntries, InspectedSchema(..), InspectedVocabulary(..))
import Kyyn.Domain.Recipe (KnowledgeBase(..), StoredRecipe(..), RecipeDefinition(..), recipeMethod)
import Kyyn.Domain.StoredSnapshot (StoredSnapshot, RecordedRecipe(..), RecordedValue(..))
import Kyyn.Domain.SnapshotReport
import Kyyn.Domain.Root (Root(..))
import Kyyn.Domain.FileTree (FileTree, fileTree, files)
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..), Lifetime(..), FlowEntryRef(..))
import Kyyn.Domain.DataType (haskellType)
import qualified Kyyn.Types.Guest as G
import Kyyn.Types.SnapshotWire (EvolutionSnapshot(..), evolutionValue)
import Kyyn.Plumbing.Capability.Failure (Failure)
import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution, executeEntry)
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling)
import Kyyn.Porcelain.Capability.RootStore (RootStore, checkRootValue, checkRecipeValue, materializeRoot, encodeRootRecipes)
import Kyyn.Porcelain.Protocol.StoredSnapshot (readStoredSnapshot)
import Kyyn.Porcelain.Protocol.SnapshotWire (encodeSnapshotWire)

executeStoredEvolution :: (GuestExecution :> es, DhallHandling :> es, RootStore :> es, Failure :> es)
  => CompiledProgram -> CheckedGuest -> FileTree -> Rationale -> Maybe RecipeId -> StoredSnapshot
  -> Eff es (Either [Diagnostic] (Root,[SnapshotStep],[[Claim]]))
executeStoredEvolution program guest targetCode reason selectedRecipe input = runExceptT $ do
  target <- case [schema.checkedVocabulary | G.EvolutionEntry "Evolution.evolution" (G.TargetEvolutionContracts schema) <- checkedEntries guest] of
    [v] -> pure v
    _ -> bad "Expected one target-only evolution entry"
  unless ([vocabularyId schema.checkedVocabulary | G.EvolutionEntry "$evolution.project" (G.TargetEvolutionContracts schema) <- checkedEntries guest]
    == [vocabularyId target]) (bad "Projection entry does not describe the same vocabulary")
  original <- either bad pure (encodeSnapshotWire input)
  let mode = maybe Workspace (\(RecipeId name) -> SelectedRecipe name) selectedRecipe
  (raw,returned,observations) <- invoke mode "Evolution.evolution" original
  prepared <- case [before | (TargetProjection,_,_,before,_) <- observations] of
    [before] -> pure before
    _ -> bad "Expected exactly one target projection"
  -- Project the prepared boundary in a new process without authored steps.
  (projectRaw,projected,_) <- invoke ProjectionOnly "$evolution.project" prepared
  canonical <- materialize target projected >>= snapshotOf
  _ <- checked (checkEvolution ProjectionOnly target reason prepared canonical canonical projectRaw)
  result <- materialize target returned
  final <- snapshotOf result
  (report,claims) <- checked (checkEvolution mode target reason original canonical final raw)
  pure (result,report,claims)
  where
    invoke mode name snapshot = do
      entry <- case [selected | selected <- compiledEntries program guest,
        G.EvolutionEntry actual (G.TargetEvolutionContracts _) <- [entryDescription selected], actual == name] of
        [selected] -> pure selected
        _ -> bad "Missing or duplicate target evolution entry"
      wire <- either bad pure (evolutionValue snapshot)
      let Rationale explanation _ = reason
      bytes <- ExceptT (Right <$> executeEntry entry (object (["snapshot" .= wire,"explanation" .= explanation] ++
        ["recipe" .= identity | name == "Evolution.evolution", Just (RecipeId identity) <- [selectedRecipe]])))
      raw <- either bad pure (decodeWire bytes)
      (result,observed) <- checked (readReply mode raw)
      forM_ observed $ \(_,_,_,_,after) ->
        forM_ (states after) $ \(NamedRecipe _ (RecordedRecipe _ (RecordedValue shape value))) -> do
          _ <- ExceptT (encodeValue shape value)
          pure ()
      pure (raw,result,observed)
    materialize target snapshot@(EvolutionSnapshot knowledge _) = do
      value <- either bad pure (snapshotValue knowledge)
      root <- ExceptT (checkRootValue target value)
      recipes <- traverse checkState (states snapshot)
      ExceptT (materializeRoot target targetCode (KnowledgeBase root recipes))
    checkState (NamedRecipe identity (RecordedRecipe definition (RecordedValue _ value))) = do
      let method = recipeMethod definition
      contract <- stateContract definition
      let name = case definition of
            OpenRecipe _ _ authored -> authored
            ClosedRecipe _ _ -> haskellType (rootType contract)
      state <- ExceptT (checkRecipeValue contract value)
      pure (NamedRecipe identity (StoredRecipe method name contract state))
    stateContract definition = case [schema.contract | G.ContractEntry selected schema <- checkedEntries guest,
        selected == reference definition] of
      [contract] -> pure contract
      _ -> bad "Returned recipe has no unique compiler-described target state"
    reference (OpenRecipe _ _ "()") = "$import.unit"
    reference (OpenRecipe _ _ name) = "$import.state.Target." <> Text.pack name
    reference (ClosedRecipe Ordinary (FlowEntryRef flow)) = "$import.flow." <> flow
    reference (ClosedRecipe (Interactive _) (FlowEntryRef flow)) = "$import.interactive." <> flow
    snapshotOf (Root _ assertionFiles _ recipes) = do
      definitions <- ExceptT (encodeRootRecipes recipes)
      tree <- either bad pure (fileTree (files assertionFiles ++ files definitions))
      stored <- ExceptT (readStoredSnapshot tree)
      either bad pure (encodeSnapshotWire stored)
    checked = either throwE pure
    bad = throwE . pure . errorDiagnostic "evolution.stored"
