{-# LANGUAGE OverloadedStrings, OverloadedRecordDot #-}
module Kyyn.Porcelain.Protocol.RecipeContracts (inspectRecipeContracts) where

import Control.Monad (unless)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Kyyn.Domain.Vocabulary (vocabularyId)
import Kyyn.Domain.Contract (CheckedContract, descriptionOf)
import Kyyn.Types.Contract (descriptionTypeName)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.FileTree (files)
import Kyyn.Domain.Guest (InspectedSchema(..), InspectedVocabulary(..), checkedEntries)
import Kyyn.Domain.Recipe (RecipeDefinition(..), checkRecipeDefinitions)
import Kyyn.Domain.Root (SourceRoot(..))
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), Lifetime(..), FlowEntryRef(..))
import qualified Kyyn.Types.Guest as G
import Kyyn.Plumbing.Capability.GuestCompilation (GuestCompilation, compileGuest, guestSources, GuestSelection(..), RecipeReference(..))
import Kyyn.Plumbing.Capability.GuestInspection (GuestInspection, describeGuest)

inspectRecipeContracts :: (GuestCompilation :> es, GuestInspection :> es)
  => SourceRoot -> [NamedRecipe RecipeDefinition]
  -> Eff es (Either [Diagnostic] [(NamedRecipe RecipeDefinition, String, CheckedContract)])
inspectRecipeContracts (SourceRoot schema code _ _) definitions = runExceptT $ do
  _ <- ExceptT (pure (checkRecipeDefinitions definitions))
  if null definitions then pure [] else do
    let references = [case definition of
          OpenRecipe _ _ name -> OpenState (Text.pack name)
          ClosedRecipe lifetime (FlowEntryRef name) -> case lifetime of Ordinary -> ClosedFlow name; Interactive _ -> InteractiveFlow name | NamedRecipe _ definition <- definitions]
    source <- either (throwE . pure . errorDiagnostic "recipe.sources") pure (guestSources (RecipeEntries (references ++ [OpenState "()" | any (\ref -> case ref of InteractiveFlow{} -> True; _ -> False) references])) (files code))
    program <- ExceptT (compileGuest source)
    description <- ExceptT (describeGuest program)
    traverse (\definition@(NamedRecipe _ method) -> case method of
      OpenRecipe _ _ name -> case [selected.contract | G.ContractEntry actual selected <- checkedEntries description,
          actual == "$state." <> Text.pack name] of
        [contract] -> pure (definition,name,contract)
        _ -> missing name
      ClosedRecipe (Interactive _) (FlowEntryRef reference) -> do
        unless (any (\entry -> case entry of G.InteractiveEntry _ name _ -> name == reference; _ -> False)
          (checkedEntries description)) (missing (Text.unpack reference))
        case [selected.contract | G.ContractEntry "$state.()" selected <- checkedEntries description] of
          [unit] -> pure (definition,"()",unit)
          _ -> missing "()"
      ClosedRecipe Ordinary (FlowEntryRef reference) -> case [(root.checkedVocabulary,state.contract) |
          G.RecipeEntry _ actual (G.RecipeContracts root _ state) <- checkedEntries description, actual == reference] of
        [(root,contract)] -> do
          unless (vocabularyId root == vocabularyId schema) (throwE
            [errorDiagnostic "recipe.root-type" "Recipe flow takes a different Root contract"])
          stateName <- either (throwE . pure . errorDiagnostic "recipe.state-type" . Text.unpack) pure
            (descriptionTypeName (descriptionOf contract))
          pure (definition,Text.unpack stateName,contract)
        _ -> missing (Text.unpack reference)) definitions
  where
    missing name = throwE [errorDiagnostic "recipe.description" ("Guest did not describe recipe reference " ++ name)]
