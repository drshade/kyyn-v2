{-# LANGUAGE OverloadedRecordDot #-}
module Kyyn.Porcelain.Operation.Recipe (findRecipeAt, describeRecipeAt, proposeFromRecipe) where

import Kyyn.Domain.Mandate (LocalCaller(..), ReadCaller(..), readIdentity)
import Data.Maybe (fromMaybe)
import Control.Monad (void)
import Control.Monad.Trans.Class (lift)
import Kyyn.Domain.CompiledEntry (entryProgram)
import Kyyn.Domain.CompiledProgram (CompiledProgram(..))
import Kyyn.Domain.RecipeRun (PreparedRecipeRun(..), RecipeRunHeader, RunEventBody(..))
import Kyyn.Porcelain.Capability.RecipeRunStore (RecipeRunStore, RecipeRunWriter(..), withRecipeRun, appendRunEvent)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.Text (Text)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Kyyn.Types.KnowledgeBase (NamedRecipe(..), RecipeId(..), Lifetime(..), Recipe(..), FlowEntryRef)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.Git (GitRevision, TreePath(..))
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Root (Root(..))
import Kyyn.Domain.Recipe (RecipeDefinition(..), StoredRecipe(..), DescriptionFormat)
import Kyyn.Domain.Evolution (EvolutionName(..), EvolutionWorkspace(..))
import Kyyn.Porcelain.Capability.RecipeExecution (RecipeExecution, PreparedRecipe(..), prepareRecipeFlow, executeRecipeFlow)
import Kyyn.Porcelain.Capability.EvolutionAuthoring (EvolutionAuthoring, createAssertionProposal)
import Kyyn.Porcelain.Capability.RootStore (rootLocation)
import Kyyn.Porcelain.Capability.RecipeCatalogue (RecipeCatalogue, loadRecipesAt)
import Kyyn.Porcelain.Capability.RecipeInspection (RecipeInspection, describeRecipe)
import Kyyn.Porcelain.Capability.RootOpening (RootOpening, loadRootAt, loadSourceAt)

findRecipeAt :: RecipeCatalogue :> es => KnowledgeBase -> GitRevision -> RecipeId
  -> Eff es (Either [Diagnostic] (NamedRecipe RecipeDefinition))
findRecipeAt kb revision selected@(RecipeId name) = runExceptT $ do
  recipes <- ExceptT (loadRecipesAt kb revision)
  case [recipe | recipe@(NamedRecipe identity _) <- recipes, identity == selected] of
    [recipe] -> pure recipe
    _ -> throwE [errorDiagnostic "recipe.unknown" ("No recipe named " ++ Text.unpack name ++ " is declared in the selected root")]

proposeFromRecipe :: (RootOpening :> es,
  RecipeRunStore :> es, RecipeExecution :> es, EvolutionAuthoring :> es)
  => Maybe LocalCaller -> KnowledgeBase -> GitRevision -> RecipeId -> Maybe Text.Text
  -> Eff es (Either [Diagnostic] (RecipeRunHeader, EvolutionWorkspace))
proposeFromRecipe author kb@(KnowledgeBase repository _) revision recipe@(RecipeId name) request = runExceptT $ do
  location <- either (failure "kb.path") pure (rootLocation kb)
  root@(Root _ _ _ recipes) <- ExceptT (loadRootAt repository revision (Subtree location))
  (entry,state) <- case [value | NamedRecipe actual value <- recipes, actual == recipe] of
    [StoredRecipe (ClosedAgent Ordinary value) _ _ state] -> pure (value,state)
    [StoredRecipe (ClosedAgent (Interactive _) _) _ _ _] -> failure "recipe.interactive" ("Recipe " ++ Text.unpack name ++ " is interactive; root recipe run executes ordinary recipes")
    [StoredRecipe (OpenAgent _ _) _ _ _] -> failure "recipe.open-agent" "This recipe has instructions for an external agent, not an executable flow"
    _ -> failure "recipe.unknown" ("No recipe named " ++ Text.unpack name)
  prepared <- ExceptT (prepareRecipeFlow root entry state request)
  let caller = readIdentity (LocalRead (fromMaybe Unspecified author))
  ExceptT $ withRecipeRun (PreparedRecipeRun kb caller recipe entry revision (entryProgram prepared.entry).identity prepared.graph prepared.mermaid Nothing) $ \writer@(RecipeRunWriter _ header) -> do
    result <- runExceptT $ do
      proposal <- ExceptT (executeRecipeFlow writer prepared)
      workspace@(EvolutionWorkspace _ draft) <- ExceptT (createAssertionProposal author kb (EvolutionName ("run " ++ Text.unpack name)) revision recipe proposal)
      lift (void (appendRunEvent writer (RunCompleted draft)))
      pure (header, workspace)
    case result of
      Left diagnostics -> void (appendRunEvent writer (RunFailed diagnostics))
      Right _ -> pure ()
    pure result
  where failure code message = throwE [errorDiagnostic code message]

describeRecipeAt :: (RecipeInspection :> es, RecipeCatalogue :> es, RootOpening :> es)
  => KnowledgeBase -> GitRevision -> RecipeId -> DescriptionFormat
  -> Eff es (Either [Diagnostic] (Lifetime, FlowEntryRef, Text))
describeRecipeAt kb@(KnowledgeBase repository _) revision recipe format = runExceptT $ do
  NamedRecipe _ definition <- ExceptT (findRecipeAt kb revision recipe)
  (lifetime,entry) <- case definition of
    ClosedRecipe lifetime value -> pure (lifetime,value)
    OpenRecipe _ _ _ -> throwE [errorDiagnostic "recipe.open-agent"
      "Open-agent recipes have instructions, not a flow. Use root recipe show NAME to read them."]
  location <- either (throwE . pure . errorDiagnostic "kb.path") pure (rootLocation kb)
  source <- ExceptT (loadSourceAt repository revision (Subtree location))
  rendered <- ExceptT (describeRecipe source lifetime entry format)
  pure (lifetime,entry,rendered)
