{-# LANGUAGE OverloadedRecordDot #-}
module Kyyn.Composition.Recipes (dispatchRecipes) where

import Effectful (liftIO)
import System.IO (hPutStrLn, stderr)
import Kyyn.Domain.RecipeRun (RecipeRunHeader(..), runIdText)
import Kyyn.Plumbing.Interpreter.AppendJournal (runAppendJournalIO)
import Kyyn.Porcelain.Interpreter.RecipeRunStore (runRecipeRunStore)
import Kyyn.Configuration (Host, SelectedKb(..))
import Kyyn.Composition.Runtime
import Kyyn.Domain.Diagnostic (errorDiagnostic)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..), knowledgeBaseScope)
import Kyyn.Domain.Git (Repository(..))
import Kyyn.Domain.Path (scopedPath)
import Kyyn.Porcelain.Capability.EvolutionStore (workspaceLocation)
import Kyyn.Plumbing.Interpreter.DocumentPersistence (runDocumentPersistenceIO)
import Kyyn.Domain.Mandate (LocalCaller)
import Kyyn.Porcelain.Operation.Recipe (findRecipeAt, describeRecipeAt, proposeFromRecipe)
import qualified Data.Text as Text
import Kyyn.Plumbing.Interpreter.SecretStore (runSecretStoreIO)
import Kyyn.Plumbing.Interpreter.Judgement (runJudgementIO)
import Kyyn.Plumbing.Interpreter.ModelTurn (runModelTurnIO)
import Kyyn.Porcelain.Interpreter.PluginRead (runPluginRead)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Interpreter.RecipeExecution (runRecipeExecution)
import Kyyn.Porcelain.Interpreter.RecipeInspection (runRecipeInspection)
import Kyyn.Porcelain.Interpreter.EvolutionAuthoring (runEvolutionAuthoring)
import Kyyn.Porcelain.Capability.RecipeCatalogue (loadRecipesAt)
import Kyyn.Porcelain.Interpreter.RecipeCatalogue (runRecipeCatalogue)
import Kyyn.Porcelain.Interpreter.EvidenceStore (runEvidenceStore)
import Kyyn.Plumbing.Interpreter.BlobStorage (runBlobStorageIO)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import qualified Kyyn.Surfaces.Cli as Cli
import Kyyn.Surfaces.Recipes
import Kyyn.Surfaces.Result (Response, refusal)

dispatchRecipes :: Maybe LocalCaller -> Host -> Cli.RecipeCommand -> SelectedKb -> IO Response
dispatchRecipes author host command (SelectedKb kb revision _) = case command of
  Cli.ListRecipes -> finish $ runBase host . runRecipeCatalogue $
    either refusal recipesResult <$> loadRecipesAt kb revision
  Cli.ShowRecipe recipe -> finish $ runBase host . runRecipeCatalogue $
    either refusal recipeResult <$> findRecipeAt kb revision recipe
  Cli.DescribeRecipe recipe format -> withRuntime host $ \settings -> finish $
    runRuntime host settings . runPluginPreparation . runToolPreparation
      . runRootOpening . runRecipeCatalogue . runRecipeInspection $
        either refusal (recipeDescriptionResult revision recipe format) <$> describeRecipeAt kb revision recipe format
  Cli.RunRecipe recipe request -> case knowledgeBaseScope kb of
    Left message -> pure (refusal [errorDiagnostic "kb.path" message])
    Right scope -> withRuntime host $ \settings -> finish $
      runRuntime host settings . runSecretStoreIO scope . runJudgementIO . runModelTurnIO
      . runDocumentPersistenceIO . (runBlobStorageIO scope . runEvidenceStore scope) . runPluginRead
      . runAppendJournalIO . runRecipeRunStore (\header -> liftIO $ hPutStrLn stderr ("Run " ++ runIdText header.runId ++ ": /runs/" ++ runIdText header.runId))
      . runPluginPreparation . runToolPreparation . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore . runRecipeExecution . runEvolutionAuthoring $ do
        result <- proposeFromRecipe author kb revision recipe (Text.pack <$> request)
        pure $ case result of
          Left diagnostics -> refusal diagnostics
          Right (header, workspace) -> case workspaceLocation workspace of
            Left message -> refusal [errorDiagnostic "kb.path" message]
            Right path -> let KnowledgeBase (Repository repositoryScope) _ = kb
              in recipeRunResult header.runId workspace revision (scopedPath repositoryScope path)
