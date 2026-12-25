{-# LANGUAGE DataKinds #-}
module Kyyn.Composition.Tools (dispatchTools, dispatchGovernedTools) where

import Control.Exception (catch, IOException)
import Control.Monad (unless)
import Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution)
import Kyyn.Porcelain.Interpreter.MandateEvaluation (runMandateEvaluation)
import Kyyn.Surfaces.RootBrowsing (revisionContext)
import Kyyn.Domain.Mandate (LocalCaller, ReadCaller(..), readIdentity)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.Text as Text
import Effectful (Eff)
import Kyyn.Configuration (Host, SelectedKb(..), mandateRefusal)
import Kyyn.Composition.Runtime
import Kyyn.Domain.Contract (contractShape)
import Kyyn.Domain.Diagnostic (errorDiagnostic)
import Kyyn.Domain.Failure (OperationalFailure)
import Kyyn.Domain.KnowledgeBase (knowledgeBaseScope)
import Kyyn.Domain.Tool (ToolDescriptor(..))
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Plumbing.Interpreter.GuestCompilation (GuestBuildEnvironment)
import Kyyn.Plumbing.Capability.DhallHandling (renderType, decodeValue, encodeValue)
import Kyyn.Plumbing.Interpreter.DocumentPersistence (runDocumentPersistenceIO)
import Kyyn.Plumbing.Interpreter.SecretStore (runSecretStoreIO)
import Kyyn.Plumbing.Interpreter.Judgement (runJudgementIO)
import Kyyn.Plumbing.Interpreter.ModelTurn (runModelTurnIO)
import Kyyn.Porcelain.Capability.Tool
import Kyyn.Porcelain.Operation.Root (listRootTools, selectRootTool, admittedTools)
import Kyyn.Porcelain.Capability.PluginPreparation (PluginPreparation)
import Kyyn.Porcelain.Capability.EvolutionStore (EvolutionStore)
import Kyyn.Porcelain.Capability.WorkspaceSnapshotCodec (WorkspaceSnapshotCodec)
import Kyyn.Porcelain.Capability.RootOpening (RootOpening)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Interpreter.PluginRead (runPluginRead)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Interpreter.ToolExecution (runToolExecution)
import Kyyn.Porcelain.Interpreter.EvidenceStore (runEvidenceStore)
import Kyyn.Plumbing.Interpreter.BlobStorage (runBlobStorageIO)
import qualified Kyyn.Surfaces.Cli as Cli
import Kyyn.Surfaces.Connectors (methodOutputResult)
import Kyyn.Surfaces.Tools (toolListResult, toolResult, publicToolResult)
import Kyyn.Surfaces.Result (Response, refusal)

type Discovery = EvolutionStore ': WorkspaceSnapshotCodec ': RootOpening ': ToolPreparation ': PluginPreparation ': Runtime

runDiscovery :: Host -> GuestBuildEnvironment -> Eff Discovery a -> IO (Either OperationalFailure a)
runDiscovery host settings = runRuntime host settings . runPluginPreparation . runToolPreparation
  . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore

dispatchTools :: LocalCaller -> Host -> Cli.ToolCommand -> SelectedKb -> IO Response
dispatchTools caller host command (SelectedKb kb revision _) = withRuntime host $ \settings -> case command of
  Cli.ListTools workspace -> finish $ fmap (fmap (either refusal (toolListResult . map descriptor))) $
    runDiscovery host settings (listRootTools kb revision workspace)
  Cli.ShowTool name workspace -> finish $ fmap (fmap (either refusal id)) $
    runDiscovery host settings $ runExceptT $ do
      PreparedTool (ToolDescriptor _ description input output) _ _ model <- ExceptT (selectRootTool kb revision workspace name)
      inputType <- ExceptT (Right <$> renderType (contractShape input))
      resultType <- ExceptT (Right <$> renderType (contractShape output))
      pure (toolResult name description inputType resultType model)
  Cli.ExecuteTool name arguments -> case knowledgeBaseScope kb of
    Left message -> pure (refusal [errorDiagnostic "kb.path" message])
    Right scope -> finish $ fmap (fmap (either refusal id)) $
      runRuntime host settings . runSecretStoreIO scope . runJudgementIO . runModelTurnIO
        . runDocumentPersistenceIO . (runBlobStorageIO scope . runEvidenceStore scope) . runPluginRead
        . runPluginPreparation . runToolPreparation . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore . runToolExecution $ runExceptT $ do
          selected@(PreparedTool (ToolDescriptor _ _ input output) _ _ _) <- ExceptT (selectRootTool kb revision Nothing name)
          value <- ExceptT (decodeValue (contractShape input) (Text.pack arguments))
          (CheckedValue _ result,blobs) <- ExceptT (executeTool (readIdentity (LocalRead caller)) selected value)
          rendered <- ExceptT (encodeValue (contractShape output) result)
          pure (methodOutputResult result rendered blobs)
  where descriptor (PreparedTool value _ _ _) = value

-- Never expose guest, preparation or provider diagnostics to a governed caller.
dispatchGovernedTools :: ReadCaller -> Host -> Cli.ToolCommand -> SelectedKb -> IO Response
dispatchGovernedTools caller host command (SelectedKb kb revision _) = case knowledgeBaseScope kb of
  Left _ -> pure mandateRefusal
  Right scope -> catch (run scope) (\(_ :: IOException) -> pure mandateRefusal)
  where
    run scope = do
      outcome <- withRuntimeResult host $ \settings ->
        runRuntime host settings . runSecretStoreIO scope . runJudgementIO . runModelTurnIO
          . runDocumentPersistenceIO . (runBlobStorageIO scope . runEvidenceStore scope) . runPluginRead
          . runPluginPreparation . runToolPreparation . runRootOpening . runRootExecution
          . runMandateEvaluation . runToolExecution $ runExceptT $ do
            let denied = [errorDiagnostic "tool.refused" "Cannot access tool"]
                allowed limit = ExceptT (admittedTools kb revision caller limit)
                select name = do
                  tools <- allowed (== name)
                  case tools of
                    [tool] -> pure tool
                    _ -> throwE denied
            case command of
              Cli.ListTools Nothing -> do
                tools <- allowed (const True)
                pure (toolListResult [d | PreparedTool d _ _ _ <- tools])
              Cli.ShowTool name Nothing -> do
                PreparedTool (ToolDescriptor _ description input output) _ _ _ <- select name
                inputType <- ExceptT (Right <$> renderType (contractShape input))
                resultType <- ExceptT (Right <$> renderType (contractShape output))
                pure (publicToolResult name description inputType resultType)
              Cli.ExecuteTool name arguments -> do
                tool@(PreparedTool (ToolDescriptor _ _ input output) _ _ _) <- select name
                value <- ExceptT (decodeValue (contractShape input) (Text.pack arguments))
                (CheckedValue _ result,blobs) <- ExceptT (executeTool (readIdentity caller) tool value)
                unless (null blobs) (throwE denied)
                rendered <- ExceptT (encodeValue (contractShape output) result)
                pure (methodOutputResult result rendered [])
              _ -> throwE denied
      pure $ case outcome of
        Right (Right (Right response)) -> revisionContext revision Nothing response
        _ -> mandateRefusal
