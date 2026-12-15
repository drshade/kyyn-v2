module Kyyn.Composition.RootBrowsing (dispatchSchema, dispatchAttribute, dispatchAssertions) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.Text as Text
import Kyyn.Configuration (Host, SelectedKb(..))
import Kyyn.Composition.Runtime
import Kyyn.Domain.Contract (contractShape)
import Kyyn.Domain.Vocabulary (CheckedAttribute(..))
import Kyyn.Domain.DataType (shapeOf)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Root (Root(..), SourceRoot(..))
import Kyyn.Plumbing.Capability.DhallHandling (renderType)
import qualified Kyyn.Porcelain.Operation.Root as Root
import Kyyn.Porcelain.Capability.RootStore (readAttribute, readEntity)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution)
import Kyyn.Porcelain.Validated (validatedValue)
import qualified Kyyn.Surfaces.Cli as Cli
import Kyyn.Surfaces.RootBrowsing
import Kyyn.Surfaces.Result (Response(..), refusal)
import qualified Kyyn.Types.Assertion as K

dispatchSchema :: Host -> Cli.SchemaCommand -> SelectedKb -> IO Response
dispatchSchema host command (SelectedKb kb revision _) = withRuntime host $ \settings -> finish $
  fmap (fmap (either refusal (browsingContext revision workspace))) $
    runRuntime host settings . runPluginPreparation . runToolPreparation
      . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore $ runExceptT $ do
      SourceRoot contract _ _ _ <- ExceptT (Root.sourceRootAt kb revision workspace)
      case command of
        Cli.ListSchemas _ -> pure (schemaListResult contract)
        Cli.ShowSchema name _ -> do
          selected <- ExceptT (pure (Root.selectSchemaType contract name))
          shape <- ExceptT (pure (either (Left . pure . errorDiagnostic "schema.shape") Right (shapeOf selected)))
          rendered <- ExceptT (Right <$> renderType shape)
          pure (schemaResult contract selected rendered)
  where workspace = case command of Cli.ListSchemas target -> target; Cli.ShowSchema _ target -> target

dispatchAttribute :: Host -> Cli.AttributeCommand -> SelectedKb -> IO Response
dispatchAttribute host command (SelectedKb kb revision _) = withRuntime host $ \settings -> finish $
  fmap (fmap (either refusal (browsingContext revision workspace))) $
    runRuntime host settings . runPluginPreparation . runToolPreparation
      . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore $ runExceptT $ do
      SourceRoot contract _ _ _ <- ExceptT (Root.sourceRootAt kb revision workspace)
      case command of
        Cli.ListAttributes _ -> pure (attributeListResult contract)
        Cli.ShowAttribute name _ -> do
          selected@(CheckedAttribute _ _ _ elementContract) <- ExceptT (pure (Root.selectAttribute contract name))
          rendered <- ExceptT (Right <$> renderType (contractShape elementContract))
          pure (attributeResult contract selected rendered)
  where workspace = case command of Cli.ListAttributes target -> target; Cli.ShowAttribute _ target -> target

dispatchAssertions :: Host -> Cli.AssertionCommand -> SelectedKb -> IO Response
dispatchAssertions host command (SelectedKb kb revision _) = withRuntime host $ \settings -> finish $
  runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening . runRootExecution $ do
    checked <- Root.checkRootAt kb revision
    case checked of
      Rejected (ValidationReport diagnostics) -> pure (refusal diagnostics)
      Passed root (ValidationReport warnings) -> do
        result <- runExceptT $ do
          let Root contract _ _ _ = validatedValue root
          case command of
            Cli.ShowEntity name -> do
              key <- either (throwE . pure . errorDiagnostic "entity.invalid" . Text.unpack) pure (K.entityId (Text.pack name))
              pairs <- ExceptT (readEntity root key)
              if null pairs then throwE [errorDiagnostic "entity.unknown" ("Unknown entity: " ++ name)]
                else pure (entityResult contract key pairs)
            _ -> do
              let (name,requestedKey) = case command of
                    Cli.ListAssertions a -> (a,Nothing)
                    Cli.ShowAssertion a e -> (a,Just (Text.pack e))
              attr@(CheckedAttribute _ key _ _) <- ExceptT (pure (Root.selectAttribute contract name))
              entity <- either (throwE . pure . errorDiagnostic "entity.invalid" . Text.unpack) pure (traverse K.entityId requestedKey)
              pairs <- ExceptT (readAttribute root key)
              let rows = [K.Assertion e key v | (e,v) <- pairs, maybe True (== e) entity]
              if null rows && requestedKey /= Nothing then throwE [errorDiagnostic "assertion.unknown" ("No assertion for " ++ name ++ " on entity " ++ maybe "" Text.unpack requestedKey)]
                else pure (assertionResult contract attr rows)
        let Response outcome value messages diagnostics context = either refusal (browsingContext revision Nothing) result
        pure (Response outcome value messages (warnings ++ diagnostics) context)
