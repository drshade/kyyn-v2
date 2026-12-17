{-# LANGUAGE TupleSections #-}
module Kyyn.Composition.RootBrowsing (dispatchSchema, dispatchAttribute, dispatchAssertions) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.Text as Text
import Kyyn.Configuration (Host, SelectedKb(..))
import Kyyn.Composition.Runtime
import Kyyn.Domain.Contract (contractShape)
import Kyyn.Domain.Guest (ProjectionDescriptor(..))
import Kyyn.Domain.Vocabulary (CheckedAttribute(..))
import Kyyn.Domain.DataType (shapeOf)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Root (Root(..), SourceRoot(..))
import Kyyn.Plumbing.Capability.DhallHandling (renderType)
import qualified Kyyn.Porcelain.Operation.Root as Root
import Kyyn.Porcelain.Capability.RootStore (readAttribute, readEntity, loadRootValueForChecking)
import Kyyn.Domain.Value (CheckedValue(..))
import Kyyn.Types.Assertion.Snapshot (parseSnapshot)
import Kyyn.Porcelain.Operation.Validation (checkPreparedRoot)
import Kyyn.Porcelain.Capability.RootExecution (prepareRoot,preparedProjections)
import Kyyn.Porcelain.Capability.RootOpening (inspectProjections)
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
      SourceRoot contract code definition _ <- ExceptT (Root.sourceRootAt kb revision workspace)
      case command of
        Cli.ListAttributes _ -> pure (attributeListResult contract)
        Cli.ShowAttribute name _ -> do
          selected@(CheckedAttribute _ _ _ elementContract) <- ExceptT (pure (Root.selectAttribute contract name))
          rendered <- ExceptT (Right <$> renderType (contractShape elementContract))
          catalogue <- ExceptT (Right <$> inspectProjections contract code definition)
          pure (attributeResult catalogue contract selected rendered)
  where workspace = case command of Cli.ListAttributes target -> target; Cli.ShowAttribute _ target -> target

dispatchAssertions :: Host -> Cli.AssertionCommand -> SelectedKb -> IO Response
dispatchAssertions host command (SelectedKb kb revision _) = withRuntime host $ \settings -> finish $
  fmap (fmap (either (browsingContext revision draft . refusal) id)) $
  runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening
    . runWorkspaceSnapshotCodec . runEvolutionStore . runRootExecution $ runExceptT $ case command of
      Cli.ListProjections _ -> source Nothing
      Cli.ShowProjection name _ -> source (Just name)
      _ -> do
        (base,prepared) <- case draft of
          Nothing -> (revision,) <$> ExceptT (Root.prepareRootAt kb revision)
          Just ident -> do
            (base,root) <- ExceptT (Root.freshDraft kb ident)
            (base,) <$> ExceptT (prepareRoot root)
        checked <- ExceptT (Right <$> checkPreparedRoot prepared)
        case checked of
          Rejected (ValidationReport diagnostics) -> pure (browsingContext base draft (refusal diagnostics))
          Passed root (ValidationReport warnings) -> do
            result <- ExceptT (Right <$> runExceptT (answer (preparedProjections prepared) root))
            let Response outcome value messages diagnostics context = browsingContext base draft (either refusal id result)
            pure (Response outcome value messages (warnings ++ diagnostics) context)
  where
    draft = case command of
      Cli.ListProjections d -> d
      Cli.ShowProjection _ d -> d
      Cli.ProjectionCoverage _ d -> d
      Cli.ListEntities d -> d
      Cli.ShowEntity _ d -> d
      Cli.ListAssertions _ d -> d
      Cli.ShowAssertion _ _ d -> d
    select name catalogue = case filter (\(ProjectionDescriptor n _ _ _) -> n == Text.pack name) catalogue of
      [one] -> pure one
      _ -> throwE [errorDiagnostic "projection.unknown" ("Unknown projection: " ++ name)]
    source requested = do
      SourceRoot schema code definition _ <- ExceptT (Root.sourceRootAt kb revision draft)
      catalogue <- ExceptT (inspectProjections schema code definition)
      entries <- maybe (pure catalogue) (\name -> pure <$> select name catalogue) requested
      pure (browsingContext revision draft (projectionsResult schema entries))
    answer catalogue root = do
      let Root contract _ _ _ = validatedValue root
          snapshot = do
            CheckedValue _ raw <- ExceptT (loadRootValueForChecking (validatedValue root))
            either (throwE . pure . errorDiagnostic "inspection.snapshot" . Text.unpack) pure (parseSnapshot raw)
          assertions name requestedKey = do
            attr@(CheckedAttribute _ key _ _) <- ExceptT (pure (Root.selectAttribute contract name))
            entity <- either (throwE . pure . errorDiagnostic "entity.invalid" . Text.unpack) pure (traverse K.entityId requestedKey)
            pairs <- ExceptT (readAttribute root key)
            let rows = [K.Assertion e key v | (e,v) <- pairs, maybe True (== e) entity]
            if null rows && requestedKey /= Nothing then throwE [errorDiagnostic "assertion.unknown" ("No assertion for " ++ name ++ " on entity " ++ maybe "" Text.unpack requestedKey)]
              else pure (assertionResult contract attr rows)
      case command of
        Cli.ListAssertions a _ -> assertions a Nothing
        Cli.ShowAssertion a e _ -> assertions a (Just (Text.pack e))
        Cli.ListEntities _ -> entityListResult contract <$> snapshot
        Cli.ShowEntity name _ -> do
          key <- either (throwE . pure . errorDiagnostic "entity.invalid" . Text.unpack) pure (K.entityId (Text.pack name))
          pairs <- ExceptT (readEntity root key)
          if null pairs then throwE [errorDiagnostic "entity.unknown" ("Unknown entity: " ++ name)]
            else entityResult contract key pairs <$> snapshot <*> pure catalogue
        Cli.ProjectionCoverage name _ -> do
          ProjectionDescriptor n _ plan _ <- select name catalogue
          coverageResult n <$> snapshot <*> pure plan
        Cli.ListProjections _ -> source Nothing
        Cli.ShowProjection name _ -> source (Just name)
