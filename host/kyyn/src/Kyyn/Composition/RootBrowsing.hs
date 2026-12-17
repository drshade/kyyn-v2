{-# LANGUAGE TupleSections #-}
module Kyyn.Composition.RootBrowsing (dispatchSchema, dispatchAttribute, dispatchAssertions, assertionAnswer, schemaAnswer, attributeAnswer) where

import Effectful (Eff, (:>))
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.Text as Text
import Kyyn.Configuration (Host, SelectedKb(..))
import Kyyn.Composition.Runtime
import Kyyn.Domain.Contract (contractShape)
import Kyyn.Domain.Guest (ProjectionDescriptor(..))
import Kyyn.Domain.Vocabulary (CheckedVocabulary, CheckedAttribute(..))
import Kyyn.Domain.DataType (shapeOf)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Root (Root(..), SourceRoot(..))
import Kyyn.Plumbing.Capability.DhallHandling (DhallHandling, renderType)
import qualified Kyyn.Porcelain.Operation.Root as Root
import Kyyn.Porcelain.Capability.RootStore (loadRootValueForChecking)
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
      schemaAnswer command contract
  where workspace = case command of Cli.ListSchemas target -> target; Cli.ShowSchema _ target -> target

schemaAnswer :: DhallHandling :> es => Cli.SchemaCommand -> CheckedVocabulary -> ExceptT [Diagnostic] (Eff es) Response
schemaAnswer command contract = case command of
        Cli.ListSchemas _ -> pure (schemaListResult contract)
        Cli.ShowSchema name _ -> do
          selected <- ExceptT (pure (Root.selectSchemaType contract name))
          shape <- ExceptT (pure (either (Left . pure . errorDiagnostic "schema.shape") Right (shapeOf selected)))
          rendered <- ExceptT (Right <$> renderType shape)
          pure (schemaResult contract selected rendered)

dispatchAttribute :: Host -> Cli.AttributeCommand -> SelectedKb -> IO Response
dispatchAttribute host command (SelectedKb kb revision _) = withRuntime host $ \settings -> finish $
  fmap (fmap (either refusal (browsingContext revision workspace))) $
    runRuntime host settings . runPluginPreparation . runToolPreparation
      . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore $ runExceptT $ do
      SourceRoot contract code definition _ <- ExceptT (Root.sourceRootAt kb revision workspace)
      attributeAnswer command contract (inspectProjections contract code definition)
  where workspace = case command of Cli.ListAttributes target -> target; Cli.ShowAttribute _ target -> target

attributeAnswer :: DhallHandling :> es => Cli.AttributeCommand -> CheckedVocabulary
  -> Eff es (Either [Diagnostic] [ProjectionDescriptor]) -> ExceptT [Diagnostic] (Eff es) Response
attributeAnswer command contract inspect = case command of
        Cli.ListAttributes _ -> pure (attributeListResult contract)
        Cli.ShowAttribute name _ -> do
          selected@(CheckedAttribute _ _ _ elementContract) <- ExceptT (pure (Root.selectAttribute contract name))
          rendered <- ExceptT (Right <$> renderType (contractShape elementContract))
          catalogue <- ExceptT (Right <$> inspect)
          pure (attributeResult catalogue contract selected rendered)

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
      CheckedValue _ raw <- ExceptT (loadRootValueForChecking (validatedValue root))
      snapshot <- either (throwE . pure . errorDiagnostic "inspection.snapshot" . Text.unpack) pure (parseSnapshot raw)
      ExceptT (pure (assertionAnswer command contract catalogue snapshot))

assertionAnswer :: Cli.AssertionCommand -> CheckedVocabulary -> [ProjectionDescriptor] -> K.Knowledge
  -> Either [Diagnostic] Response
assertionAnswer command contract catalogue snapshot = case command of
  Cli.ListAssertions name _ -> assertions name Nothing
  Cli.ShowAssertion name e _ -> assertions name (Just (Text.pack e))
  Cli.ListEntities _ -> pure (entityListResult contract snapshot)
  Cli.ShowEntity name _ -> do
    key <- entity (Text.pack name)
    let pairs = [(a,v) | K.Assertion e a v <- rows, e == key]
    if null pairs then Left [errorDiagnostic "entity.unknown" ("Unknown entity: " ++ name)]
      else pure (entityResult contract key pairs snapshot catalogue)
  Cli.ProjectionCoverage name _ -> do
    ProjectionDescriptor n _ plan _ <- select name
    pure (coverageResult n snapshot plan)
  Cli.ListProjections _ -> pure (projectionsResult contract catalogue)
  Cli.ShowProjection name _ -> projectionsResult contract . pure <$> select name
  where
    rows = K.assertions snapshot
    entity = either (Left . pure . errorDiagnostic "entity.invalid" . Text.unpack) Right . K.entityId
    select name = case [p | p@(ProjectionDescriptor n _ _ _) <- catalogue, n == Text.pack name] of
      [one] -> Right one
      _ -> Left [errorDiagnostic "projection.unknown" ("Unknown projection: " ++ name)]
    assertions name requestedKey = do
      attr@(CheckedAttribute _ key _ _) <- Root.selectAttribute contract name
      requested <- traverse entity requestedKey
      let matches = [row | row@(K.Assertion e a _) <- rows, a == key, maybe True (== e) requested]
      if null matches && requestedKey /= Nothing
        then Left [errorDiagnostic "assertion.unknown" ("No assertion for " ++ name ++ " on entity " ++ maybe "" Text.unpack requestedKey)]
        else pure (assertionResult contract attr matches)
