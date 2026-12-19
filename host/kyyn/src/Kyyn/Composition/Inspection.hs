module Kyyn.Composition.Inspection (inspectPage) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT)
import Data.ByteString (ByteString)
import Data.Text (Text)
import qualified Data.Text as Text
import qualified Data.Text.Encoding as Text
import Lucid (Html)
import Kyyn.Configuration (Host, SelectedKb(..), selectForCommand, mandateRefusal)
import qualified Kyyn.Composition.Mandate as Mandate
import Kyyn.Domain.Git (revisionName)
import Kyyn.Domain.Mandate (readIdentity, ReadCaller(..), LocalCaller, ReadDecision(..))
import Kyyn.Domain.Query (ProjectionReport(..))
import Kyyn.Porcelain.Operation.VisibleRoot
import Kyyn.Composition.Runtime
import Kyyn.Domain.Diagnostic (Diagnostic(..),errorDiagnostic,CheckResult(..),ValidationReport(..))
import Effectful.Error.Static (catchError)
import Kyyn.Domain.Failure (OperationalFailure)
import Kyyn.Porcelain.Capability.RootExecution (prepareRoot,preparedProjections)
import Kyyn.Porcelain.Operation.Validation (checkPreparedRoot)
import Kyyn.Domain.Evolution
import Kyyn.Domain.Root (Root(Root), SourceRoot(SourceRoot), CheckedValue(CheckedValue))
import Kyyn.Porcelain.Capability.RootStore (loadRootValueForChecking,readRootDefinition)
import Kyyn.Porcelain.Capability.RootOpening (inspectProjections)
import qualified Kyyn.Porcelain.Operation.Root as Root
import Kyyn.Domain.Inspection (SnapshotInspection(..), EvolutionInspection(..), DeclarationRequest(..), LocalInspection(..), CatalogueInspection(..), ConfigurationInspection(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..))
import Kyyn.Domain.SnapshotReport (SnapshotStep(..))
import qualified Kyyn.Types.Assertion as K
import Kyyn.Types.Evolution (Rationale(..))
import Kyyn.Domain.Evidence (EvidenceId(..))
import Kyyn.Domain.KnowledgeBase (knowledgeBaseScope)
import Kyyn.Plumbing.Interpreter.DocumentPersistence (runDocumentPersistenceIO)
import Kyyn.Plumbing.Interpreter.BlobStorage (runBlobStorageIO)
import Kyyn.Porcelain.Interpreter.EvidenceStore (runEvidenceStore)
import Kyyn.Porcelain.Interpreter.EvidenceInspection (runEvidenceInspection)
import Kyyn.Domain.Workspace (WorkspaceManifest(..), EvolutionState(..))
import Kyyn.Domain.Path (DirectoryScope)
import Kyyn.Porcelain.Capability.KnowledgeBaseInspection
import qualified Kyyn.Porcelain.Capability.EvolutionStore as Store
import Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution)
import Kyyn.Porcelain.Interpreter.RecipeInspection (runRecipeInspection)
import Kyyn.Porcelain.Interpreter.KnowledgeBaseInspection (runKnowledgeBaseInspection)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec)
import Kyyn.Surfaces.Result (Response(..), refusal, operationalFailure)
import Kyyn.Surfaces.Web.Inspection

inspectPage :: Host -> DirectoryScope -> LocalCaller -> Maybe EvolutionId -> [Text] -> [(ByteString,Maybe ByteString)]
  -> IO (Either (Response,Html ()) (Html ()))
inspectPage host scope caller draft path parameters = case selection of
  Left diagnostics -> pure (failed Nothing (refusal diagnostics))
  Right (selected,route) -> do
    kbResult <- selectForCommand host scope
    case kbResult of
      Left response -> pure (failed selected response)
      Right (_,Left _) -> pure (failed Nothing mandateRefusal)
      Right (kb,Right True)
        | draft /= Nothing || any ((== "evolution") . fst) parameters -> pure (failed Nothing mandateRefusal)
        | otherwise -> do
            page <- Mandate.withVisible host kb (LocalRead caller) $ \view -> do
              let (_,revision,_) = visibleContext view
                  (_,principal) = Mandate.identity caller
                  label = "Visible to " <> maybe "anonymous" ("principal " <>) principal <>
                    " · accepted KB · " <> Text.pack (revisionName revision)
                  ReadDecision facts _ _ _ _ = visibleDecision view
              records <- case route of
                ProjectionPage name -> do
                  report@(ProjectionReport rows _ _) <- ExceptT (projectVisible view name)
                  _ <- ExceptT (pure rows)
                  pure (Just report)
                _ -> pure Nothing
              result <- case route of
                QueryPage name supplied -> traverse (Mandate.visibleQuery view name . Left) supplied
                _ -> pure Nothing
              ExceptT (pure (renderVisible label (visibleManifesto view) (visibleSchema view) facts (visibleProjections view)
                (visibleQueries view) route records result))
            pure (either (failed Nothing) Right page)
      Right (SelectedKb kb revision _,Right False) -> case knowledgeBaseScope kb of
        Left message -> pure (failed selected (refusal [errorDiagnostic "kb.path" message]))
        Right kbScope -> do
          result <- withRuntimeResult host $ \settings -> runRuntime host settings . runDocumentPersistenceIO . runBlobStorageIO kbScope . runEvidenceStore kbScope
            . runEvidenceInspection . runPluginPreparation . runToolPreparation
            . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore . runRootExecution . runRecipeInspection . runKnowledgeBaseInspection $ runExceptT $ do
              details <- case route of
                EvolutionPage identity -> Just <$> ExceptT (inspectEvolutionSource (EvolutionWorkspace kb identity))
                _ -> pure Nothing
              -- A draft evolution owns its record context, even when reached from
              -- the accepted index or a link carrying another draft's selector.
              let shown = if localRoute route then Nothing else case (route,details) of
                    (EvolutionPage identity,Just (EvolutionInspection (WorkspaceManifest _ _ _ _ _ state _) _ _ _))
                      | state /= Accepted -> Just identity
                    _ -> selected
              let modelPage = case route of
                    AttributesPage -> True
                    AttributePage _ -> True
                    ProjectionsPage -> True
                    ProjectionPage _ -> True
                    EntityPage _ -> True
                    EntitiesPage -> True
                    EntityGraphPage _ -> True
                    _ -> False
              snapshot <- ExceptT $ fmap Right $ case shown of
                Just ident | modelPage -> runExceptT $ do
                  (base,root@(Root _ _ code _)) <- ExceptT (Root.freshDraft kb ident)
                  CheckedValue _ raw <- ExceptT (loadRootValueForChecking root)
                  definition <- ExceptT (readRootDefinition code)
                  pure (SnapshotInspection base shown root raw definition)
                _ -> inspectSnapshot kb revision shown
              let protect action = catchError @OperationalFailure action $ \_ failure ->
                    let Response _ _ _ issues _ = operationalFailure failure in pure (Left issues)
                  discover schema code definition = ExceptT (Right <$> protect (inspectProjections schema code definition))
              -- Only a detail request with a fresh snapshot may execute. Keep
              -- discovery independent when preparation or validation fails.
              (catalogue,records) <- case (route,snapshot) of
                (ProjectionPage name,Right (SnapshotInspection _ _ root _ _)) -> do
                  prepared <- ExceptT (Right <$> protect (prepareRoot root))
                  case prepared of
                    Left issues -> pure (Nothing,Just (Left issues))
                    Right current -> do
                      report <- ExceptT $ fmap Right $ protect $ do
                        checked <- checkPreparedRoot current
                        case checked of
                          Rejected (ValidationReport issues) -> pure (Left issues)
                          Passed validated (ValidationReport warnings) ->
                            fmap ((warnings,) <$>) (Root.projectionRecords current validated name)
                      pure (Just (preparedProjections current),Just report)
                _ -> pure (Nothing,Nothing)
              model <- ExceptT $ fmap Right $ runExceptT $ do
                (schema,code,definition) <- case snapshot of
                  Right (SnapshotInspection _ _ (Root schema _ code _) _ definition) -> pure (schema,code,definition)
                  Left [Diagnostic _ "query.accepted-evolution" _ _] -> ExceptT (pure (Left
                    [errorDiagnostic "inspection.accepted" "This evolution is accepted. Use the accepted KB link."]))
                  Left issues | not modelPage -> ExceptT (pure (Left issues))
                  Left _ -> do
                    SourceRoot schema code definition _ <- ExceptT (Root.sourceRootAt kb revision shown)
                    pure (schema,code,definition)
                entries <- case route of
                  AttributePage _ -> discover schema code definition
                  EntityPage _ -> discover schema code definition
                  ProjectionsPage -> discover schema code definition
                  ProjectionPage _ -> maybe (discover schema code definition) (pure . Right) catalogue
                  _ -> pure (Right [])
                pure (schema,entries)
              summaries <- case route of
                IndexPage -> ExceptT (Store.listEvolutions kb AllEvolutions)
                _ -> pure []
              configuration <- case route of
                IndexPage -> ExceptT (Right <$> either (pure . Left) inspectConfiguration snapshot)
                _ -> pure (Right (ConfigurationInspection []))
              declaration <- case route of
                PluginPage name -> Just <$> (ExceptT (pure snapshot) >>= \current -> ExceptT (inspectDeclaration current (PluginRequest name)))
                PluginTypePage name _ _ _ -> Just <$> (ExceptT (pure snapshot) >>= \current -> ExceptT (inspectDeclaration current (PluginRequest name)))
                OutputPage name -> Just <$> (ExceptT (pure snapshot) >>= \current -> ExceptT (inspectDeclaration current (OutputRequest name)))
                OutputTypePage name _ _ -> Just <$> (ExceptT (pure snapshot) >>= \current -> ExceptT (inspectDeclaration current (OutputRequest name)))
                QueryPage name input -> Just <$> (ExceptT (pure snapshot) >>= \current -> ExceptT (inspectDeclaration current (QueryRequest (readIdentity (LocalRead caller)) name input)))
                ToolPage name -> Just <$> (ExceptT (pure snapshot) >>= \current -> ExceptT (inspectDeclaration current (ToolRequest name)))
                RecipePage name -> Just <$> (ExceptT (pure snapshot) >>= \current -> ExceptT (inspectDeclaration current (RecipeRequest name)))
                _ -> pure Nothing
              connectors <- ExceptT $ fmap Right $ case route of
                IndexPage -> do
                  accepted <- if shown == Nothing then pure snapshot else inspectSnapshot kb revision Nothing
                  either (pure . Left) inspectConnectors accepted
                _ | localRoute route -> either (pure . Left) inspectConnectors snapshot
                _ -> pure (Right [])
              item <- case route of
                EvidencePage plugin name key -> do
                  connector <- ExceptT (pure (connectorFor (LocalInspection connectors Nothing []) plugin name))
                  Just <$> ExceptT (inspectEvidenceItem connector (EvidenceId key))
                _ -> pure Nothing
              history <- case route of
                EntityHistoryPage identity -> ExceptT (Right <$> Store.entityHistory kb identity)
                HistoryPage name identity -> ExceptT (Right <$> Store.recordHistory kb name identity)
                _ -> pure ([],[])
              let evidence = case details of
                    Just (EvolutionInspection _ _ (Just (EvolutionReport _ steps _ _)) _) ->
                      concat [refs | SnapshotStep _ (Rationale _ refs) _ <- steps]
                    _ -> []
              references <- ExceptT (Right <$> inspectEvidenceReferences kb revision evidence)
              ExceptT (pure (renderInspection shown snapshot model records route history summaries details declaration (LocalInspection connectors item references) (CatalogueInspection configuration)))
          pure $ case result of
            Left response -> failed selected response
            Right (Left failure) -> failed selected (operationalFailure failure)
            Right (Right (Left diagnostics)) -> failed selected (refusal diagnostics)
            Right (Right (Right page)) -> Right page
  where
    failed selected response@(Response _ _ _ diagnostics _) =
      Left (response,renderInspectionError selected diagnostics)
    selection = do
      selected <- case [value | ("evolution",value) <- parameters] of
        [] -> Right Nothing
        [Just raw] -> case Text.decodeUtf8' raw of
          Left _ -> bad "Invalid evolution selector"
          Right value -> Just <$> checkedId value
        _ -> bad "Supply exactly one nonempty evolution selector"
      let identitySegment k | k == "~." || k == "~.." || "~~" `Text.isPrefixOf` k = Text.drop 1 k
                | otherwise = k
      route <- case path of
        [] -> Right IndexPage
        ["evolutions",identity] -> EvolutionPage <$> checkedId identity
        ["projections"] -> Right ProjectionsPage
        ["projections",name] -> Right (ProjectionPage (identitySegment name))
        ["entities"] -> Right EntitiesPage
        ["attributes"] -> Right AttributesPage
        ["entities",identity,"graph"] -> EntityGraphPage <$> either bad Right (K.entityId (identitySegment identity))
        ["attributes",name] -> AttributePage <$> either bad Right (K.attributeIdFromText (identitySegment name))
        ["entities",identity] -> EntityPage <$> either bad Right (K.entityId (identitySegment identity))
        ["entities",identity,"history"] -> EntityHistoryPage <$> either bad Right (K.entityId (identitySegment identity))
        ["records",name,identity,"history"] -> HistoryPage <$> either bad Right (K.attributeIdFromText (identitySegment name)) <*> either bad Right (K.entityId (identitySegment identity))
        ["records",name,identity] -> RecordPage <$> either bad Right (K.attributeIdFromText (identitySegment name)) <*> either bad Right (K.entityId (identitySegment identity))
        ["types",name] -> Right (TypePage (Text.unpack name))
        ["plugins",name] -> Right (PluginPage name)
        ["plugins",name,"types",kind,role,typ] -> Right (PluginTypePage name kind role (Text.unpack typ))
        ["outputs",name] -> Right (OutputPage (Text.unpack name))
        ["outputs",name,"types",role,typ] -> Right (OutputTypePage (Text.unpack name) role (Text.unpack typ))
        ["connectors",plugin,name] -> Right (ConnectorPage plugin name)
        ["connectors",plugin,name,"types",role,typ] -> Right (CaptureTypePage plugin name role (Text.unpack typ))
        ["evidence",plugin,name,key] -> Right (EvidencePage plugin name key)
        ["queries",name] -> QueryPage (Text.unpack name) <$> inputParameter
        ["tools",name] -> Right (ToolPage (Text.unpack name))
        ["recipes",name] -> Right (RecipePage name)
        ["recipes",name,"types",typ] -> Right (RecipeTypePage name (Text.unpack typ))
        _ -> Left [errorDiagnostic "inspection.unknown" "Unknown inspection page"]
      Right (if localRoute route then Nothing else selected,route)
    inputParameter = case [value | ("input",value) <- parameters] of
      [] -> Right Nothing
      [Just raw] -> case Text.decodeUtf8' raw of
        Left _ -> bad "Input must be UTF-8"
        Right value -> Right (Just value)
      _ -> bad "Supply exactly one input value"
    checkedId value = either (bad . Text.pack) Right (evolutionId (Text.unpack value))
    bad message = Left [errorDiagnostic "inspection.selector" (Text.unpack message)]
