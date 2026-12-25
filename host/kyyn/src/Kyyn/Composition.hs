{-# LANGUAGE DataKinds, TypeApplications, TypeOperators #-}
module Kyyn.Composition (execute) where

import Control.Exception (IOException, catch)
import Effectful (Eff, runEff)
import Kyyn.Porcelain.Interpreter.MandateEvaluation (runMandateEvaluation)
import Effectful.Error.Static (catchError)
import qualified Data.Text as Text
import Kyyn.Domain.Mandate (LocalCaller(..), ReadCaller(..))
import Kyyn.Composition.Mandate (dispatchVisible, labelCaller, labelInvalidOperator, mandateSummary)
import Kyyn.Composition.Mcp (serveMcp)
import Kyyn.Composition.Web (serveWeb)
import Kyyn.Composition.Runtime
import Kyyn.Composition.Connectors (dispatchConnectors, dispatchEvidence)
import Kyyn.Composition.Tools (dispatchTools, dispatchGovernedTools)
import Kyyn.Composition.Queries (dispatchQueries)
import Kyyn.Composition.Outputs (dispatchOutputs)
import Kyyn.Composition.RootBrowsing (dispatchSchema, dispatchAttribute, dispatchAssertions)
import Kyyn.Composition.Recipes (dispatchRecipes)
import Kyyn.Composition.Flows (dispatchFlows)
import Kyyn.Composition.Runs (dispatchRuns)
import Kyyn.Composition.Secrets (executeSecrets)
import Kyyn.Composition.Taps (dispatchTaps, searchAvailablePlugins, availableGuide)
import qualified Kyyn.Porcelain.Capability.AvailablePlugins as Available
import Kyyn.Porcelain.Interpreter.AvailablePlugins (runAvailablePlugins)
import Kyyn.Domain.Tap (AvailablePlugin(..), CatalogueEntry(..))
import qualified Kyyn.Porcelain.Capability.InstalledPlugins as Installed
import Kyyn.Porcelain.Interpreter.InstalledPlugins (runInstalledPlugins)
import Kyyn.Surfaces.Plugins (pluginListResult, pluginDescriptionResult, pluginGuideResult)
import Kyyn.Configuration
import Kyyn.Guide (guideResponse)
import Kyyn.Build (guestTemplateDirectory)
import qualified Kyyn.Plumbing.Capability.FileSystem as FS
import Kyyn.Domain.Diagnostic (Diagnostic(..), CheckResult(..), ValidationReport(..), errorDiagnostic)
import Kyyn.Domain.Evolution (Candidate(..), EvolutionContext(..), EvolutionId, EvolutionWorkspace(..), EvolutionSummary(..), EvolutionName(..), evolutionIdName)
import Kyyn.Domain.Failure (OperationalFailure)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Domain.Git (Repository(..), TreePath(..), revisionName)
import Kyyn.Domain.GuestApi (WorkspaceCatalogue(..), ModuleDescription(moduleName, moduleSource), ApiEntry(..), ApiOrigin(..), ApiSelection(..))
import Kyyn.Surfaces.RootBrowsing (browsingContext)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..), knowledgeBaseScope)
import Kyyn.Plumbing.Capability.DocumentPersistence (DocumentPersistence)
import Kyyn.Plumbing.Interpreter.DocumentPersistence (runDocumentPersistenceIO)
import Kyyn.Porcelain.Capability.EvidenceStore (EvidenceStore)
import Kyyn.Porcelain.Interpreter.EvidenceStore (runEvidenceStore)
import Kyyn.Plumbing.Interpreter.BlobStorage (runBlobStorageIO)
import Kyyn.Plumbing.Capability.BlobStorage (BlobStorage)
import Kyyn.Domain.Path (DirectoryScope, directoryScope, scopedPath, relativePath)
import Kyyn.Domain.Plugin (PluginSource(..), pluginSource)
import Kyyn.Domain.Publication (AcceptanceMode(..), InitializationTarget(..), AcceptanceResult(..), AcceptanceProblem(..))
import qualified Kyyn.Domain.Workspace as Workspace
import Kyyn.Plumbing.Interpreter.GuestCompilation (GuestBuildEnvironment)
import qualified Kyyn.Plumbing.Capability.Git as Git
import Kyyn.Plumbing.Interpreter.DhallHandling (runDhallHandling)
import Kyyn.Plumbing.Interpreter.Failure (runFailure)
import Kyyn.Plumbing.Interpreter.FileSystem (runFileSystemIO)
import Kyyn.Plumbing.Interpreter.Git (runGit)
import Kyyn.Plumbing.Interpreter.ProcessExecution (runProcessExecutionIO)
import Kyyn.Porcelain.Operation.Evolution (newSource, checkSource, readySource, proposeAssertions, reviewProposal, acceptProposal, acceptStoredEvolutionAs, checkEvolution)
import qualified Kyyn.Porcelain.Operation.Root as Root
import qualified Kyyn.Porcelain.Capability.KnowledgeBaseInitialization as Initialization
import Kyyn.Porcelain.Interpreter.KnowledgeBaseInitialization (runKnowledgeBaseInitialization)
import qualified Kyyn.Porcelain.Capability.PluginInstallation as Plugin
import Kyyn.Porcelain.Interpreter.PluginInstallation (runPluginInstallation)
import qualified Kyyn.Porcelain.Capability.EvolutionAuthoring as Authoring
import Kyyn.Porcelain.Capability.EvolutionExecution (EvolutionExecution)
import qualified Kyyn.Porcelain.Capability.EvolutionStore as Store
import Kyyn.Porcelain.Capability.RootExecution (RootExecution)
import Kyyn.Porcelain.Capability.Tool (ToolPreparation)
import Kyyn.Porcelain.Capability.RootOpening (RootOpening)
import Kyyn.Porcelain.Capability.RootStore (rootLocation)
import Kyyn.Domain.Root (SourceRoot(..), RootDefinition(..), assertionsLocation, recipesLocation, recipeStatesLocation)
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..))
import Kyyn.Porcelain.Capability.WorkspaceSnapshotCodec (WorkspaceSnapshotCodec)
import Kyyn.Porcelain.Interpreter.EvolutionAuthoring (runEvolutionAuthoring)
import Kyyn.Porcelain.Interpreter.EvolutionExecution (runEvolutionExecution)
import Kyyn.Porcelain.Interpreter.EvolutionStore (runEvolutionStore)
import Kyyn.Porcelain.Interpreter.RootExecution (runRootExecution)
import Kyyn.Porcelain.Interpreter.ToolPreparation (runToolPreparation)
import Kyyn.Porcelain.Interpreter.PluginPreparation (runPluginPreparation)
import Kyyn.Porcelain.Capability.PluginPreparation (PluginPreparation)
import Kyyn.Porcelain.Interpreter.RootOpening (runRootOpening)
import Kyyn.Porcelain.Interpreter.RootPublication (runRootPublication)
import Kyyn.Porcelain.Capability.RootPublication (previewAcceptance)
import Kyyn.Porcelain.Validated (validatedValue)
import Kyyn.Porcelain.Interpreter.RootStore (runRootStore)
import Kyyn.Porcelain.Interpreter.WorkspaceSnapshotCodec (runWorkspaceSnapshotCodec)
import Kyyn.Porcelain.Interpreter.WorkspaceApi (runWorkspaceApi)
import qualified Kyyn.Porcelain.Capability.WorkspaceApi as WorkspaceApi
import qualified Kyyn.Domain.GuestApi as Api
import qualified Kyyn.Surfaces.GuestApi as ApiResult
import qualified Kyyn.Surfaces.Cli as Cli
import Kyyn.Surfaces.Result
import System.Directory (getCurrentDirectory)

type Metadata = Store.EvolutionStore ': WorkspaceSnapshotCodec ': Base
type Authoring = Authoring.EvolutionAuthoring ': Store.EvolutionStore ': WorkspaceSnapshotCodec ': RootOpening ': ToolPreparation ': PluginPreparation ': Runtime
type Evaluation = EvolutionExecution ': Authoring.EvolutionAuthoring ': Store.EvolutionStore ': WorkspaceSnapshotCodec ': RootOpening ': ToolPreparation ': PluginPreparation ': EvidenceStore ': BlobStorage ': DocumentPersistence ': Runtime
type Checking = RootExecution ': ToolPreparation ': PluginPreparation ': Store.EvolutionStore ': WorkspaceSnapshotCodec ': Runtime

runMetadata :: Host -> Eff Metadata a -> IO (Either OperationalFailure a)
runMetadata host = runBase host . runWorkspaceSnapshotCodec . runEvolutionStore

runAuthoring :: Host -> GuestBuildEnvironment -> Eff Authoring a -> IO (Either OperationalFailure a)
runAuthoring host settings = runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening
  . runWorkspaceSnapshotCodec . runEvolutionStore . runEvolutionAuthoring

runEvaluation :: Host -> GuestBuildEnvironment -> DirectoryScope -> Eff Evaluation a -> IO (Either OperationalFailure a)
runEvaluation host settings scope = runRuntime host settings . runDocumentPersistenceIO . (runBlobStorageIO scope . runEvidenceStore scope)
  . runPluginPreparation . runToolPreparation . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore . runEvolutionAuthoring . runEvolutionExecution

runChecking :: Host -> GuestBuildEnvironment -> Eff Checking a -> IO (Either OperationalFailure a)
runChecking host settings = runRuntime host settings . runWorkspaceSnapshotCodec . runEvolutionStore . runPluginPreparation . runToolPreparation . runRootExecution

execute :: Cli.Invocation -> IO Response
execute (Cli.Invocation _ _ Cli.Guide) = pure guideResponse
execute (Cli.Invocation selection@(Cli.Selection path _ _ caller) _ command) = do
  configured <- configure selection
  case configured of
    Left response -> pure response
    Right (host,scope) -> case command of
      Cli.McpServe required names -> case (caller,required,names) of
        (Impersonate who,True,_) -> serveMcp host scope (PolicyRequired who) names
        (_,False,[]) -> serveMcp host scope (LocalRead caller) []
        _ -> pure mandateRefusal
      Cli.WebServe port draft -> serveWeb host scope caller port draft
      Cli.Kb Cli.InitKb -> executeInitialization host scope
      _ -> do
        selected <- selectForCommand host scope
        case selected of
          -- A local secret store can be bootstrapped before the first commit.
          Left (Response Refused _ _ [Diagnostic _ code _ _] _)
            | Cli.Secret request <- command, code `elem` ["git.no-working-tree","git.unknown-revision","kb.not-found"] ->
                executeSecrets path request
          Left failure -> pure failure
          Right (kb,Left diagnostics)
            | caller /= LocalOperator -> pure mandateRefusal
            | otherwise -> labelInvalidOperator <$> case command of
                Cli.ShowMandate -> pure (refusal diagnostics)
                Cli.Root Cli.CheckRoot -> pure (refusal diagnostics)
                _ -> ordinary True host kb
          Right (kb,Right governed) -> labelCaller caller governed <$> case (governed,caller,command) of
            (_,Impersonate who,Cli.Evolution (Cli.ProposeAssertions name input)) -> do
              let SelectedKb baseKb revision _ = kb
              outcome <- catch (withRuntimeResult host $ \settings ->
                runAuthoring host settings . runRootExecution . runMandateEvaluation $
                  proposeAssertions baseKb revision who name (Text.pack input))
                (\(_ :: IOException) -> pure (Left mandateRefusal))
              pure $ case outcome of
                Right (Right (Right identity)) -> stateResult identity Workspace.Ready
                Right (Right (Left (Authoring.ProposalInput issues))) -> refusal issues
                _ -> mandateRefusal
            (_,_,Cli.Evolution (Cli.ProposeAssertions _ _)) -> pure (refusal
              [errorDiagnostic "proposal.principal" "Use --as PRINCIPAL to submit an assertion proposal"])
            (_,_,Cli.Evolution (Cli.ReviewEvolution identity)) -> do
              let SelectedKb baseKb revision _ = kb
              outcome <- catch (withRuntimeResult host $ \settings ->
                runAuthoring host settings . runRootExecution . runMandateEvaluation $
                  reviewProposal (EvolutionWorkspace baseKb identity) revision caller)
                (\(_ :: IOException) -> pure (Left mandateRefusal))
              pure $ case outcome of
                Right (Right (Right review)) -> proposalReview identity revision review
                _ -> mandateRefusal
            (True,Impersonate _,Cli.Evolution (Cli.NewEvolution name Nothing Nothing inputTypes)) -> do
              let SelectedKb baseKb@(KnowledgeBase (Repository kbScope) _) revision _ = kb
              bounded $ withRuntimeResult host $ \settings ->
                runAuthoring host settings . runRootExecution . runMandateEvaluation $ do
                  created <- newSource baseKb revision caller name inputTypes
                  pure $ do
                    value <- created
                    case Store.workspaceLocation value of
                      Left _ -> Left []
                      Right workspacePath -> Right (workspaceResult value revision (scopedPath kbScope workspacePath))
            (True,Impersonate _,Cli.Evolution (Cli.CheckEvolution identity)) -> do
              let SelectedKb baseKb revision _ = kb
              case knowledgeBaseScope baseKb of
                Left _ -> pure mandateRefusal
                Right kbScope -> bounded $ withRuntimeResult host $ \settings ->
                  runEvaluation host settings kbScope . runRootExecution . runMandateEvaluation $
                    fmap (sourceResult identity) <$> checkSource (EvolutionWorkspace baseKb identity) revision caller
            (True,Impersonate _,Cli.Evolution (Cli.ReadyEvolution identity)) -> do
              let SelectedKb baseKb revision _ = kb
              bounded $ withRuntimeResult host $ \settings ->
                runAuthoring host settings . runRootExecution . runMandateEvaluation $
                  fmap (const (stateResult identity Workspace.Ready)) <$> readySource (EvolutionWorkspace baseKb identity) revision caller
            (True,Impersonate _,Cli.Evolution (Cli.AcceptEvolution identity)) ->
              acceptGoverned host kb caller identity
            (True,LocalOperator,Cli.ShowMandate) -> pure (mandateSummary caller True Nothing)
            (True,LocalOperator,_) -> ordinary True host kb
            (True,_,Cli.Root (Cli.RootTool tool)) -> dispatchGovernedTools (LocalRead caller) host tool kb
            (True,_,_) -> dispatchVisible host kb (LocalRead caller) command
            (False,_,Cli.ShowMandate) -> pure (mandateSummary caller False Nothing)
            (False,_,_) -> ordinary False host kb
  where
    sourceResult identity (Passed state _) = stateResult identity state
    sourceResult _ (Rejected (ValidationReport ds)) = refusal ds
    bounded action = catch (do
      outcome <- action
      pure $ case outcome of
        Right (Right (Right response)) -> response
        _ -> mandateRefusal) (\(_ :: IOException) -> pure mandateRefusal)
    ordinary governed host selected@(SelectedKb kb revision _) = case command of
      Cli.Kb Cli.ShowKb -> withRuntime host $ \settings -> finish $
        runRuntime host settings . runRootOpening . runWorkspaceSnapshotCodec . runEvolutionStore $ do
          source <- Root.sourceRootAt kb revision Nothing
          pure $ case source of
            Left ds -> refusal ds
            Right (SourceRoot _ _ RootDefinition{manifesto=purpose} _) ->
              browsingContext revision Nothing (manifestoResult purpose)
      Cli.Root request -> dispatchRoot caller host request selected
      Cli.Evolution request -> dispatchEvolution governed host caller request selected
      Cli.Plugin request -> dispatchPlugin host request selected
      Cli.Tap request -> dispatchTaps host request selected
      Cli.Flow request -> dispatchFlows caller host request selected
      Cli.Run request -> dispatchRuns host request selected
      Cli.Evidence request -> dispatchEvidence host request selected
      Cli.Guest Nothing request -> dispatchRootApi host request selected
      Cli.Guest (Just identity) request -> dispatchWorkspaceApi host (EvolutionWorkspace kb identity) request
      Cli.Secret request -> executeSecrets path request
      _ -> pure mandateRefusal

dispatchPlugin :: Host -> Cli.PluginCommand -> SelectedKb -> IO Response
dispatchPlugin host (Cli.Connector command) kb = dispatchConnectors host command kb
dispatchPlugin host (Cli.SearchPlugins query) kb = searchAvailablePlugins host query kb
dispatchPlugin host (Cli.ReadPluginGuide (Cli.AvailableGuide tap name) evolution) kb = case evolution of
  Nothing -> availableGuide host tap name kb
  Just _ -> pure (refusal [errorDiagnostic "plugin.guide-selection" "Use an installed plugin name with --evolution, or omit --evolution for a tap guide"])
dispatchPlugin (Host executable environment temp _ _ _ _) (Cli.InstallAvailablePlugin identity tap name) (SelectedKb kb _ _) =
  finish $ runEff . runFailure . runProcessExecutionIO . runFileSystemIO temp
    . runGit executable environment . runDhallHandling . runRootStore . runWorkspaceSnapshotCodec . runEvolutionStore
    . runPluginInstallation . runAvailablePlugins $ do
      resolved <- Available.resolvePlugin kb tap name
      case resolved of
        Left diagnostics -> pure (refusal diagnostics)
        Right (AvailablePlugin _ _ (CatalogueEntry _ _ source path)) ->
          either refusal (pluginResult identity) <$> Plugin.installNamedPlugin (EvolutionWorkspace kb identity) name (GitPackage source (Subtree path))
dispatchPlugin (Host executable environment temp _ _ _ _) (Cli.ListPlugins evolution) (SelectedKb kb revision _) =
  finish $ runEff . runFailure . runProcessExecutionIO . runFileSystemIO temp
    . runGit executable environment . runDhallHandling . runInstalledPlugins $
      either refusal pluginListResult <$> Installed.listPlugins
        (maybe (Installed.AcceptedPlugins kb revision)
          (Installed.EvolutionPlugins . EvolutionWorkspace kb) evolution)
dispatchPlugin (Host executable environment temp _ _ _ _) (Cli.ShowPlugin name evolution) (SelectedKb kb revision _) =
  finish $ runEff . runFailure . runProcessExecutionIO . runFileSystemIO temp
    . runGit executable environment . runDhallHandling . runInstalledPlugins $
      either refusal (pluginDescriptionResult evolution (Just revision)) <$> Installed.describePlugin
        (maybe (Installed.AcceptedPlugins kb revision)
          (Installed.EvolutionPlugins . EvolutionWorkspace kb) evolution) name
dispatchPlugin (Host executable environment temp _ _ _ _) (Cli.ReadPluginGuide (Cli.InstalledGuide name) evolution) (SelectedKb kb revision _) =
  finish $ runEff . runFailure . runProcessExecutionIO . runFileSystemIO temp
    . runGit executable environment . runDhallHandling . runInstalledPlugins $
      either refusal (pluginGuideResult evolution (Just revision)) <$> Installed.readPluginGuide
        (maybe (Installed.AcceptedPlugins kb revision)
          (Installed.EvolutionPlugins . EvolutionWorkspace kb) evolution) name
dispatchPlugin (Host executable environment temp _ _ _ _) (Cli.InstallPlugin identity source subdirectory) (SelectedKb kb _ _) = do
  cwd <- getCurrentDirectory
  let selected = do
        current <- either (Left . errorDiagnostic "plugin.source-invalid") Right (directoryScope cwd)
        path <- either (Left . errorDiagnostic "plugin.path-invalid") Right
          (maybe (Right WholeTree) (fmap Subtree . relativePath) subdirectory)
        either (Left . errorDiagnostic "plugin.source-invalid") Right (pluginSource current source path)
  case selected of
    Left diagnostic -> pure (refusal [diagnostic])
    Right value -> finish $ runEff . runFailure . runProcessExecutionIO . runFileSystemIO temp
      . runGit executable environment . runDhallHandling . runRootStore . runWorkspaceSnapshotCodec . runEvolutionStore . runPluginInstallation $
        either refusal (pluginResult identity) <$> Plugin.installPlugin (EvolutionWorkspace kb identity) value

guestResult :: [Api.ApiModule] -> Cli.GuestCommand -> Response
guestResult catalogue request = case request of
  Cli.ListGuestModules -> ApiResult.modulesResult (Right (Api.listModules catalogue))
  Cli.ShowGuestModule name -> ApiResult.moduleResult (Api.findModule catalogue name)
  Cli.ShowGuestSymbol name -> ApiResult.symbolResult (Api.findSymbol catalogue name)

apiSelection :: Cli.GuestCommand -> ApiSelection
apiSelection Cli.ListGuestModules = ListApiModules
apiSelection (Cli.ShowGuestModule name) = InspectApiModule name
apiSelection (Cli.ShowGuestSymbol name) = InspectApiSymbol name

catalogueResult :: Cli.GuestCommand -> [ApiEntry] -> Response
catalogueResult request entries = ApiResult.withOrigins entries (guestResult [m | ApiEntry _ m <- entries] request)

type Discovery = WorkspaceApi.WorkspaceApi ': Store.EvolutionStore ': WorkspaceSnapshotCodec ': Runtime

runDiscovery :: Host -> GuestBuildEnvironment -> Eff Discovery a -> IO (Either OperationalFailure a)
runDiscovery host settings = runRuntime host settings
  . runWorkspaceSnapshotCodec . runEvolutionStore . runWorkspaceApi

dispatchRootApi :: Host -> Cli.GuestCommand -> SelectedKb -> IO Response
dispatchRootApi host request (SelectedKb kb@(KnowledgeBase repository _) revision _) = withRuntime host $ \settings ->
  finish $ runDiscovery host settings $ do
    source <- case rootLocation kb of
      Left message -> pure (Left [errorDiagnostic "kb.path" message])
      Right location -> Git.readTreeExcluding repository revision (Subtree location) [assertionsLocation, recipesLocation, recipeStatesLocation]
    generated <- either (pure . Left) (\code -> WorkspaceApi.inspectRootApi code (apiSelection request)) source
    pure (either refusal (browsingContext revision Nothing . catalogueResult request) generated)

dispatchWorkspaceApi :: Host -> EvolutionWorkspace -> Cli.GuestCommand -> IO Response
dispatchWorkspaceApi host workspace request = withRuntime host $ \settings ->
  finish $ runDiscovery host settings $ do
    inspected <- WorkspaceApi.inspectWorkspaceApi workspace (apiSelection request)
    case inspected of
      Left diagnostics -> pure (refusal diagnostics)
      Right context@(WorkspaceCatalogue _ _ generated) -> case request of
        Cli.ListGuestModules -> do
          source <- Store.readWorkspace workspace
          tools <- either (pure . Left) (\(WorkspaceSnapshot _ code _ _) -> WorkspaceApi.inspectRootApi code ListApiModules) source
          case tools of
            Left diagnostics -> pure (refusal diagnostics)
            Right bindings -> pure . ApiResult.workspaceResult context $
              catalogueResult request (map (ApiEntry GeneratedOrigin) generated ++
                [entry | entry@(ApiEntry _ selected) <- bindings, moduleName selected `notElem` map moduleName generated,
                  not (Text.pack "Kyyn.Workspace." `Text.isPrefixOf` moduleName selected)])
        _ -> pure . ApiResult.workspaceResult context $ catalogueResult request [ApiEntry (origin entry) entry | entry <- generated]
  where
    origin entry
      | Text.null (moduleSource entry) = SdkOrigin
      | Text.pack ".kyyn-generated/" `Text.isPrefixOf` moduleSource entry = GeneratedOrigin
      | Text.pack "plugins/" `Text.isPrefixOf` moduleSource entry = PluginOrigin
      | otherwise = KbOrigin

executeInitialization :: Host -> DirectoryScope -> IO Response
executeInitialization host scope = case guestTemplateDirectory >>= either (const Nothing) Just . directoryScope of
  Nothing -> pure (refusal [errorDiagnostic "setup.template" "This development executable has no KB template; build Kyyn with its Nix flake to initialize a KB"])
  Just directory -> do
    loaded <- runBase host (FS.readTree directory)
    either (pure . operationalFailure) (initializeWithTemplate host scope) loaded

initializeWithTemplate :: Host -> DirectoryScope -> FileTree -> IO Response
initializeWithTemplate host scope template = do
  prepared <- runBase host . runKnowledgeBaseInitialization $ Initialization.prepareKnowledgeBase scope
  case prepared of
    Left failure -> pure (operationalFailure failure)
    Right (Left diagnostics) -> pure (refusal diagnostics)
    Right (Right target@(InitializationTarget _ lookupScope _)) -> do
      metadata <- commitMetadata host (Repository lookupScope) "Initialize knowledge base\n"
      case metadata of
        Left response -> pure response
        Right commit -> withRuntime host $ \settings -> finish $
          runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening . runRootExecution . runKnowledgeBaseInitialization $
            initializationResult <$> Root.initializeKnowledgeBase template target commit

dispatchRoot :: LocalCaller -> Host -> Cli.RootCommand -> SelectedKb -> IO Response
dispatchRoot caller host request selected@(SelectedKb kb revision _) = case request of
  Cli.RootSchema command -> dispatchSchema host command selected
  Cli.RootAttribute command -> dispatchAttribute host command selected
  Cli.RootAssertion command -> dispatchAssertions host command selected
  Cli.RootQuery command -> dispatchQueries caller host command selected
  Cli.RootOutput command -> dispatchOutputs caller host command selected
  Cli.RootTool command -> dispatchTools caller host command selected
  Cli.RootRecipe command -> dispatchRecipes (if caller == Unspecified then Nothing else Just caller) host command selected
  Cli.ShowRoot -> withRoot (inspectionCheckResult revision <$> Root.inspectRootAt kb revision)
  Cli.CheckRoot -> withRoot (checkResult ("Root at " ++ revisionName revision) <$> Root.checkRootAt kb revision)
  where
    withRoot action = withRuntime host $ \settings -> finish $
      runRuntime host settings . runPluginPreparation . runToolPreparation . runRootOpening . runRootExecution $ action
acceptGoverned :: Host -> SelectedKb -> LocalCaller -> EvolutionId -> IO Response
acceptGoverned host (SelectedKb kb@(KnowledgeBase repository _) revision branch) caller identity =
  catch run (\(_ :: IOException) -> pure mandateRefusal)
  where
    run = case branch of
      Nothing -> pure mandateRefusal
      Just current -> do
        metadata <- commitMetadata host repository ("Accept proposal " ++ evolutionIdName identity ++ "\n")
        case metadata of
          Left failure -> pure failure
          Right commit -> do
            outcome <- withRuntimeResult host $ \settings ->
              runAuthoring host settings . runRootExecution . runRootPublication . runMandateEvaluation $
                acceptProposal (EvolutionWorkspace kb identity) revision caller current commit
            pure $ case outcome of
              Right (Right (Right result@AcceptedCommit{})) -> acceptanceResult result
              _ -> mandateRefusal

dispatchEvolution :: Bool -> Host -> LocalCaller -> Cli.EvolutionCommand -> SelectedKb -> IO Response
dispatchEvolution governed host caller request (SelectedKb kb@(KnowledgeBase (Repository scope) _) revision branch) = case request of
    Cli.ListEvolutions selection -> finish $ runMetadata host $
      either refusal summariesResult <$> Store.listEvolutions kb selection
    Cli.ShowEvolution identity -> finish $ runMetadata host . runRootPublication $ do
      summary <- Store.readEvolutionDetails (workspace identity)
      case summary of
        Left diagnostics -> pure (refusal diagnostics)
        Right (value,manifest) -> do
          inspected <- Store.inspectEvolutionCandidate value
          case inspected of
            Left diagnostics -> pure (inspectionRefusal value diagnostics)
            Right (report, saved) -> do
              (planned, problems) <- maybe (pure (Nothing, [])) plannedCommit saved
              let recorded = case saved of
                    Just (Candidate (EvolutionContext _ _ _ (Workspace.WorkspaceSnapshot capture _ _ _)) _ _) -> capture
                    Nothing -> manifest
              pure (withWarnings problems (inspectionResult (value, recorded, report) planned))
    Cli.ReadyEvolution identity -> finish $ runMetadata host $
      either refusal (const (stateResult identity Workspace.Ready)) <$> Store.markReady (workspace identity)
    Cli.DraftEvolution identity -> finish $ runMetadata host $
      either refusal (const (stateResult identity Workspace.Draft)) <$> Store.markDraft (workspace identity)
    Cli.NewEvolution name before recipe inputTypes -> withRuntime host $ \settings -> finish $ runAuthoring host settings $ do
      created <- Authoring.createEvolutionWithInputTypes (if caller == Unspecified then Nothing else Just caller) kb name (maybe revision id before) (maybe Workspace.AdHoc Workspace.RecipeBased recipe) inputTypes
      pure $ case created of
        Left diagnostics -> refusal diagnostics
        Right value -> case Store.workspaceLocation value of
          Left message -> refusal [errorDiagnostic "kb.path" message]
          Right path -> workspaceResult value (maybe revision id before) (scopedPath scope path)
    Cli.ReviewEvolution _ -> pure mandateRefusal
    Cli.ProposeAssertions _ _ -> pure mandateRefusal
    Cli.CheckEvolution identity -> case knowledgeBaseScope kb of
      Left message -> pure (refusal [errorDiagnostic "kb.path" message])
      Right kbScope -> withRuntime host $ \settings -> finish $
        runEvaluation host settings kbScope . runRootExecution . runRootPublication $ do
          result <- checkEvolution (workspace identity)
          (planned, problems) <- case result of
            Right (Passed checked _) -> plannedCommit (fmap validatedValue checked)
            _ -> pure (Nothing, [])
          pure (withWarnings problems (evolutionCheckResult identity planned result))
    Cli.AcceptEvolution identity -> case branch of
      Nothing -> pure detached
      Just selected -> do
        summary <- runMetadata host (Store.readEvolutionSummary (workspace identity))
        case summary of
          Left failure -> pure (operationalFailure failure)
          Right (Left diagnostics) -> pure (refusal diagnostics)
          Right (Right (EvolutionSummary _ (EvolutionName name) state))
            | state /= Workspace.Ready -> pure (acceptanceResult (NotAccepted (NotReady state)))
            | otherwise -> do
                metadata <- commitMetadata host (Repository scope) ("Accept evolution " ++ name ++ " (" ++ evolutionIdName identity ++ ")\n")
                case metadata of
                  Left response -> pure response
                  Right commit -> withRuntime host $ \settings -> finish $
                    runChecking host settings . runRootPublication $
                      acceptanceResult <$> acceptStoredEvolutionAs mode selected commit (workspace identity)
  where
    mode = if governed then Governed caller else Ungoverned (if caller == Unspecified then Nothing else Just caller)
    workspace = EvolutionWorkspace kb
    -- The preview is advisory: a refusal or an operational failure while computing it becomes
    -- warnings and must not change the inspection or check it accompanies.
    plannedCommit candidate = either (\problems -> (Nothing, unavailable : problems)) (\paths -> (Just paths, []))
      <$> catchError @OperationalFailure (previewAcceptance candidate) (\_ failure -> pure (Left [operationalDiagnostic failure]))
    unavailable = errorDiagnostic "evolution.commit-preview-unavailable"
      "The paths acceptance would commit could not be previewed; the result above is unaffected. The cause follows."
    detached = refusal [errorDiagnostic "git.detached-head" "Check out a local branch before accepting an evolution."]
