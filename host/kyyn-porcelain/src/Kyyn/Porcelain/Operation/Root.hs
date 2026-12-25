module Kyyn.Porcelain.Operation.Root
  ( projectionRecords, projectKnowledge, freshDraft, checkRootAt, inspectRootAt, sourceCodeAt, sourceRootAt, listRootTools, selectRootTool, admittedTools
  , selectSchemaType, selectAttribute, prepareRootAt, initializeKnowledgeBase ) where

import Control.Monad (unless, when)
import Effectful (Eff, (:>))
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Blob (containsBlobRef)
import Kyyn.Domain.Mandate (ReadCaller)
import Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation(..))
import Data.Coerce (coerce)
import Kyyn.Domain.Contract (rootType)
import Kyyn.Domain.Vocabulary
import Kyyn.Types.Assertion (Knowledge, EntityId, attributeKey)
import Kyyn.Types.Assertion.Snapshot (parseSnapshot)
import qualified Kyyn.Types.Projection as P
import Kyyn.Domain.Guest (ProjectionDescriptor(..))
import Kyyn.Domain.Query (ProjectionReport(..))
import qualified Data.Text as Text
import Data.List (nub)
import Kyyn.Domain.DataType (DataType(..), reachableTypes, haskellType)
import Kyyn.Domain.Plugin (MethodName(..))
import Kyyn.Domain.Tool (ToolDescriptor(..))
import Kyyn.Porcelain.Capability.Tool (ToolPreparation, PreparedTool(..), prepareTools)
import Kyyn.Domain.Evolution (EvolutionId, EvolutionWorkspace(..), Candidate(..), EvolutionContext(..), beforeRevision, evolutionIdName)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..), EvolutionState(..), matchesQueryInputs)
import Kyyn.Domain.Diagnostic
import Kyyn.Domain.Git (GitRevision, TreePath(..), CommitMetadata)
import Kyyn.Domain.Publication (InitializationTarget, InitializationResult)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Root (Root(..), CheckedValue(..), SourceRoot(..))
import Kyyn.Porcelain.Capability.KnowledgeBaseInitialization (KnowledgeBaseInitialization, publishInitialRoot)
import Kyyn.Porcelain.Capability.RootOpening (RootOpening, loadRootAt, loadSourceAt, openCapturedSource, openCapturedRoot)
import qualified Kyyn.Porcelain.Capability.EvolutionStore as Evolution
import Kyyn.Porcelain.Capability.RootExecution (RootExecution, PreparedRoot, prepareRoot, preparedRoot, preparedProjections, executeProjection)
import Kyyn.Porcelain.Capability.RootStore (RootStore, rootLocation, loadRootValueForChecking)
import Kyyn.Porcelain.Operation.Validation (checkRoot)
import Kyyn.Porcelain.Validated (Validated, validatedValue)

-- Keep both tables tied to one validation and one structural coverage pass.
projectionRecords :: (RootExecution :> es, RootStore :> es)
  => PreparedRoot -> Validated Root -> Text.Text -> Eff es (Either [Diagnostic] ProjectionReport)
projectionRecords prepared validated name = runExceptT $ do
  let root = validatedValue validated
  unless (preparedRoot prepared == root)
    (throwE [errorDiagnostic "projection.snapshot" "Prepared and validated roots differ"])
  CheckedValue _ raw <- ExceptT (loadRootValueForChecking root)
  facts <- either (throwE . pure . errorDiagnostic "projection.snapshot" . Text.unpack) pure (parseSnapshot raw)
  projectKnowledge (preparedProjections prepared) facts name (executeProjection prepared name)

projectKnowledge :: [ProjectionDescriptor] -> Knowledge -> Text.Text
  -> ([EntityId] -> Eff es (Either [Diagnostic] [(EntityId,CheckedValue)]))
  -> ExceptT [Diagnostic] (Eff es) ProjectionReport
projectKnowledge catalogue facts name execute = do
  plan <- case [p | ProjectionDescriptor n _ p _ <- catalogue, n == name] of
    [p] -> pure p
    _ -> throwE [errorDiagnostic "projection.unknown" ("Unknown projection: " ++ Text.unpack name)]
  let selected = P.selectedCoverage facts plan
      complete = [e | (e,P.Coverage P.Complete _) <- selected]
      missing = [(e,pairs) | (e,P.Coverage (P.Incomplete pairs) _) <- selected]
  rows <- if null complete then pure (Right []) else ExceptT (Right <$> execute complete)
  pure (ProjectionReport rows missing (P.opaqueCount plan))

freshDraft :: Evolution.EvolutionStore :> es
  => KnowledgeBase -> EvolutionId -> Eff es (Either [Diagnostic] (GitRevision,Root))
freshDraft kb identity = runExceptT $ do
  let workspace = EvolutionWorkspace kb identity
      name = evolutionIdName identity
  state <- ExceptT (Evolution.readEvolutionState workspace)
  when (state == Accepted) (throwE [errorDiagnostic "query.accepted-evolution"
    ("Evolution " ++ name ++ " is accepted; omit --evolution to read the accepted root")])
  saved <- ExceptT (Evolution.loadCheckedCandidate workspace)
  case saved of
    Nothing -> throwE [errorDiagnostic "evolution.no-candidate"
      ("Run kyyn-v2 evolution check " ++ name ++ "; no successfully checked candidate is available")]
    Just (Candidate (EvolutionContext _ _ before captured) _ root) -> do
      current <- ExceptT (Evolution.readWorkspace workspace)
      unless (matchesQueryInputs captured current) (throwE [errorDiagnostic "evolution.stale-candidate"
        ("The workspace changed after its last successful check. Run kyyn-v2 evolution check " ++ name ++
          " before reading the draft")])
      pure (beforeRevision before,root)

sourceRootAt :: (RootOpening :> es, Evolution.EvolutionStore :> es)
  => KnowledgeBase -> GitRevision -> Maybe EvolutionId -> Eff es (Either [Diagnostic] SourceRoot)
sourceRootAt kb@(KnowledgeBase repository _) revision workspace = runExceptT $ case workspace of
  Nothing -> do
    location <- ExceptT (pure (either (Left . pure . errorDiagnostic "kb.path") Right (rootLocation kb)))
    ExceptT (loadSourceAt repository revision (Subtree location))
  Just identity -> do
    WorkspaceSnapshot _ code _ _ <- ExceptT (Evolution.readWorkspace (EvolutionWorkspace kb identity))
    ExceptT (openCapturedSource code)

selectSchemaType :: CheckedVocabulary -> String -> Either [Diagnostic] DataType
selectSchemaType contract name = case
  nub [t | CheckedAttribute _ _ _ c <- rootSchema contract, t@(Algebraic _ _ _) <- reachableTypes (rootType c), haskellType t == name] of
    [t] -> Right t
    _ -> Left [errorDiagnostic "schema.type-unknown" ("Unknown schema type: " ++ name ++ ". Use root schema list for resolved names.")]

selectAttribute :: CheckedVocabulary -> String -> Either [Diagnostic] CheckedAttribute
selectAttribute contract name = case
  [c | c@(CheckedAttribute _ key _ _) <- rootSchema contract, attributeKey key == Text.pack name] of
    [c] -> Right c
    _ -> Left [errorDiagnostic "attribute.unknown" ("Unknown attribute: " ++ name)]

sourceCodeAt :: (RootOpening :> es, Evolution.EvolutionStore :> es)
  => KnowledgeBase -> GitRevision -> Maybe EvolutionId -> Eff es (Either [Diagnostic] FileTree)
sourceCodeAt kb@(KnowledgeBase repository _) revision workspace = runExceptT $ case workspace of
  Nothing -> do
    location <- ExceptT (pure (either (Left . pure . errorDiagnostic "kb.path") Right (rootLocation kb)))
    SourceRoot _ code _ _ <- ExceptT (loadSourceAt repository revision (Subtree location))
    pure code
  Just identity -> do
    WorkspaceSnapshot _ code _ _ <- ExceptT (Evolution.readWorkspace (EvolutionWorkspace kb identity))
    pure code

listRootTools :: (ToolPreparation :> es, RootOpening :> es, Evolution.EvolutionStore :> es)
  => KnowledgeBase -> GitRevision -> Maybe EvolutionId -> Eff es (Either [Diagnostic] [PreparedTool])
listRootTools kb revision workspace = runExceptT $ do
  code <- ExceptT (sourceCodeAt kb revision workspace)
  ExceptT (prepareTools code)

-- Governed discovery and execution share this path. Prepare only the accepted
-- code from the validated snapshot. Do not retain the result across requests.
admittedTools :: (RootOpening :> es, RootExecution :> es, RootStore :> es,
                  ToolPreparation :> es, MandateEvaluation :> es)
  => KnowledgeBase -> GitRevision -> ReadCaller -> (MethodName -> Bool)
  -> Eff es (Either [Diagnostic] [PreparedTool])
admittedTools kb revision caller withinLimit = runExceptT $ do
  checked <- ExceptT (Right <$> checkRootAt kb revision)
  valid <- case checked of
    Passed root _ -> pure root
    Rejected (ValidationReport problems) -> throwE problems
  let Root _ _ code _ = validatedValue valid
  tools <- ExceptT (prepareTools code)
  let candidates = [(Text.pack name,tool)
        | tool@(PreparedTool (ToolDescriptor key@(MethodName name) _ _ result) _ _ _) <- tools
        , withinLimit key, not (containsBlobRef (rootType result))]
      names = map fst candidates
  unless (nub names == names) (throwE [errorDiagnostic "tool.duplicate" "Duplicate tool name"])
  granted <- ExceptT (send (AuthoriseTools caller valid names))
  pure [tool | (name,tool) <- candidates, elem name granted]

selectRootTool :: (ToolPreparation :> es, RootOpening :> es, Evolution.EvolutionStore :> es)
  => KnowledgeBase -> GitRevision -> Maybe EvolutionId -> MethodName -> Eff es (Either [Diagnostic] PreparedTool)
selectRootTool kb revision workspace name = runExceptT $ do
  tools <- ExceptT (listRootTools kb revision workspace)
  case [tool | tool@(PreparedTool (ToolDescriptor actual _ _ _) _ _ _) <- tools, actual == name] of
    [tool] -> pure tool
    _ -> throwE [errorDiagnostic "tool.unknown" ("No registered tool named " ++ coerce name)]

prepareRootAt :: (RootOpening :> es, RootExecution :> es)
  => KnowledgeBase -> GitRevision -> Eff es (Either [Diagnostic] PreparedRoot)
prepareRootAt kb@(KnowledgeBase repository _) revision = runExceptT $ do
  path <- ExceptT (pure (either (Left . pure . errorDiagnostic "kb.path") Right (rootLocation kb)))
  root <- ExceptT (loadRootAt repository revision (Subtree path))
  ExceptT (prepareRoot root)

checkRootAt :: (RootOpening :> es, RootExecution :> es, RootStore :> es)
  => KnowledgeBase -> GitRevision -> Eff es (CheckResult (Validated Root))
checkRootAt kb@(KnowledgeBase repository _) revision = case rootLocation kb of
  Left message -> pure (Rejected (ValidationReport [errorDiagnostic "kb.path" message]))
  Right path -> do
    loaded <- loadRootAt repository revision (Subtree path)
    either (pure . Rejected . ValidationReport) checkRoot loaded

inspectRootAt :: (RootOpening :> es, RootExecution :> es, RootStore :> es)
  => KnowledgeBase -> GitRevision -> Eff es (CheckResult (Validated Root, CheckedValue))
inspectRootAt kb revision = do
  checked <- checkRootAt kb revision
  case checked of
    Rejected report -> pure (Rejected report)
    Passed root (ValidationReport warnings) -> do
      value <- loadRootValueForChecking (validatedValue root)
      pure $ case value of
        Left diagnostics -> Rejected (ValidationReport (warnings ++ diagnostics))
        Right assertions -> Passed (root,assertions) (ValidationReport warnings)

-- Open the scaffold, validate it, and publish only a validated root.
initializeKnowledgeBase :: (KnowledgeBaseInitialization :> es, RootOpening :> es, RootExecution :> es, RootStore :> es)
  => FileTree -> InitializationTarget -> CommitMetadata -> Eff es (CheckResult InitializationResult)
initializeKnowledgeBase template target metadata = do
  opened <- openCapturedRoot template
  case opened of
    Left diagnostics -> pure (Rejected (ValidationReport diagnostics))
    Right root -> do
      checked <- checkRoot root
      case checked of
        Rejected report -> pure (Rejected report)
        Passed validated report@(ValidationReport warnings) -> do
          published <- publishInitialRoot target metadata validated
          pure $ either (Rejected . ValidationReport . (warnings ++)) (`Passed` report) published
