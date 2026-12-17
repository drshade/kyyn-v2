module Kyyn.Porcelain.Operation.Evolution (proposeAssertions, applyEvolution, evaluateWorkspace, checkEvolution, checkSavedCandidate, acceptStoredEvolution) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Domain.FileTree (fileTree)
import Kyyn.Types.Mandate (Principal, Purpose(..))
import Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation, authoriseAssertions)
import Kyyn.Porcelain.Capability.RootOpening (RootOpening)
import Kyyn.Porcelain.Operation.Root (checkRootAt)
import Kyyn.Domain.Evolution
import Kyyn.Domain.Git (GitRevision, LocalBranch, CommitMetadata)
import Kyyn.Domain.Diagnostic (CheckResult(..), ValidationReport(..), errorDiagnostic)
import Kyyn.Domain.Publication (AcceptanceResult(..), AcceptanceProblem(..))
import Kyyn.Domain.Root (Root(..))
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..), WorkspaceManifest(..), EvolutionKind(..), EvolutionState(..))
import Kyyn.Porcelain.Capability.EvolutionExecution (EvolutionExecution, evaluateEvolution)
import Kyyn.Porcelain.Capability.EvolutionStore (EvolutionStore, StoredCandidate, saveCandidate, saveCheckedCandidate, loadCandidate, markReady, readEvolutionState)
import Kyyn.Porcelain.Capability.EvolutionAuthoring (EvolutionAuthoring(..), ProposalProblem(..), captureEvolution)
import Kyyn.Porcelain.Capability.RootPublication (RootPublication, acceptEvolution)
import Kyyn.Porcelain.Capability.RootExecution (RootExecution)
import Kyyn.Porcelain.Operation.Validation (checkCandidate, checkRoot)
import Kyyn.Porcelain.Capability.RootStore (RootStore, materializeRoot)
import Kyyn.Porcelain.Validated (Validated, validatedValue)

-- A principal submits data only. Derive the entire plan against the full
-- accepted base and authorise it before allocating any workspace.
proposeAssertions :: (RootOpening :> es, RootExecution :> es, RootStore :> es, MandateEvaluation :> es,
    EvolutionAuthoring :> es, EvolutionStore :> es)
  => KnowledgeBase -> GitRevision -> Principal -> EvolutionName -> Text -> Eff es (Either ProposalProblem EvolutionId)
proposeAssertions kb revision who (EvolutionName name) source = runExceptT $ do
  let private action = ExceptT (either (const (Left ProposalDenied)) Right <$> action)
      checked action = ExceptT $ do
        result <- action
        pure $ case result of
          Rejected _ -> Left ProposalDenied
          Passed value _ -> Right value
  base <- checked (checkRootAt kb revision)
  let root@(Root _ _ code _) = validatedValue base
  (target,report,actions,change) <- ExceptT (send (PlanAssertions root source))
  private (authoriseAssertions (Impersonate who) base Submit actions)
  valid <- checked (checkRoot target)
  notes <- either (const (throwE ProposalDenied)) pure (fileTree [])
  let snapshot = WorkspaceSnapshot (WorkspaceManifest revision name "" Draft (AssertionOnly who)) code change notes
  workspace@(EvolutionWorkspace _ identity) <- private (send (WriteProposal kb snapshot))
  let candidate = Candidate (EvolutionContext kb identity (Before revision) snapshot) report valid
  stored <- ExceptT (Right <$> saveCandidate (fmap validatedValue candidate))
  ExceptT (Right <$> saveCheckedCandidate stored candidate)
  private (markReady workspace)
  pure identity

evaluateWorkspace :: (EvolutionAuthoring :> es, EvolutionExecution :> es, EvolutionStore :> es, RootStore :> es)
  => EvolutionWorkspace -> Eff es (Either PreviewRejection (Candidate Root))
evaluateWorkspace workspace = do
  captured <- captureEvolution workspace
  either (pure . Left . ProposedCodeRejected) applyEvolution captured

checkEvolution :: (EvolutionAuthoring :> es, EvolutionExecution :> es, EvolutionStore :> es,
    RootExecution :> es, RootStore :> es)
  => EvolutionWorkspace -> Eff es (Either PreviewRejection (CheckResult (Candidate (Validated Root))))
checkEvolution workspace = do
  captured <- captureEvolution workspace
  evaluated <- either (pure . Left . ProposedCodeRejected) applyStoredEvolution captured
  traverse (\(stored,candidate) -> do
    checked <- checkCandidate candidate
    case checked of
      Passed validated _ -> saveCheckedCandidate stored validated
      _ -> pure ()
    pure checked) evaluated

checkSavedCandidate :: (EvolutionStore :> es, RootExecution :> es, RootStore :> es)
  => EvolutionWorkspace -> Eff es (CheckResult (Candidate (Validated Root)))
checkSavedCandidate workspace = do
  loaded <- loadCandidate workspace
  case loaded of
    Left diagnostics -> pure (Rejected (ValidationReport diagnostics))
    Right Nothing -> pure (Rejected (ValidationReport [errorDiagnostic "evolution.no-candidate"
      "Check this evolution first; no saved candidate is available"]))
    Right (Just candidate) -> checkCandidate candidate

applyEvolution :: (EvolutionExecution :> es, EvolutionStore :> es, RootStore :> es)
  => CapturedEvolution -> Eff es (Either PreviewRejection (Candidate Root))
applyEvolution captured = fmap (fmap snd) (applyStoredEvolution captured)

applyStoredEvolution :: (EvolutionExecution :> es, EvolutionStore :> es, RootStore :> es)
  => CapturedEvolution -> Eff es (Either PreviewRejection (StoredCandidate, Candidate Root))
applyStoredEvolution captured = do
  evaluated <- evaluateEvolution captured
  case evaluated of
    Left rejection -> pure (Left rejection)
    Right (EvaluatedEvolution capturedValue (After schema) value report) -> do
      let CapturedEvolution context _ _ = capturedValue
          EvolutionContext _ _ _ (WorkspaceSnapshot _ target _ _) = context
      materialized <- materializeRoot schema target value
      case materialized of
        Left diagnostics -> pure (Left (ProposedCodeRejected diagnostics))
        Right root -> do
          let candidate = Candidate context report root
          stored <- saveCandidate candidate
          pure (Right (stored,candidate))

acceptStoredEvolution :: (RootPublication :> es, EvolutionStore :> es, RootExecution :> es, RootStore :> es)
  => LocalBranch -> CommitMetadata -> EvolutionWorkspace -> Eff es AcceptanceResult
acceptStoredEvolution branch metadata workspace = do
  state <- readEvolutionState workspace
  case state of
    Left diagnostics -> pure (NotAccepted (InvalidMaterial diagnostics))
    Right observed | observed /= Ready -> pure (NotAccepted (NotReady observed))
    Right _ -> do
      checked <- checkSavedCandidate workspace
      case checked of
        Rejected (ValidationReport diagnostics) -> pure (NotAccepted (InvalidMaterial diagnostics))
        Passed value _ -> acceptEvolution branch metadata value
