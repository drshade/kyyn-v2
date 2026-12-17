module Kyyn.Porcelain.Operation.Evolution (reviewAssertions, acceptAssertions, proposeAssertions, acceptStoredEvolutionAs, applyEvolution, evaluateWorkspace, checkEvolution, checkSavedCandidate, acceptStoredEvolution) where

import Control.Monad (unless, when)
import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE, withExceptT)
import qualified Data.Text.Encoding as Text
import Kyyn.Domain.Path (relativeName)
import Kyyn.Domain.AssertionProposal (AssertionEffects, allActions)
import Data.Text (Text)
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Mandate (LocalCaller(..))
import Kyyn.Domain.FileTree (fileTree, files)
import Kyyn.Types.Mandate (Principal, Purpose(..))
import Kyyn.Porcelain.Capability.MandateEvaluation (MandateEvaluation, authoriseAssertions)
import Kyyn.Porcelain.Capability.RootOpening (RootOpening)
import Kyyn.Porcelain.Operation.Root (checkRootAt)
import Kyyn.Domain.Evolution
import Kyyn.Domain.Git (GitRevision, LocalBranch, CommitMetadata)
import Kyyn.Domain.Diagnostic (Diagnostic, CheckResult(..), ValidationReport(..), errorDiagnostic)
import Kyyn.Domain.Publication (AcceptanceResult(..), AcceptanceProblem(..))
import Kyyn.Domain.Root (Root(..))
import Kyyn.Domain.Workspace (WorkspaceSnapshot(..), WorkspaceManifest(..), EvolutionKind(..), EvolutionState(..))
import Kyyn.Porcelain.Capability.EvolutionExecution (EvolutionExecution, evaluateEvolution)
import Kyyn.Porcelain.Capability.EvolutionStore (EvolutionStore, StoredCandidate, saveCandidate, saveCheckedCandidate, loadCandidate, loadCheckedCandidate, matchesCapturedInputs, markReady, readEvolutionState)
import Kyyn.Porcelain.Capability.EvolutionAuthoring (EvolutionAuthoring(..), ProposalProblem(..), captureEvolution)
import Kyyn.Porcelain.Capability.RootPublication (RootPublication(..))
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
  private (authoriseAssertions (Impersonate who) base Submit (allActions actions))
  valid <- checked (checkRoot target)
  notes <- either (const (throwE ProposalDenied)) pure (fileTree [])
  let snapshot = WorkspaceSnapshot (WorkspaceManifest Nothing Nothing revision name "" Draft (AssertionOnly who)) code change notes
  workspace@(EvolutionWorkspace _ identity) <- private (send (WriteProposal kb snapshot))
  let candidate = Candidate (EvolutionContext kb identity (Before revision) snapshot) report valid
  stored <- ExceptT (Right <$> saveCandidate (fmap validatedValue candidate))
  ExceptT (Right <$> saveCheckedCandidate stored candidate)
  private (markReady workspace)
  pure identity

-- Only the bounded review leaves this operation. Neither the accepted
-- root nor a candidate supplied by a caller can stand in for the capture.
reviewAssertions :: (RootOpening :> es, RootExecution :> es, RootStore :> es, MandateEvaluation :> es,
    EvolutionAuthoring :> es, EvolutionStore :> es)
  => EvolutionWorkspace -> GitRevision -> LocalCaller -> Eff es (Either [Diagnostic] (Principal,[AssertionEffects]))
reviewAssertions workspace revision caller = runExceptT $ do
  (_,who,actions) <- checkedProposal workspace revision caller Review
  pure (who,actions)

acceptAssertions :: (RootOpening :> es, RootExecution :> es, RootStore :> es, MandateEvaluation :> es,
    EvolutionAuthoring :> es, EvolutionStore :> es, RootPublication :> es)
  => EvolutionWorkspace -> GitRevision -> LocalCaller -> LocalBranch -> CommitMetadata
  -> Eff es (Either [Diagnostic] AcceptanceResult)
acceptAssertions workspace revision caller branch metadata = runExceptT $ do
  (candidate,_,_) <- checkedProposal workspace revision caller Accept
  checked <- ExceptT (Right <$> checkCandidate candidate)
  case checked of
    Rejected (ValidationReport ds) -> throwE ds
    Passed validated _ -> ExceptT (Right <$> send (AcceptEvolution (Just caller) branch metadata validated))

checkedProposal :: (RootOpening :> es, RootExecution :> es, RootStore :> es, MandateEvaluation :> es,
    EvolutionAuthoring :> es, EvolutionStore :> es)
  => EvolutionWorkspace -> GitRevision -> LocalCaller -> Purpose
  -> ExceptT [Diagnostic] (Eff es) (Candidate Root,Principal,[AssertionEffects])
checkedProposal workspace@(EvolutionWorkspace kb _) revision caller purpose = do
  let denied = throwE [errorDiagnostic "mandate.refused" "Cannot establish proposal access"]
  result <- ExceptT (Right <$> checkRootAt kb revision)
  base <- case result of
    Rejected _ -> denied
    Passed value _ -> pure value
  when (purpose == Accept) (ExceptT (authoriseAssertions caller base Accept []))
  state <- ExceptT (readEvolutionState workspace)
  unless (state == Ready) denied
  saved <- ExceptT (loadCheckedCandidate workspace)
  candidate@(Candidate context report target) <- maybe denied pure saved
  latest <- ExceptT (loadCandidate workspace)
  unless (latest == saved) denied
  matches <- ExceptT (matchesCapturedInputs context)
  let EvolutionContext _ _ (Before before) (WorkspaceSnapshot manifest code change _) = context
      root@(Root _ _ acceptedCode _) = validatedValue base
  unless (matches && before == revision && code == acceptedCode) denied
  who <- case manifest of
    WorkspaceManifest Nothing Nothing origin _ "" _ (AssertionOnly principal) | origin == revision -> pure principal
    _ -> denied
  source <- case files change of
    [(path,bytes)] | relativeName path == "proposal.dhall" -> either (const denied) pure (Text.decodeUtf8' bytes)
    _ -> denied
  -- Reconstruct requested and implicit actions as data. No workspace
  -- module is compiled or invoked to interpret a proposal.
  (expected,observed,actions,inputs) <- withExceptT (const [errorDiagnostic "proposal.invalid" "Invalid captured proposal"]) (ExceptT (send (PlanAssertions root source)))
  unless (target == expected && report == observed && change == inputs) denied
  when (purpose == Accept && caller /= LocalOperator)
    (ExceptT (authoriseAssertions (Impersonate who) base Submit (allActions actions)))
  ExceptT (authoriseAssertions caller base purpose (allActions actions))
  pure (candidate,who,actions)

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
acceptStoredEvolution = acceptStoredEvolutionAs Nothing

acceptStoredEvolutionAs :: (RootPublication :> es, EvolutionStore :> es, RootExecution :> es, RootStore :> es)
  => Maybe LocalCaller -> LocalBranch -> CommitMetadata -> EvolutionWorkspace -> Eff es AcceptanceResult
acceptStoredEvolutionAs actor branch metadata workspace = do
  state <- readEvolutionState workspace
  case state of
    Left diagnostics -> pure (NotAccepted (InvalidMaterial diagnostics))
    Right observed | observed /= Ready -> pure (NotAccepted (NotReady observed))
    Right _ -> do
      checked <- checkSavedCandidate workspace
      case checked of
        Rejected (ValidationReport diagnostics) -> pure (NotAccepted (InvalidMaterial diagnostics))
        Passed value _ -> send (AcceptEvolution actor branch metadata value)
