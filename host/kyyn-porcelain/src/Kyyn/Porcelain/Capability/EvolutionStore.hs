{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.EvolutionStore
  ( EvolutionStore(..), StoredCandidate(..), readWorkspace, matchesCapturedInputs, saveCandidate, loadCandidate
  , saveCheckedCandidate, loadCheckedCandidate
  , listEvolutions, recordHistory, entityHistory, resolveEvolution, readEvolutionState, markReady, markDraft, exportAcceptedWorkspace, previewAcceptedWorkspace, workspaceLocation
  , readEvolutionDetails, readEvolutionSummary, retainedSource, readArchivedReport, inspectEvolution, inspectEvolutionCandidate ) where

import qualified Data.Text as Text
import qualified Kyyn.Types.Assertion as K
import Kyyn.Domain.Inspection (RecordHistoryEntry(..))
import Kyyn.Domain.SnapshotReport (SnapshotStep(..), SnapshotChange(..), AssertionChange(..))
import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Publication (AcceptanceMode(..))
import Kyyn.Domain.Diagnostic (Diagnostic(..))
import Kyyn.Domain.Evolution (EvolutionId, evolutionIdName, EvolutionWorkspace(..), EvolutionContext, Candidate(..), EvolutionFilter(..), EvolutionSummary(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport(..), SourceDelta)
import Kyyn.Domain.Workspace (EvolutionState(..), WorkspaceManifest, WorkspaceSnapshot)
import Kyyn.Domain.Root (Root)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase, knowledgeBasePath)
import Kyyn.Domain.Path (RelativePath, relativePath)
import Kyyn.Domain.Git (TreePath)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Porcelain.Validated (Validated)

workspaceLocation :: EvolutionWorkspace -> Either String RelativePath
workspaceLocation (EvolutionWorkspace kb identity) =
  relativePath ("evolutions/" ++ evolutionIdName identity) >>= knowledgeBasePath kb

newtype StoredCandidate = StoredCandidate RelativePath deriving (Eq, Show)

data EvolutionStore :: Effect where
  ReadEvolutionDetails :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] (EvolutionSummary,WorkspaceManifest))
  RetainedSource :: EvolutionWorkspace -> [SourceDelta] -> EvolutionStore m (Either [Diagnostic] (WorkspaceManifest,Maybe [RelativePath]))
  ReadArchivedReport :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] EvolutionReport)
  ListEvolutionIds :: KnowledgeBase -> EvolutionStore m (Either [Diagnostic] [EvolutionId])
  ResolveEvolution :: KnowledgeBase -> EvolutionId -> EvolutionStore m (Either [Diagnostic] EvolutionWorkspace)
  ReadEvolutionState :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] EvolutionState)
  MarkReady :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] ())
  MarkDraft :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] ())
  ExportAcceptedWorkspace :: AcceptanceMode -> Candidate (Validated Root) -> EvolutionStore m (Either [Diagnostic] (TreePath, FileTree))
  PreviewAcceptedWorkspace :: Candidate Root -> EvolutionStore m (Either [Diagnostic] (TreePath, FileTree))
  ReadWorkspace :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] WorkspaceSnapshot)
  MatchesCapturedInputs :: EvolutionContext -> EvolutionStore m (Either [Diagnostic] Bool)
  SaveCheckedCandidate :: StoredCandidate -> Candidate (Validated Root) -> EvolutionStore m ()
  LoadCheckedCandidate :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] (Maybe (Candidate Root)))
  SaveCandidate :: Candidate Root -> EvolutionStore m StoredCandidate
  LoadCandidate :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] (Maybe (Candidate Root)))

type instance DispatchOf EvolutionStore = Dynamic

readEvolutionSummary :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] EvolutionSummary)
readEvolutionSummary workspace = fmap fst <$> readEvolutionDetails workspace

readEvolutionDetails :: EvolutionStore :> es => EvolutionWorkspace
  -> Eff es (Either [Diagnostic] (EvolutionSummary,WorkspaceManifest))
readEvolutionDetails = send . ReadEvolutionDetails

retainedSource :: EvolutionStore :> es => EvolutionWorkspace -> [SourceDelta]
  -> Eff es (Either [Diagnostic] (WorkspaceManifest,Maybe [RelativePath]))
retainedSource workspace = send . RetainedSource workspace

readArchivedReport :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] EvolutionReport)
readArchivedReport = send . ReadArchivedReport

inspectEvolution :: EvolutionStore :> es => EvolutionWorkspace
  -> Eff es (Either [Diagnostic] (EvolutionSummary, Maybe EvolutionReport))
inspectEvolution workspace = do
  summary <- readEvolutionSummary workspace
  case summary of
    Left diagnostics -> pure (Left diagnostics)
    Right value -> fmap (\(report,_) -> (value,report)) <$> inspectEvolutionCandidate value

-- Read the summary first so inspection can retain it if the report fails.
inspectEvolutionCandidate :: EvolutionStore :> es => EvolutionSummary
  -> Eff es (Either [Diagnostic] (Maybe EvolutionReport, Maybe (Candidate Root)))
inspectEvolutionCandidate (EvolutionSummary workspace _ state) = case state of
  Accepted -> fmap (\report -> (Just report, Nothing)) <$> readArchivedReport workspace
  _ -> fmap (\saved -> (fmap (\(Candidate _ report _) -> report) saved, saved)) <$> loadCandidate workspace

readWorkspace :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] WorkspaceSnapshot)
readWorkspace = send . ReadWorkspace

matchesCapturedInputs :: EvolutionStore :> es => EvolutionContext -> Eff es (Either [Diagnostic] Bool)
matchesCapturedInputs = send . MatchesCapturedInputs

saveCandidate :: EvolutionStore :> es => Candidate Root -> Eff es StoredCandidate
saveCandidate = send . SaveCandidate

loadCandidate :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] (Maybe (Candidate Root)))
loadCandidate = send . LoadCandidate

listEvolutions :: EvolutionStore :> es => KnowledgeBase -> EvolutionFilter -> Eff es (Either [Diagnostic] [EvolutionSummary])
listEvolutions kb selection = do
  ids <- send (ListEvolutionIds kb)
  case ids of
    Left ds -> pure (Left ds)
    Right names -> do
      results <- traverse (readEvolutionSummary . EvolutionWorkspace kb) names
      pure $ do
        summaries <- sequence results
        pure [summary | summary@(EvolutionSummary _ _ state) <- summaries, selection == AllEvolutions || state /= Draft]

-- Scan accepted reports in ID order. Keep individual failures local so
-- an unreadable manifest or report cannot erase other retained changes.
recordHistory :: EvolutionStore :> es => KnowledgeBase -> K.AttributeId -> K.EntityId
  -> Eff es ([RecordHistoryEntry],[Diagnostic])
recordHistory kb = history kb . Just

entityHistory :: EvolutionStore :> es => KnowledgeBase -> K.EntityId -> Eff es ([RecordHistoryEntry],[Diagnostic])
entityHistory kb = history kb Nothing

history :: EvolutionStore :> es => KnowledgeBase -> Maybe K.AttributeId -> K.EntityId
  -> Eff es ([RecordHistoryEntry],[Diagnostic])
history kb attribute wanted = do
  ids <- send (ListEvolutionIds kb)
  case ids of
    Left ds -> pure ([],ds)
    Right names -> mconcat <$> traverse inspect names
  where
    inspect identity = do
      let workspace = EvolutionWorkspace kb identity
          locate (Diagnostic level code message location) = Diagnostic level code
            (Text.pack ("evolutions/" ++ evolutionIdName identity ++ "/manifest.dhall: ") <> message) location
      summary <- readEvolutionSummary workspace
      case summary of
        Left ds -> pure ([],map locate ds)
        Right (EvolutionSummary _ _ Accepted) -> do
          archived <- readArchivedReport workspace
          pure $ case archived of
            Left ds -> ([],ds)
            Right (EvolutionReport _ steps _ _) ->
              ([RecordHistoryEntry identity number origin reason delta |
                (number,SnapshotStep origin reason changes) <- zip [1..] steps,
                KnowledgeChange delta <- changes,
                let K.Assertion key name _ = case delta of Asserted row -> row; Withdrawn row -> row,
                maybe True (== name) attribute, key == wanted],[])
        Right _ -> pure ([],[])

resolveEvolution :: EvolutionStore :> es => KnowledgeBase -> EvolutionId -> Eff es (Either [Diagnostic] EvolutionWorkspace)
resolveEvolution kb = send . ResolveEvolution kb

readEvolutionState :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] EvolutionState)
readEvolutionState = send . ReadEvolutionState

markReady :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] ())
markReady = send . MarkReady

markDraft :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] ())
markDraft = send . MarkDraft

exportAcceptedWorkspace :: EvolutionStore :> es => Candidate (Validated Root) -> Eff es (Either [Diagnostic] (TreePath, FileTree))
exportAcceptedWorkspace = send . ExportAcceptedWorkspace (Ungoverned Nothing)

-- The archive exportAcceptedWorkspace would produce, for a candidate that has not been validated.
previewAcceptedWorkspace :: EvolutionStore :> es => Candidate Root -> Eff es (Either [Diagnostic] (TreePath, FileTree))
previewAcceptedWorkspace = send . PreviewAcceptedWorkspace

saveCheckedCandidate :: EvolutionStore :> es => StoredCandidate -> Candidate (Validated Root) -> Eff es ()
saveCheckedCandidate stored = send . SaveCheckedCandidate stored

loadCheckedCandidate :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] (Maybe (Candidate Root)))
loadCheckedCandidate = send . LoadCheckedCandidate
