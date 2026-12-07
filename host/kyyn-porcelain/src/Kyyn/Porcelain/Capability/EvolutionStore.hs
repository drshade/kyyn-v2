{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.EvolutionStore
  ( EvolutionStore(..), StoredCandidate(..), readWorkspace, matchesCapturedInputs, saveCandidate, loadCandidate
  , saveCheckedCandidate, loadCheckedCandidate
  , listEvolutions, resolveEvolution, readEvolutionState, markReady, markDraft, exportAcceptedWorkspace, previewAcceptedWorkspace, workspaceLocation
  , readEvolutionSummary, readArchivedReport, inspectEvolution, inspectEvolutionCandidate ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evolution (EvolutionId, evolutionIdName, EvolutionWorkspace(..), EvolutionContext, Candidate(..), EvolutionFilter, EvolutionSummary(..))
import Kyyn.Domain.EvolutionReport (EvolutionReport)
import Kyyn.Domain.Workspace (EvolutionState(..), WorkspaceSnapshot)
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
  ReadEvolutionSummary :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] EvolutionSummary)
  ReadArchivedReport :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] (Maybe EvolutionReport))
  ListEvolutions :: KnowledgeBase -> EvolutionFilter -> EvolutionStore m (Either [Diagnostic] [EvolutionSummary])
  ResolveEvolution :: KnowledgeBase -> EvolutionId -> EvolutionStore m (Either [Diagnostic] EvolutionWorkspace)
  ReadEvolutionState :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] EvolutionState)
  MarkReady :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] ())
  MarkDraft :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] ())
  ExportAcceptedWorkspace :: Candidate (Validated Root) -> EvolutionStore m (Either [Diagnostic] (TreePath, FileTree))
  PreviewAcceptedWorkspace :: Candidate Root -> EvolutionStore m (Either [Diagnostic] (TreePath, FileTree))
  ReadWorkspace :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] WorkspaceSnapshot)
  MatchesCapturedInputs :: EvolutionContext -> EvolutionStore m (Either [Diagnostic] Bool)
  SaveCheckedCandidate :: StoredCandidate -> Candidate (Validated Root) -> EvolutionStore m ()
  LoadCheckedCandidate :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] (Maybe (Candidate Root)))
  SaveCandidate :: Candidate Root -> EvolutionStore m StoredCandidate
  LoadCandidate :: EvolutionWorkspace -> EvolutionStore m (Either [Diagnostic] (Maybe (Candidate Root)))

type instance DispatchOf EvolutionStore = Dynamic

readEvolutionSummary :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] EvolutionSummary)
readEvolutionSummary = send . ReadEvolutionSummary

readArchivedReport :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] (Maybe EvolutionReport))
readArchivedReport = send . ReadArchivedReport

inspectEvolution :: EvolutionStore :> es => EvolutionWorkspace
  -> Eff es (Either [Diagnostic] (EvolutionSummary, Maybe EvolutionReport))
inspectEvolution workspace = fmap (\(summary, report, _) -> (summary, report)) <$> inspectEvolutionCandidate workspace

-- As inspectEvolution, with the saved candidate an unaccepted evolution's report came from.
inspectEvolutionCandidate :: EvolutionStore :> es => EvolutionWorkspace
  -> Eff es (Either [Diagnostic] (EvolutionSummary, Maybe EvolutionReport, Maybe (Candidate Root)))
inspectEvolutionCandidate workspace = do
  summary <- readEvolutionSummary workspace
  case summary of
    Left diagnostics -> pure (Left diagnostics)
    Right value@(EvolutionSummary _ _ state) -> case state of
      Accepted -> fmap (\report -> (value, report, Nothing)) <$> readArchivedReport workspace
      _ -> fmap (\saved -> (value, fmap (\(Candidate _ report _) -> report) saved, saved)) <$> loadCandidate workspace

readWorkspace :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] WorkspaceSnapshot)
readWorkspace = send . ReadWorkspace

matchesCapturedInputs :: EvolutionStore :> es => EvolutionContext -> Eff es (Either [Diagnostic] Bool)
matchesCapturedInputs = send . MatchesCapturedInputs

saveCandidate :: EvolutionStore :> es => Candidate Root -> Eff es StoredCandidate
saveCandidate = send . SaveCandidate

loadCandidate :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] (Maybe (Candidate Root)))
loadCandidate = send . LoadCandidate

listEvolutions :: EvolutionStore :> es => KnowledgeBase -> EvolutionFilter -> Eff es (Either [Diagnostic] [EvolutionSummary])
listEvolutions kb = send . ListEvolutions kb

resolveEvolution :: EvolutionStore :> es => KnowledgeBase -> EvolutionId -> Eff es (Either [Diagnostic] EvolutionWorkspace)
resolveEvolution kb = send . ResolveEvolution kb

readEvolutionState :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] EvolutionState)
readEvolutionState = send . ReadEvolutionState

markReady :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] ())
markReady = send . MarkReady

markDraft :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] ())
markDraft = send . MarkDraft

exportAcceptedWorkspace :: EvolutionStore :> es => Candidate (Validated Root) -> Eff es (Either [Diagnostic] (TreePath, FileTree))
exportAcceptedWorkspace = send . ExportAcceptedWorkspace

-- The archive exportAcceptedWorkspace would produce, for a candidate that has not been validated.
previewAcceptedWorkspace :: EvolutionStore :> es => Candidate Root -> Eff es (Either [Diagnostic] (TreePath, FileTree))
previewAcceptedWorkspace = send . PreviewAcceptedWorkspace

saveCheckedCandidate :: EvolutionStore :> es => StoredCandidate -> Candidate (Validated Root) -> Eff es ()
saveCheckedCandidate stored = send . SaveCheckedCandidate stored

loadCheckedCandidate :: EvolutionStore :> es => EvolutionWorkspace -> Eff es (Either [Diagnostic] (Maybe (Candidate Root)))
loadCheckedCandidate = send . LoadCheckedCandidate
