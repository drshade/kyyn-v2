{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.EvolutionAuthoring
  ( EvolutionAuthoring(..), ProposalProblem(..), createEvolution, createEvolutionWithInputTypes, createAssertionProposal, captureEvolution ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Data.Text (Text)
import Kyyn.Domain.EvolutionScope (Claim)
import Kyyn.Domain.SourceProposal (SourceStep)
import Kyyn.Domain.Mandate (LocalCaller)
import Kyyn.Domain.Root (Root)
import Kyyn.Domain.EvolutionReport (EvolutionReport)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.AssertionProposal (AssertionProposal, AssertionEffects)
import Kyyn.Domain.Evolution (EvolutionName, EvolutionWorkspace, CapturedEvolution)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Workspace (EvolutionKind, WorkspaceSnapshot)
import Kyyn.Types.KnowledgeBase (RecipeId)

-- Only diagnostics derived exclusively from the caller's input and the
-- public vocabulary may be returned to a restricted principal.
data ProposalProblem = ProposalInput [Diagnostic] | ProposalDenied

data EvolutionAuthoring :: Effect where
  ObserveSource :: CapturedEvolution -> EvolutionAuthoring m (Either [Diagnostic] [Claim])
  VerifySource :: FileTree -> FileTree -> EvolutionReport -> EvolutionAuthoring m (Either [Diagnostic] [SourceStep])
  PlanAssertions :: Root -> Text -> EvolutionAuthoring m (Either ProposalProblem (Root, EvolutionReport, [AssertionEffects], FileTree))
  WriteProposal :: KnowledgeBase -> WorkspaceSnapshot -> EvolutionAuthoring m (Either [Diagnostic] EvolutionWorkspace)
  CreateEvolution :: Maybe LocalCaller -> KnowledgeBase -> EvolutionName -> GitRevision -> EvolutionKind -> Bool
    -> EvolutionAuthoring m (Either [Diagnostic] EvolutionWorkspace)
  CreateAssertionProposal :: Maybe LocalCaller -> KnowledgeBase -> EvolutionName -> GitRevision -> RecipeId -> AssertionProposal
    -> EvolutionAuthoring m (Either [Diagnostic] EvolutionWorkspace)
  CaptureEvolution :: EvolutionWorkspace
    -> EvolutionAuthoring m (Either [Diagnostic] CapturedEvolution)

type instance DispatchOf EvolutionAuthoring = Dynamic

createEvolution :: EvolutionAuthoring :> es => KnowledgeBase -> EvolutionName -> GitRevision -> EvolutionKind
  -> Eff es (Either [Diagnostic] EvolutionWorkspace)
createEvolution kb name revision kind = createEvolutionWithInputTypes Nothing kb name revision kind False

createEvolutionWithInputTypes :: EvolutionAuthoring :> es => Maybe LocalCaller -> KnowledgeBase -> EvolutionName -> GitRevision -> EvolutionKind -> Bool
  -> Eff es (Either [Diagnostic] EvolutionWorkspace)
createEvolutionWithInputTypes author kb name revision kind = send . CreateEvolution author kb name revision kind

createAssertionProposal :: EvolutionAuthoring :> es => Maybe LocalCaller -> KnowledgeBase -> EvolutionName -> GitRevision
  -> RecipeId -> AssertionProposal -> Eff es (Either [Diagnostic] EvolutionWorkspace)
createAssertionProposal author kb name revision recipe = send . CreateAssertionProposal author kb name revision recipe

captureEvolution :: EvolutionAuthoring :> es => EvolutionWorkspace
  -> Eff es (Either [Diagnostic] CapturedEvolution)
captureEvolution = send . CaptureEvolution
