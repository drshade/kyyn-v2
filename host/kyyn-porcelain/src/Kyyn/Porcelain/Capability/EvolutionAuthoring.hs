{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.EvolutionAuthoring
  ( EvolutionAuthoring(..), ProposalProblem(..), createEvolution, createEvolutionWithInputTypes, createAssertionProposal, captureEvolution ) where

import Effectful (Eff, Effect, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Data.Text (Text)
import Kyyn.Domain.Root (Root)
import Kyyn.Domain.EvolutionReport (EvolutionReport)
import Kyyn.Domain.FileTree (FileTree)
import Kyyn.Types.Assertion (Changes)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.AssertionProposal (AssertionProposal)
import Kyyn.Domain.Evolution (EvolutionName, EvolutionWorkspace, CapturedEvolution)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Workspace (EvolutionKind, WorkspaceSnapshot)
import Kyyn.Types.KnowledgeBase (RecipeId)

-- Only diagnostics derived exclusively from the caller's input and the
-- public vocabulary may be returned to a restricted principal.
data ProposalProblem = ProposalInput [Diagnostic] | ProposalDenied

data EvolutionAuthoring :: Effect where
  PlanAssertions :: Root -> Text -> EvolutionAuthoring m (Either ProposalProblem (Root, EvolutionReport, [Changes], FileTree))
  WriteProposal :: KnowledgeBase -> WorkspaceSnapshot -> EvolutionAuthoring m (Either [Diagnostic] EvolutionWorkspace)
  CreateEvolution :: KnowledgeBase -> EvolutionName -> GitRevision -> EvolutionKind -> Bool
    -> EvolutionAuthoring m (Either [Diagnostic] EvolutionWorkspace)
  CreateAssertionProposal :: KnowledgeBase -> EvolutionName -> GitRevision -> RecipeId -> AssertionProposal
    -> EvolutionAuthoring m (Either [Diagnostic] EvolutionWorkspace)
  CaptureEvolution :: EvolutionWorkspace
    -> EvolutionAuthoring m (Either [Diagnostic] CapturedEvolution)

type instance DispatchOf EvolutionAuthoring = Dynamic

createEvolution :: EvolutionAuthoring :> es => KnowledgeBase -> EvolutionName -> GitRevision -> EvolutionKind
  -> Eff es (Either [Diagnostic] EvolutionWorkspace)
createEvolution kb name revision kind = createEvolutionWithInputTypes kb name revision kind False

createEvolutionWithInputTypes :: EvolutionAuthoring :> es => KnowledgeBase -> EvolutionName -> GitRevision -> EvolutionKind -> Bool
  -> Eff es (Either [Diagnostic] EvolutionWorkspace)
createEvolutionWithInputTypes kb name revision kind = send . CreateEvolution kb name revision kind

createAssertionProposal :: EvolutionAuthoring :> es => KnowledgeBase -> EvolutionName -> GitRevision
  -> RecipeId -> AssertionProposal -> Eff es (Either [Diagnostic] EvolutionWorkspace)
createAssertionProposal kb name revision recipe = send . CreateAssertionProposal kb name revision recipe

captureEvolution :: EvolutionAuthoring :> es => EvolutionWorkspace
  -> Eff es (Either [Diagnostic] CapturedEvolution)
captureEvolution = send . CaptureEvolution
