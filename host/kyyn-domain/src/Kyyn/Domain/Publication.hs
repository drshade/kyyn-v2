module Kyyn.Domain.Publication
  ( AcceptanceMode(..), AcceptanceResult(..), AcceptanceProblem(..), WorkingTreeOutcome(..)
  , InitializationTarget(..), InitializationResult(..)
  , CommitPath(..), PathChange(..), PathReason(..) ) where

import Kyyn.Domain.Mandate (LocalCaller)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evolution (EvolutionId)
import Kyyn.Domain.Git (GitRevision, LocalBranch)
import Kyyn.Domain.Path (RelativePath, DirectoryScope)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Workspace (EvolutionState)

data InitializationTarget = InitializationTarget
  DirectoryScope DirectoryScope (Maybe (KnowledgeBase, LocalBranch, Maybe GitRevision))
  deriving (Eq, Show)

data InitializationResult = InitializedRoot GitRevision LocalBranch KnowledgeBase WorkingTreeOutcome
  deriving (Eq, Show)

data AcceptanceMode = Ungoverned (Maybe LocalCaller) | Governed LocalCaller
  deriving (Eq, Show)

data AcceptanceResult
  = NotAccepted AcceptanceProblem
  | AcceptedCommit GitRevision WorkingTreeOutcome
  deriving (Eq, Show)

data AcceptanceProblem
  = BaseMismatch GitRevision (Maybe GitRevision)
  | NotReady EvolutionState
  | CheckoutMismatch LocalBranch (Maybe LocalBranch)
  | WorkspaceChanged EvolutionId
  | OverlappingEdits [RelativePath]
  | InvalidMaterial [Diagnostic]
  deriving (Eq, Show)

-- One repository-relative path an accepting commit would add, change or delete.
data CommitPath = CommitPath RelativePath PathChange PathReason deriving (Eq, Show)

data PathChange = PathAdded | PathModified | PathDeleted deriving (Eq, Show)

-- FormattingOnly: an assertion or recipe-state file Kyyn re-encodes with an unchanged value.
-- WorkspaceRecord: the evolution workspace retained with the accepted root.
-- ModeOnly: contents unchanged; the commit records a formerly executable file as non-executable.
data PathReason = KnowledgeChange | SourceChange | FormattingOnly | ModeOnly | WorkspaceRecord deriving (Eq, Show)

data WorkingTreeOutcome
  = WorkingTreeUpdated
  | WorkingTreeUpdateIncomplete [Diagnostic]
  deriving (Eq, Show)

