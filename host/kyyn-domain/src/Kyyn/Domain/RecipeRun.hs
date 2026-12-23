{-# LANGUAGE OverloadedStrings, DuplicateRecordFields #-}
module Kyyn.Domain.RecipeRun
  ( RecipeRunId, recipeRunId, runIdText, PreparedRecipeRun(..), RecipeRunHeader(..)
  , RunEvent(..), RunEventBody(..), SequencedRunEvent(..), RecipeRunSummary(..), RecipeRunPage(..), RecipeRunListing(..)
  , FlowObservation(..), FlowSummary(..), OperationIdentity(..), RunStatus(..), terminalStatus
  ) where

import Kyyn.Types.Caller (Caller)
import Kyyn.Types.FlowObservation
import Kyyn.Domain.RecipeRunId
import Kyyn.Domain.FlowInstance (FlowInstanceId)
import Data.Aeson (Value)
import Data.Text (Text)
import Numeric.Natural (Natural)
import Kyyn.Domain.CompiledProgram (BuildIdentity)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.Evolution (EvolutionId)
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Recipe (RecipeId)
import Kyyn.Types.KnowledgeBase (FlowEntryRef)

data PreparedRecipeRun = PreparedRecipeRun
  { knowledgeBase :: KnowledgeBase, caller :: Caller, recipe :: RecipeId, flow :: FlowEntryRef
  , before :: GitRevision, build :: BuildIdentity, graph :: Value, mermaid :: Text, instanceId :: Maybe FlowInstanceId
  } deriving (Eq, Show)
data RecipeRunHeader = RecipeRunHeader
  { runId :: RecipeRunId, caller :: Caller, recipe :: RecipeId, flow :: FlowEntryRef
  , before :: GitRevision, build :: BuildIdentity, startedAt :: Text, graph :: Value, mermaid :: Text, instanceId :: Maybe FlowInstanceId
  } deriving (Eq, Show)
data RunEventBody = FlowObserved FlowObservation | RunCompleted EvolutionId | RunFailed [Diagnostic] | RunCancelled | RunSuspended Natural | RunReturned
  deriving (Eq, Show)
data RunEvent = RunEvent { elapsedNanos :: Natural, body :: RunEventBody } deriving (Eq, Show)
data SequencedRunEvent = SequencedRunEvent Natural RunEvent deriving (Eq, Show)
data RunStatus = Active | Interrupted | Completed EvolutionId | Failed | Cancelled | Suspended Natural | Returned deriving (Eq, Show)
data RecipeRunSummary = RecipeRunSummary { header :: RecipeRunHeader, status :: RunStatus, eventCount :: Natural }
  deriving (Eq, Show)
data RecipeRunListing = RecipeRunListing { runs :: [RecipeRunSummary], unavailable :: [Diagnostic] } deriving (Eq, Show)
data RecipeRunPage = RecipeRunPage
  { summary :: RecipeRunSummary, events :: [SequencedRunEvent], next :: Maybe Natural
  , more :: Bool, incompleteTail :: Bool
  } deriving (Eq, Show)
terminalStatus :: RunEventBody -> Maybe RunStatus
terminalStatus (FlowObserved _) = Nothing
terminalStatus (RunCompleted draft) = Just (Completed draft)
terminalStatus (RunFailed _) = Just Failed
terminalStatus RunCancelled = Just Cancelled
terminalStatus (RunSuspended count) = Just (Suspended count)
terminalStatus RunReturned = Just Returned
