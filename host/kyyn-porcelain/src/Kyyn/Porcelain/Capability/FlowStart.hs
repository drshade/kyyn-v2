{-# LANGUAGE DataKinds, GADTs, TypeFamilies, OverloadedStrings #-}
module Kyyn.Porcelain.Capability.FlowStart (FlowStart(..), startFlowAt, flowProblem) where

import Kyyn.Types.Caller (Caller)
import Data.Text (Text)
import qualified Data.Text as Text
import Effectful (Effect, Eff, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.FlowInstance (FlowInstance, FlowStoreProblem(..))
import Kyyn.Domain.Git (GitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase)
import Kyyn.Domain.Recipe (RecipeId)

data FlowStart :: Effect where
  StartFlowAt :: Caller -> KnowledgeBase -> GitRevision -> RecipeId -> Maybe Text -> Maybe Text
    -> FlowStart m (Either [Diagnostic] FlowInstance)
type instance DispatchOf FlowStart = Dynamic

startFlowAt :: FlowStart :> es => Caller -> KnowledgeBase -> GitRevision -> RecipeId -> Maybe Text -> Maybe Text
  -> Eff es (Either [Diagnostic] FlowInstance)
startFlowAt caller kb revision recipe key = send . StartFlowAt caller kb revision recipe key

flowProblem :: FlowStoreProblem -> Diagnostic
flowProblem problem = errorDiagnostic "flow.operation" $ case problem of
  MissingInstance -> "The flow instance does not exist or has been cleared"
  AlreadyFinished -> "The flow instance has already finished"
  CancelledAncestor -> "An ancestor has cancelled this flow's subtree"
  StartConflict -> "This caller key already names a different start request"
  NotHosted -> "This instance is owned by an external harness"
  ExecutionBlocked -> "This flow is blocked; inspect its diagnostics and explicitly retry after resolving them"
  InvalidTransition message -> Text.unpack message
