{-# LANGUAGE GADTs #-}
module Kyyn.Porcelain.Interpreter.FlowStart (runFlowStart) where

import Control.Monad.Trans.Except (ExceptT(..), runExceptT, throwE)
import qualified Data.Text as Text
import Effectful (Eff, (:>))
import Effectful.Dispatch.Dynamic (interpret)
import Kyyn.Domain.Diagnostic (errorDiagnostic)
import Kyyn.Domain.Git (TreePath(..))
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Plumbing.Capability.Git (Git, readTreeAt)
import Kyyn.Porcelain.Capability.RootStore (RootStore, rootLocation, readRootRecipes)
import Kyyn.Porcelain.Capability.FlowPreparation (FlowPreparation, prepareInteractiveFlow)
import Kyyn.Porcelain.Capability.FlowStore (FlowOrigin(..), FlowStore, startPreparedInstance, startNewPreparedInstance)
import Kyyn.Porcelain.Capability.FlowStart

runFlowStart :: (Git :> es, RootStore :> es, FlowPreparation :> es, FlowStore :> es)
  => Eff (FlowStart : es) a -> Eff es a
runFlowStart = interpret $ \_ (StartFlowAt caller kb revision recipe key input) -> start caller kb revision recipe key input
  where
    start caller kb@(KnowledgeBase repository _) revision recipe key input = runExceptT $ do
      if maybe False (Text.null . Text.strip) key then throwE [errorDiagnostic "flow.key" "Supply a nonempty caller key"] else pure ()
      location <- either (throwE . pure . errorDiagnostic "kb.path") pure (rootLocation kb)
      source <- ExceptT (readTreeAt repository revision (Subtree location))
      recipes <- ExceptT (readRootRecipes source)
      prepared <- ExceptT (prepareInteractiveFlow revision source recipes recipe input)
      ExceptT (either (Left . pure . flowProblem) Right <$> maybe (startNewPreparedInstance (Initiated caller)) (startPreparedInstance (Initiated caller)) key prepared)
    
