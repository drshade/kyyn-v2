{-# LANGUAGE OverloadedRecordDot, OverloadedStrings #-}
module Kyyn.Domain.FlowDispatch
  ( serviceable, eventDue, startedNeedsConfirmation, uncertainDispatch
  , beginDispatch, completeDispatch, blockDispatch ) where

import Data.Aeson (Value)
import Data.Text (Text)
import Data.List (find)
import Data.Time (UTCTime)
import Kyyn.Domain.Diagnostic (Diagnostic, errorDiagnostic)
import Kyyn.Domain.FlowInstance
import Kyyn.Domain.FlowPolling (pollDue)
import Kyyn.Types.Plugin (RepeatSafety(..))

-- Event waits are serviced only for an unfinished instance that is not
-- waiting for an explicit retry.
serviceable :: FlowInstance -> Bool
serviceable current = not current.retryRequired && case current.status of Finished{} -> False; _ -> True

-- An open event wait with no recorded dispatch problem that has a dispatch to
-- send or a poll that is due.
eventDue :: UTCTime -> FlowWait -> Bool
eventDue now wait = wait.waitStatus == Open && case wait.adapter of
  Just state -> null state.dispatchProblems && (state.dispatch `elem` [Pending,Started] || pollDue now wait)
  _ -> False

-- A dispatch that already started may have reached the provider. It is sent
-- again without confirmation only when the event declares repeats safe.
startedNeedsConfirmation :: RepeatSafety -> FlowWait -> Bool
startedNeedsConfirmation safety wait = safety == RequireExplicitRetry && case wait.adapter of
  Just state -> state.dispatch == Started
  _ -> False

uncertainDispatch :: RepeatSafety -> [Diagnostic]
uncertainDispatch safety = [errorDiagnostic "flow.dispatch-uncertain"
  "The provider may already have received this request. flow retry sends it again; confirm that repeating it is appropriate."
  | safety == RequireExplicitRetry]

-- Caller owns the adapter lock. Readiness is rechecked under the catalog lock;
-- manual fulfilment and cancellation can race with an external invocation.
beginDispatch :: Text -> FlowInstance -> Either FlowStoreProblem (Bool,FlowInstance)
beginDispatch key current
  | not (serviceable current) = Right (False,current)
  | otherwise = case find ((== key) . (.waitId)) current.waits of
      Just wait | wait.waitStatus == Open, Just state <- wait.adapter,
        null state.dispatchProblems, state.dispatch `elem` [Pending,Started] -> do
          next <- change key (\adapter -> Right adapter {dispatch = Started}) current
          Right (True,next)
      _ -> Right (False,current)

-- A successful result belongs to the call even if the wait closed meanwhile.
completeDispatch :: Text -> Value -> FlowInstance -> Either FlowStoreProblem FlowInstance
completeDispatch key value = change key $ \state -> case state.dispatch of
  Started -> Right state {dispatch = DispatchCompleted,cursor = Just value,dispatchProblems = []}
  _ -> Left (InvalidTransition "Dispatch completion requires a started call")

blockDispatch :: Text -> [Diagnostic] -> FlowInstance -> Either FlowStoreProblem FlowInstance
blockDispatch key problems = change key (\state -> Right state {dispatchProblems = problems})

change :: Text -> (EventAdapter -> Either FlowStoreProblem EventAdapter) -> FlowInstance
  -> Either FlowStoreProblem FlowInstance
change key update current = case find ((== key) . (.waitId)) current.waits of
  Just wait | Just state <- wait.adapter -> do
    changed <- update state
    pure current { waits = [if old.waitId == key then old {adapter = Just changed} else old | old <- current.waits] }
  _ -> Left (InvalidTransition "Missing event wait")
