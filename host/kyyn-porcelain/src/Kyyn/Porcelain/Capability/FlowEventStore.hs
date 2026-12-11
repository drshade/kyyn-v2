{-# LANGUAGE DataKinds, TypeFamilies #-}
module Kyyn.Porcelain.Capability.FlowEventStore
  ( FlowEventStore(..), readEventInstance, readEventBundle
  , beginDispatch, completeDispatch, blockDispatch, beginPoll, completePoll, failPoll
  ) where

import Data.Aeson (Value)
import Data.Text (Text)
import Data.Time (UTCTime)
import Effectful (Effect, Eff, DispatchOf, Dispatch(..), (:>))
import Effectful.Dispatch.Dynamic (send)
import Kyyn.Domain.Diagnostic (Diagnostic)
import Kyyn.Domain.FlowBundleId (FlowBundleId)
import Kyyn.Domain.FlowInstance
import Kyyn.Porcelain.Capability.FlowPreparation (FlowBundle)
import Kyyn.Types.EventIdentity (EventIdentity)
import Kyyn.Types.Plugin (Seconds)

-- The flow catalog as event servicing may use it: two reads and the dispatch
-- and poll transitions. Worker and operator transitions are in FlowStore.
data FlowEventStore :: Effect where
  ReadEventInstance :: FlowInstanceId -> FlowEventStore m (Maybe FlowInstance)
  ReadEventBundle :: FlowBundleId -> FlowEventStore m (Either [Diagnostic] FlowBundle)
  -- Caller owns the adapter lock; a missing instance is a benign no-op.
  BeginDispatch :: FlowInstanceId -> Text -> FlowEventStore m (Either FlowStoreProblem Bool)
  CompleteDispatch :: FlowInstanceId -> Text -> Value -> FlowEventStore m (Either FlowStoreProblem ())
  BlockDispatch :: FlowInstanceId -> Text -> [Diagnostic] -> FlowEventStore m (Either FlowStoreProblem ())
  BeginPoll :: FlowInstanceId -> Text -> UTCTime -> Seconds -> FlowEventStore m (Either FlowStoreProblem Bool)
  CompletePoll :: FlowInstanceId -> Text -> [(EventIdentity,Value)] -> Value -> FlowEventStore m (Either FlowStoreProblem Bool)
  FailPoll :: FlowInstanceId -> Text -> [Diagnostic] -> FlowEventStore m (Either FlowStoreProblem ())
type instance DispatchOf FlowEventStore = Dynamic

readEventInstance :: FlowEventStore :> es => FlowInstanceId -> Eff es (Maybe FlowInstance)
readEventInstance = send . ReadEventInstance
readEventBundle :: FlowEventStore :> es => FlowBundleId -> Eff es (Either [Diagnostic] FlowBundle)
readEventBundle = send . ReadEventBundle

beginDispatch :: FlowEventStore :> es => FlowInstanceId -> Text -> Eff es (Either FlowStoreProblem Bool)
beginDispatch identity = send . BeginDispatch identity
completeDispatch :: FlowEventStore :> es => FlowInstanceId -> Text -> Value -> Eff es (Either FlowStoreProblem ())
completeDispatch identity wait = send . CompleteDispatch identity wait
blockDispatch :: FlowEventStore :> es => FlowInstanceId -> Text -> [Diagnostic] -> Eff es (Either FlowStoreProblem ())
blockDispatch identity wait = send . BlockDispatch identity wait

beginPoll :: FlowEventStore :> es => FlowInstanceId -> Text -> UTCTime -> Seconds -> Eff es (Either FlowStoreProblem Bool)
beginPoll identity key now = send . BeginPoll identity key now
completePoll :: FlowEventStore :> es => FlowInstanceId -> Text -> [(EventIdentity,Value)] -> Value -> Eff es (Either FlowStoreProblem Bool)
completePoll identity key arrivals = send . CompletePoll identity key arrivals
failPoll :: FlowEventStore :> es => FlowInstanceId -> Text -> [Diagnostic] -> Eff es (Either FlowStoreProblem ())
failPoll identity key = send . FailPoll identity key
