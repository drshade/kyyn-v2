-- Native catalog lifecycle: restart, parent/child independence, subtree races,
-- immutable start/reply identities, authoritative frontiers and ingress while a
-- guest journal lock is held. Poll scheduling, ingress atomicity and nullable
-- cursors are checked without guest builds, sleeps or provider services.
{-# LANGUAGE DataKinds, GADTs, TypeApplications, OverloadedStrings, OverloadedRecordDot #-}
module Main (main) where

import Kyyn.Types.Caller (Caller(Anonymous,Operator))
import Kyyn.Types.EventIdentity (EventIdentity(..))
import Kyyn.Types.KnowledgeBase (EventReference(..))
import Control.Concurrent.Async (concurrently, withAsync)
import qualified Control.Concurrent.Async as Async
import Control.Concurrent.MVar
import Control.Monad (when, void, unless, replicateM_, forM_)
import qualified Data.ByteString as Bytes
import qualified Effectful.State.Static.Local as State
import Effectful.Dispatch.Dynamic (interpret, localLiftUnlift)
import Data.Aeson (Value(..), object, (.=), encode, eitherDecodeStrict')
import qualified Data.ByteString.Lazy as Lazy
import Data.Time (UTCTime, addUTCTime)
import Kyyn.Types.Plugin (Seconds(..))
import qualified Kyyn.Domain.FlowPolling as Polling
import Kyyn.Porcelain.Protocol.PluginEvent (parseEventBatch)
import Data.Aeson.Types (parseEither)
import qualified Kyyn.Domain.FlowLifecycle as Lifecycle
import qualified Kyyn.Domain.FlowDispatch as Dispatch
import Kyyn.Porcelain.Protocol.FlowCatalog (catalogValue, parseCatalog)
import qualified Data.Text as Text
import Effectful (Eff, IOE, runEff, liftIO, (:>), UnliftStrategy(..))
import System.IO.Temp (withSystemTempDirectory)
import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)
import System.Timeout (timeout)
import Kyyn.Domain.CompiledProgram (CompiledProgram(..), BuildIdentity(..))
import Kyyn.Domain.CompiledEntry (compiledEntries)
import Kyyn.Domain.Contract (checkContract)
import Kyyn.Domain.Guest (checkGuest)
import Kyyn.Domain.FlowClosure (FlowDeclaration(..))
import Kyyn.Domain.FlowBundleId (identifyBundle)
import Kyyn.Types.KnowledgeBase (RecipeId(..), FlowEntryRef(..), InteractionBindings(..), ChildReference(..))
import Kyyn.Types.Contract (Description(UnitDescription))
import Kyyn.Types.SchemaMetadata (SchemaMetadata(..))
import qualified Kyyn.Types.Guest as G
import Kyyn.Porcelain.Capability.FlowPreparation
import Kyyn.Domain.Diagnostic (errorDiagnostic)
import Kyyn.Domain.FlowInstance
import Kyyn.Domain.Git (Repository(..), TreePath(..), gitRevision)
import Kyyn.Domain.KnowledgeBase (KnowledgeBase(..))
import Kyyn.Domain.Path (DirectoryScope, directoryScope, relativePath)
import Kyyn.Plumbing.Capability.DocumentPersistence (DocumentPersistence(..), DocumentAccess(..), DocumentStamp(..))
import Kyyn.Plumbing.Capability.FileSystem (FileSystem, entryExists)
import Kyyn.Plumbing.Capability.Failure (Failure)
import Kyyn.Plumbing.Interpreter.DocumentPersistence (runDocumentPersistenceIO)
import Kyyn.Plumbing.Interpreter.FileSystem (runFileSystemIO)
import Kyyn.Plumbing.Interpreter.Failure (runFailure)
import Kyyn.Porcelain.Capability.FlowStore
import Kyyn.Porcelain.Capability.FlowEventStore (completePoll)
import Kyyn.Porcelain.Capability.FlowJournal (FlowJournalIdentity(FlowJournalIdentity), saveCompletion)
import Kyyn.Porcelain.Interpreter.FlowStore (runFlowStore, runFlowEventStore)
import Kyyn.Porcelain.Interpreter.FlowLocks (tryFlowAdapterLock)
import Kyyn.Porcelain.Interpreter.FlowJournal (runFlowJournal)

type Host = '[DocumentPersistence,FileSystem,Failure,IOE]
execute :: DirectoryScope -> Eff Host a -> IO a
execute scope action = runEff (runFailure (runFileSystemIO scope (runDocumentPersistenceIO action))) >>= right
store :: DirectoryScope -> Eff (FlowStore : Host) a -> IO a
store scope = execute scope . runFlowStore (KnowledgeBase (Repository scope) WholeTree)

main :: IO ()
main = withSystemTempDirectory "kyyn-flow-store" $ \directory -> do
  scope <- right (directoryScope directory)
  let launch = FlowLaunch Anonymous "revision" (object []) (Hosted (identifyBundle "fixture") (RecipeId "fixture"))
      start parent key = store scope (startPreparedInstance (maybe (Initiated Operator) ChildOf parent) key preparedFixture) >>= right
      update :: Eff (FlowStore : Host) (Either FlowStoreProblem a) -> IO a
      update op = store scope op >>= right
      readFlow identity = store scope (readInstance identity) >>= maybe (fail "Missing instance") pure
      wait identity = do
        _ <- update (beginAttempt identity)
        update (reportFrontier identity [("one",String "question",ReplyWait),("two",String "other",ReplyWait)])
  parent <- start Nothing "parent"
  child <- start (Just parent.instanceId) "child-occurrence"
  replay <- start (Just parent.instanceId) "child-occurrence"
  assert (replay.instanceId == child.instanceId) "Child start was not idempotent"
  assert (child.launch.caller == Operator) "Child lost its parent caller"
  conflict <- store scope (startPreparedInstance (Initiated Anonymous) "parent" preparedFixture)
  assert (conflict == Left StartConflict) "Different caller reused a keyed launch"
  raw <- store scope (startInstance Nothing "raw-hosted" launch)
  assert (case raw of Left InvalidTransition{} -> True; _ -> False) "Raw hosted start bypassed prepared authority"
  changed <- store scope (startPreparedInstance (ChildOf parent.instanceId) "child-occurrence" (PreparedFlow preparedFixture.selected Null preparedFixture.bundle))
  assert (changed == Left StartConflict) "Changed child execution was silently reused"
  _ <- update (finishInstance parent.instanceId (Completed Null))
  terminalFrontier <- store scope (reportFrontier parent.instanceId [("late",String "late",ReplyWait)])
  assert (terminalFrontier == Left AlreadyFinished) "Frontier after cancellation/completion was not terminal"
  activeChild <- readFlow child.instanceId
  assert (activeChild.status == Runnable) "Parent completion stopped child"
  _ <- wait child.instanceId
  queued <- update (queueDelivery child.instanceId "manual-1" "one" (ReceivedFrom (ManualReply "cli")) (Number 7))
  assert (queued.outcome == Nothing) "Ingress fulfilled a reply"
  before <- readFlow child.instanceId
  assert (before.status == Waiting) "Receipt woke a waiting flow before validation"
  _ <- update (resolveDelivery child.instanceId "manual-1" Accepted)
  after <- readFlow child.instanceId
  assert (after.status == Runnable && length [() | w <- after.waits, w.waitStatus == Open] == 1) "Partial reply did not wake independently"
  _ <- update (beginAttempt child.instanceId)
  _ <- update (reportFrontier child.instanceId [("two",String "other",ReplyWait)])
  _ <- update (queueDelivery child.instanceId "duplicate" "one" (ReceivedFrom (ManualReply "cli")) (Number 7))
  duplicate <- update (resolveDelivery child.instanceId "duplicate" Accepted)
  assert (duplicate.status == Waiting && any ((== Just Duplicate) . (.outcome)) duplicate.deliveries)
    "Duplicate reply woke an already waiting instance"
  _ <- update (queueDelivery child.instanceId "new-origin" "one" (ReceivedFrom (ProviderReply (EventReference "fixture" "Updates" "updates" "question") (EventIdentity "another-event"))) (Number 7))
  newOrigin <- update (resolveDelivery child.instanceId "new-origin" Accepted)
  assert (newOrigin.status == Waiting && length [() | d <- newOrigin.deliveries, d.outcome == Just Duplicate] == 2)
    "Same reply from another origin remained unresolved"
  assert (any ((== Answered (ReceivedFrom (ManualReply "cli")) (Number 7)) . (.waitStatus)) newOrigin.waits)
    "Duplicate changed original reply origin"
  _ <- update (queueDelivery child.instanceId "conflict" "one" (ReceivedFrom (ManualReply "cli")) (Number 8))
  _ <- update (resolveDelivery child.instanceId "conflict" Conflicting)
  _ <- update (cancelInstance parent.instanceId FlowAndDescendants)
  preserved <- readFlow parent.instanceId
  cancelled <- readFlow child.instanceId
  assert (preserved.status == Finished (Completed Null)) "Subtree cancellation overwrote completed parent"
  assert (cancelled.status == Finished Cancelled) "Subtree cancellation missed active child"
  late <- update (queueDelivery child.instanceId "late" "two" (ReceivedFrom (ManualReply "mcp")) Null)
  assert (late.outcome == Just ClosedWait) "Late reply could reopen cancelled child"

  controller <- start Nothing "controller"
  controlled <- start (Just controller.instanceId) "controlled"
  grandchild <- start (Just controlled.instanceId) "grandchild"
  sibling <- start (Just controller.instanceId) "sibling"
  unrelated <- start Nothing "unrelated"
  visible <- update (readDescendant controller.instanceId grandchild.instanceId)
  assert (visible.instanceId == grandchild.instanceId) "Grandchild was not visible to its ancestor"
  forM_ [controlled.instanceId,controller.instanceId,sibling.instanceId,unrelated.instanceId] $ \target -> do
    deniedRead <- store scope (readDescendant controlled.instanceId target)
    deniedCancel <- store scope (cancelDescendant controlled.instanceId target FlowAndDescendants)
    assert (case (deniedRead,deniedCancel) of (Left InvalidTransition{},Left InvalidTransition{}) -> True; _ -> False)
      "Self, ancestor, sibling or unrelated root escaped child authority"
  _ <- update (cancelDescendant controller.instanceId controlled.instanceId ThisFlow)
  stillActive <- readFlow grandchild.instanceId
  assert (stillActive.status == Runnable) "ThisFlow cancellation stopped a grandchild"
  _ <- update (cancelDescendant controller.instanceId controlled.instanceId FlowAndDescendants)
  stoppedGrandchild <- readFlow grandchild.instanceId
  assert (stoppedGrandchild.status == Finished Cancelled) "Subtree cancellation missed a grandchild below a terminal child"
  prematureClear <- store scope (clearInstances [grandchild.instanceId])
  assert (case prematureClear of Left InvalidTransition{} -> True; _ -> False) "Clear removed a child below an unfinished ancestor"
  _ <- update (finishInstance controller.instanceId (Completed Null))
  _ <- update (clearInstances [grandchild.instanceId])
  clearedRead <- store scope (readDescendant controller.instanceId grandchild.instanceId)
  clearedCancel <- store scope (cancelDescendant controller.instanceId grandchild.instanceId ThisFlow)
  assert (clearedRead == Left MissingInstance && clearedCancel == Left MissingInstance)
    "Cleared child was conflated with an unrelated present instance"

  forM_ [Cancelled,Completed Null] $ \outcome -> do
    allItems <- store scope listInstances
    retired <- start Nothing ("retired-" <> Text.pack (show (length allItems)))
    surviving <- start (Just retired.instanceId) "surviving"
    _ <- update (beginAttempt retired.instanceId)
    _ <- update (finishInstance retired.instanceId outcome)
    refused <- store scope (cancelDescendant retired.instanceId surviving.instanceId ThisFlow)
    assert (refused == Left AlreadyFinished) "Terminal caller retained mutation authority"
    snapshot <- update (readDescendant retired.instanceId surviving.instanceId)
    assert (snapshot.status == Runnable) "Terminal caller cancellation changed its child"

  -- Both event orderings enqueue in the same publication as the frontier or
  -- outcome. Clearing the child cannot discard its already-copied outcome.
  forM_ [False,True] $ \finishedFirst -> do
    allItems <- store scope listInstances
    waiter <- start Nothing ("waiter-" <> Text.pack (show (length allItems)))
    childTarget <- start (Just waiter.instanceId) "awaited"
    let complete = update (finishInstance childTarget.instanceId (Completed (object [])))
    when finishedFirst (void complete)
    _ <- update (beginAttempt waiter.instanceId)
    _ <- update (reportFrontier waiter.instanceId [("child-wait",String "child descriptor",ChildWait childTarget.instanceId UnitDescription)])
    forM_ [ReceivedFrom (ManualReply "cli"),ReceivedFrom (ProviderReply (EventReference "fixture" "Updates" "updates" "question") (EventIdentity "event"))] $ \origin -> do
      refused <- store scope (queueDelivery waiter.instanceId "fake" "child-wait" origin (object []))
      assert (case refused of Left InvalidTransition{} -> True; _ -> False) "Child wait accepted a fabricated outcome"
    forM_ ["internal-child-child-wait","auto-collision"] $ \key -> do
      refused <- store scope (queueDelivery waiter.instanceId key "unrelated-reply" (ReceivedFrom (ManualReply "cli")) Null)
      assert (case refused of Left InvalidTransition{} -> True; _ -> False) "Caller claimed a reserved delivery identity"
    unless finishedFirst (void complete)
    ready <- readFlow waiter.instanceId
    assert (length ready.deliveries == 1 && all ((== ChildCompletion childTarget.instanceId) . (.origin)) ready.deliveries)
      "Child completion did not atomically enqueue exactly one outcome"
    _ <- complete
    repeated <- readFlow waiter.instanceId
    assert (repeated.deliveries == ready.deliveries) "Repeated finish changed the outcome delivery"
    refusedClear <- store scope (clearInstances [childTarget.instanceId])
    assert (case refusedClear of Left InvalidTransition{} -> True; _ -> False) "Clear removed a child before its parent finished"
    _ <- update (resolveDelivery waiter.instanceId "internal-child-child-wait" Accepted)
    resumed <- readFlow waiter.instanceId
    assert (resumed.status == Runnable) "Copied child outcome did not resume its parent"
    _ <- update (finishInstance waiter.instanceId (Completed (object [])))
    _ <- update (clearInstances [childTarget.instanceId])
    pure ()
  cancellationWaiter <- start Nothing "cancellation-waiter"
  cancellationChild <- start (Just cancellationWaiter.instanceId) "cancellation-child"
  _ <- update (beginAttempt cancellationWaiter.instanceId)
  _ <- update (reportFrontier cancellationWaiter.instanceId [("cancel-wait",String "child descriptor",ChildWait cancellationChild.instanceId UnitDescription)])
  _ <- update (cancelInstance cancellationChild.instanceId FlowAndDescendants)
  notified <- readFlow cancellationWaiter.instanceId
  assert (length notified.deliveries == 1) "Cancellation did not notify the waiting parent"

  forM_ [False,True] $ \cancelledFirst -> do
    allItems <- store scope listInstances
    rootWaiter <- start Nothing ("grandparent-waiter-" <> Text.pack (show (length allItems)))
    branch <- start (Just rootWaiter.instanceId) "branch"
    descendant <- start (Just branch.instanceId) "descendant"
    when cancelledFirst (void (update (cancelInstance branch.instanceId FlowAndDescendants)))
    _ <- update (beginAttempt rootWaiter.instanceId)
    _ <- update (reportFrontier rootWaiter.instanceId [("descendant-wait",String "child",ChildWait descendant.instanceId UnitDescription)])
    _ <- update (cancelInstance branch.instanceId FlowAndDescendants)
    delivered <- readFlow rootWaiter.instanceId
    assert (length delivered.deliveries == 1) "Subtree cancellation lost or duplicated the descendant outcome"
    _ <- update (cancelInstance branch.instanceId FlowAndDescendants)
    repeated <- readFlow rootWaiter.instanceId
    assert (repeated.deliveries == delivered.deliveries) "Repeated subtree cancellation changed a pending outcome"
  joiner <- start Nothing "two-child-join"
  firstChild <- start (Just joiner.instanceId) "first"
  secondChild <- start (Just joiner.instanceId) "second"
  _ <- update (beginAttempt joiner.instanceId)
  _ <- update (reportFrontier joiner.instanceId [("reply",String "reply",ReplyWait)])
  _ <- update (queueDelivery joiner.instanceId "first" "reply" (ReceivedFrom (ManualReply "cli")) Null)
  _ <- update (resolveDelivery joiner.instanceId "first" Accepted)
  _ <- update (beginAttempt joiner.instanceId)
  _ <- update (reportFrontier joiner.instanceId
    [("first",String "first",ChildWait firstChild.instanceId UnitDescription),("second",String "second",ChildWait secondChild.instanceId UnitDescription)])
  _ <- update (finishInstance firstChild.instanceId (Failed [errorDiagnostic "fixture" "Child refused"]))
  _ <- update (resolveDelivery joiner.instanceId "internal-child-first" Accepted)
  partiallyReady <- readFlow joiner.instanceId
  assert (partiallyReady.status == Runnable && length [w | w <- partiallyReady.waits, w.waitStatus == Open] == 1)
    "Failed child closed its sibling wait or did not wake its parent"
  _ <- update (beginAttempt joiner.instanceId)
  _ <- update (reportFrontier joiner.instanceId [("second",String "second",ChildWait secondChild.instanceId UnitDescription)])
  _ <- update (finishInstance secondChild.instanceId (Completed (object [])))
  _ <- update (resolveDelivery joiner.instanceId "internal-child-second" Accepted)
  joined <- readFlow joiner.instanceId
  assert (joined.status == Runnable && all ((/= Open) . (.waitStatus)) joined.waits) "Second child outcome did not wake the join"

  -- Ingress must complete even while a long attempt holds the same instance's journal.
  separate <- start Nothing "separate"
  _ <- wait separate.instanceId
  entered <- newEmptyMVar
  release <- newEmptyMVar
  let kb = KnowledgeBase (Repository scope) WholeTree
      identity = FlowJournalIdentity (flowInstanceIdText separate.instanceId) "revision" Null
  withAsync (execute scope (runFlowJournal kb identity (liftIO (putMVar entered () >> takeMVar release)))) $ \_ -> do
    takeMVar entered
    received <- timeout 2000000 (update (queueDelivery separate.instanceId "while-running" "one" (ReceivedFrom (ManualReply "cli")) Null))
    putMVar release ()
    assert (maybe False ((== Nothing) . (.outcome)) received) "Ingress blocked on attempt writer lock"
  _ <- update (cancelInstance separate.instanceId ThisFlow)
  resolved <- update (resolveDelivery separate.instanceId "while-running" Accepted)
  assert (resolved.status == Finished Cancelled && all ((== Just ClosedWait) . (.outcome)) resolved.deliveries)
    "Cancellation racing with fulfilment revived instance"

  withdrawal <- start Nothing "withdrawal"
  _ <- wait withdrawal.instanceId
  _ <- update (queueDelivery withdrawal.instanceId "not-yet-validated" "two" (ReceivedFrom (ManualReply "cli")) Null)
  _ <- update (beginAttempt withdrawal.instanceId)
  withdrawn <- update (reportFrontier withdrawal.instanceId [("one",String "question",ReplyWait)])
  assert (length [() | w <- withdrawn.waits, w.waitStatus == Closed] == 1) "Absent wait remained open"
  lateValidation <- update (resolveDelivery withdrawal.instanceId "not-yet-validated" Accepted)
  assert (lateValidation.status == Waiting && all ((== Just ClosedWait) . (.outcome)) lateValidation.deliveries)
    "A withdrawn wait was revived by queued input"
  _ <- update (beginAttempt withdrawal.instanceId)
  interrupted <- readFlow withdrawal.instanceId
  assert (length [() | w <- interrupted.waits, w.waitStatus == Open] == 1) "Unfinished attempt withdrew prior waits"
  failed <- update (finishInstance withdrawal.instanceId (Failed [errorDiagnostic "test.failure" "Fixture failure"]))
  assert (null [() | w <- failed.waits, w.waitStatus == Open]) "Terminal failure retained open waits"

  blocked <- start Nothing "blocked"
  _ <- wait blocked.instanceId
  blockedWait <- update (blockInstance blocked.instanceId [errorDiagnostic "flow.execution-mismatch" "Pinned execution unavailable"])
  assert (blockedWait.status == Waiting) "Blocking changed execution status"
  refused <- store scope (beginAttempt blocked.instanceId)
  assert (refused == Left ExecutionBlocked) "Blocked instance executed"
  _ <- update (cancelInstance blocked.instanceId ThisFlow)
  external <- store scope (startInstance Nothing "external" (FlowLaunch Anonymous "revision" Null External)) >>= right
  rejected <- store scope (beginAttempt external.instanceId)
  assert (rejected == Left NotHosted) "Worker dispatched an external instance"
  -- Both serializations of child publication versus cancellation are valid.
  replicateM_ 12 $ do
    allItems <- store scope listInstances
    racer <- start (Just unrelated.instanceId) ("race-" <> Text.pack (show (length allItems)))
    (created,_) <- concurrently
      (store scope (startPreparedInstance (ChildOf racer.instanceId) "racing-child" preparedFixture))
      (update (cancelDescendant unrelated.instanceId racer.instanceId FlowAndDescendants))
    case created of
      Left CancelledAncestor -> pure ()
      Right item -> readFlow item.instanceId >>= \actual -> assert (actual.status == Finished Cancelled) "Racing child escaped cancellation"
      other -> fail ("Unexpected race result: " ++ show other)
  -- Clearing preserves every ancestor of an unfinished descendant.
  ancestor <- start Nothing "clear-ancestor"
  middle <- start (Just ancestor.instanceId) "clear-middle"
  leaf <- start (Just middle.instanceId) "clear-leaf"
  _ <- update (finishInstance ancestor.instanceId (Completed Null))
  _ <- update (finishInstance middle.instanceId (Completed Null))
  unfinished <- store scope (clearInstances [ancestor.instanceId,middle.instanceId])
  assert (case unfinished of Left InvalidTransition{} -> True; _ -> False) "Cleared ancestor of unfinished grandchild"
  _ <- update (beginAttempt leaf.instanceId)
  runningClear <- store scope (clearInstances [leaf.instanceId])
  assert (case runningClear of Left InvalidTransition{} -> True; _ -> False) "Cleared running/interrupted instance"
  _ <- update (finishInstance leaf.instanceId (Completed Null))
  _ <- update (clearInstances [middle.instanceId,leaf.instanceId])
  retainedParent <- readFlow ancestor.instanceId
  assert (retainedParent.status == Finished (Completed Null)) "Clearing finished children removed their retained parent"
  _ <- update (clearInstances [ancestor.instanceId])

  -- Cancellation is durable before its journal writer exits. Clear must
  -- refuse without deleting either the catalog entry or the locked journal.
  orphan <- start Nothing "clear-active-writer"
  _ <- update (beginAttempt orphan.instanceId)
  journalEntered <- newEmptyMVar
  journalRelease <- newEmptyMVar
  let orphanIdentity = FlowJournalIdentity (flowInstanceIdText orphan.instanceId) "revision" Null
      journalPath = either error id (relativePath (".kyyn/flows/journals/" ++ Text.unpack (flowInstanceIdText orphan.instanceId)))
  withAsync (execute scope (runFlowJournal kb orphanIdentity (liftIO (putMVar journalEntered () >> takeMVar journalRelease)))) $ \writer -> do
    takeMVar journalEntered
    _ <- update (cancelInstance orphan.instanceId ThisFlow)
    writerRefusal <- timeout 2000000 (store scope (clearInstances [orphan.instanceId]))
    assert (case writerRefusal of Just (Left InvalidTransition{}) -> True; _ -> False) "Clear did not promptly refuse an active cancelled writer"
    retained <- readFlow orphan.instanceId
    assert (retained.status == Finished Cancelled) "Refused clear changed the cancelled instance"
    exists <- execute scope (entryExists scope journalPath)
    assert exists "Refused clear deleted the locked journal"
    putMVar journalRelease ()
    Async.wait writer
  _ <- update (clearInstances [orphan.instanceId])
  swept <- execute scope (entryExists scope journalPath)
  assert (not swept) "Clear retained the released journal"

  -- A nullable cursor is still a present cursor. Exercise the persisted codec,
  -- and preserve unreported Started when retrying an unrelated attempt block.
  let eventReference = EventReference "plugin" "connector" "instance" "event"
      pendingEvent = orphan { status = Waiting, retryRequired = False, blocked = [],
        waits = [FlowWait "event" Null (EventWait eventReference) Open
          (Just (EventAdapter Pending Nothing [] initialPollState))] }
      eventState item = case item.waits of
        [event] -> maybe (error "Missing event adapter") id event.adapter
        _ -> error "Missing event wait"
  (didStart, startedEvent) <- right (Dispatch.beginDispatch "event" pendingEvent)
  assert didStart "Pending event did not start"
  completedEvent <- right (Dispatch.completeDispatch "event" Null startedEvent)
  decoded <- right (parseEither parseCatalog (catalogValue [completedEvent]))
  assert (decoded == [completedEvent] && (eventState completedEvent).cursor == Just Null)
    "JSON null cursor lost presence in catalog round-trip"
  retryUnreported <- right (Lifecycle.retry startedEvent {retryRequired = True})
  assert ((eventState retryUnreported).dispatch == Started)
    "Retry of unrelated attempt block reset an unreported dispatch"
  dispatchBlocked <- right (Dispatch.blockDispatch "event" [errorDiagnostic "fixture" "dispatch failed"] startedEvent)
  retryReported <- right (Lifecycle.retry dispatchBlocked)
  assert ((eventState retryReported).dispatch == Pending && null (eventState retryReported).dispatchProblems)
    "Dispatch-only block did not permit retry"
  completedAgain <- right (Dispatch.beginDispatch "event" completedEvent)
  assert (not (fst completedAgain)) "Completed dispatch was eligible for repetition"
  attemptBlocked <- right (Dispatch.beginDispatch "event" pendingEvent {retryRequired = True})
  assert (not (fst attemptBlocked)) "Attempt-blocked flow began dispatch"
  cancelledResult <- right (Dispatch.completeDispatch "event" Null startedEvent {status = Finished Cancelled})
  assert ((eventState cancelledResult).cursor == Just Null && cancelledResult.status == Finished Cancelled)
    "Cancellation discarded an in-flight dispatch result"

  let pollTime = read "2026-11-24 12:00:00 UTC" :: UTCTime
      pollOnlyEvent = pendingEvent {waits = [FlowWait "event" Null (EventWait eventReference) Open
        (Just (EventAdapter NotRequired Nothing [] initialPollState))]}
  (pollStarted,pollingEvent) <- right (Polling.beginPoll pollTime (Seconds 2) "event" pollOnlyEvent)
  assert pollStarted "NotRequired event was not pollable"
  [reloadedPoll] <- right (parseEither parseCatalog (catalogValue [pollingEvent]))
  early <- right (Polling.beginPoll (addUTCTime 1 pollTime) (Seconds 2) "event" reloadedPoll)
  assert (not (fst early)) "Restart polled before persisted next-attempt time"
  (_,receivedPoll) <- right (Polling.completePoll "event" [(EventIdentity "one",Null)] Null reloadedPoll)
  [reloadedCursor] <- right (parseEither parseCatalog (catalogValue [receivedPoll]))
  assert ((eventState reloadedCursor).cursor == Just Null && length reloadedCursor.deliveries == 1)
    "NotRequired cursor/arrivals did not round-trip together"
  forM_ [pendingEvent,startedEvent,completedEvent {retryRequired = True},completedEvent {status = Finished Cancelled},dispatchBlocked] $ \unpollable -> do
    denied <- right (Polling.beginPoll pollTime (Seconds 2) "event" unpollable)
    assert (not (fst denied)) "Unready or blocked instance polled"
  atomicResult <- runEff . runFailure . runFileSystemIO scope
    . State.runState @CollisionRecord (Just (Lazy.toStrict (encode (catalogValue [pollingEvent]))),0)
    . recordingDocuments . runFlowEventStore kb $
      completePoll pollingEvent.instanceId "event" [(EventIdentity "atomic",String "reply")] (String "cursor")
  (queuedAtomic,(savedAtomic,writes)) <- right atomicResult
  assert (queuedAtomic == Right True && writes == 1) "Poll arrivals and cursor required more than one catalog write"
  atomicBytes <- maybe (fail "Missing committed catalog") pure savedAtomic
  atomicJson <- right (eitherDecodeStrict' atomicBytes)
  [atomicInstance] <- right (parseEither parseCatalog atomicJson)
  assert (length atomicInstance.deliveries == 1 && (eventState atomicInstance).cursor == Just (String "cursor"))
    "Atomic poll commit lost arrivals or cursor"
  let goodBatch = object ["arrivals" .= [object ["identity" .= ("one" :: Text.Text),"value" .= Null]],"cursor" .= Null]
      badBatches = [object ["arrivals" .= ([] :: [Value]),"cursor" .= Null,"extra" .= Null],
        object ["arrivals" .= [object ["value" .= Null]],"cursor" .= Null]]
  parsedBatch <- right (parseEither parseEventBatch goodBatch)
  assert (parsedBatch == ([(EventIdentity "one",Null)],Null)) "Poll protocol parser lost nullable payload/cursor"
  forM_ badBatches $ \batch -> assert (case parseEither parseEventBatch batch of Left _ -> True; _ -> False)
    "Malformed poll envelope was accepted"

  -- Adapter ownership also excludes retry and clear, but never cancellation.
  adapting <- start Nothing "clear-active-adapter"
  adapterEntered <- newEmptyMVar
  adapterRelease <- newEmptyMVar
  withAsync (execute scope (tryFlowAdapterLock kb adapting.instanceId (liftIO (putMVar adapterEntered () >> takeMVar adapterRelease)))) $ \adapterWorker -> do
    takeMVar adapterEntered
    retryBusy <- store scope (retryInstance adapting.instanceId)
    assert (case retryBusy of Left InvalidTransition{} -> True; _ -> False) "Retry reset an active adapter"
    _ <- update (cancelInstance adapting.instanceId ThisFlow)
    clearBusy <- timeout 2000000 (store scope (clearInstances [adapting.instanceId]))
    assert (case clearBusy of Just (Left InvalidTransition{}) -> True; _ -> False) "Clear did not promptly refuse an active adapter"
    _ <- readFlow adapting.instanceId
    putMVar adapterRelease ()
    _ <- Async.wait adapterWorker
    pure ()
  _ <- update (clearInstances [adapting.instanceId])
  let adapterPath = either error id (relativePath (".kyyn/flows/adapters/" ++ Text.unpack (flowInstanceIdText adapting.instanceId)))
  adapterDirectory <- execute scope (entryExists scope adapterPath)
  assert (not adapterDirectory) "Adapter ownership created a per-instance data directory"
  collision <- runEff . runFailure . runFileSystemIO scope . State.evalState @CollisionRecord (Nothing,0)
    . collisionDocuments . runFlowStore kb $ do
      first <- startPreparedInstance (Initiated Anonymous) "first" preparedFixture
      second <- startPreparedInstance (Initiated Anonymous) "second" preparedFixture
      pure (first,second)
  (firstResult,secondResult) <- right collision
  first <- right firstResult
  second <- right secondResult
  assert (flowInstanceIdText first.instanceId == "00000001" && flowInstanceIdText second.instanceId == "00000002")
    "Colliding generated instance identity was published"
  -- A concrete baseline for the deliberately simple whole-journal replacement.
  -- 500 synthetic 1 KiB results; no timing assertion or provider latency.
  started <- getMonotonicTimeNSec
  execute scope (runFlowJournal kb (FlowJournalIdentity "size-baseline" "revision" Null)
    (forM_ [1..500 :: Int] (\n -> saveCompletion (String (Text.pack (show n))) (String (Text.replicate 1024 "x")))))
  ended <- getMonotonicTimeNSec
  printf "500 journal completions (1 KiB results): %.3f seconds\n" (fromIntegral (ended - started) / 1e9 :: Double)
  putStrLn "Flow catalog restart, independent ingress, partial replies and cancellation races pass."

assert :: Bool -> String -> IO ()
assert valid message = unless valid (fail message)
right :: Show e => Either e a -> IO a
right = either (fail . show) pure

-- Force the allocator to return the first ID twice before supplying a new one.
-- The store must retry within its catalog transaction, not publish duplicate IDs.
type CollisionRecord = (Maybe Bytes.ByteString,Int)
collisionDocuments :: State.State CollisionRecord :> es => Eff (DocumentPersistence : es) a -> Eff es a
collisionDocuments = interpret $ \env request -> case request of
  TryLockedDocument{} -> error "Unexpected nonblocking lock in this fixture"
  WithLockedDocument _ _ action ->
    localLiftUnlift env SeqUnlift $ \liftLocal unlift ->
      unlift (interpret (\_ operation -> liftLocal (collisionDocument operation)) action)
  where
  collisionDocument :: State.State CollisionRecord :> es => DocumentAccess m a -> Eff es a
  collisionDocument operation = do
    (document,count) <- State.get @CollisionRecord
    case operation of
      ReadCurrent -> pure document
      ReplaceCurrent bytes -> State.put (Just bytes,count)
      FreshStamp -> do
        State.put (document,count + 1)
        pure (DocumentStamp (if count < 2 then "00000001" else "00000002") "fixture")
      ClearCurrent -> error "Unexpected catalog deletion"

-- Synthetic, checked description: this suite tests store transactions without
-- invoking a compiler or guest. The native guest suite proves actual preparation.
preparedFixture :: PreparedFlow
preparedFixture = PreparedFlow (RecipeId "fixture") (object []) bundle
  where
    metadata = SchemaMetadata [] []
    contract = either (error . show) id (checkContract UnitDescription metadata)
    described = G.describeContract UnitDescription metadata []
    guest = either (error . show) id (checkGuest (G.GuestDescription
      [G.InteractiveEntry "$interactive.Flows.fixture" "Flows.fixture" (G.InteractiveContracts described described)] []))
    program = CompiledProgram (BuildIdentity "fixture" "fixture" "fixture.drv" "/fixture") "/fixture/bin/kyyn-guest" "/fixture"
    entry = case compiledEntries program guest of [selected] -> selected; _ -> error "Fixture entry missing"
    declaration = FlowDeclaration (RecipeId "fixture") (FlowEntryRef "Flows.fixture")
      (InteractionBindings [ChildReference (RecipeId "fixture") (FlowEntryRef "Flows.fixture")] [])
    bundle = FlowBundle (either error id (gitRevision (replicate 40 'a'))) program guest
      [PreparedFlowEntry declaration entry contract contract (object []) "fixture"] [] Nothing

-- Observe catalog transaction boundaries independently of atomic filesystem
-- replacement (covered by DocumentPersistence tests).
recordingDocuments :: State.State CollisionRecord :> es => Eff (DocumentPersistence : es) a -> Eff es a
recordingDocuments = interpret $ \env request -> case request of
  TryLockedDocument{} -> error "Unexpected adapter lock in catalog transaction test"
  WithLockedDocument _ _ action -> localLiftUnlift env SeqUnlift $ \liftLocal unlift ->
    unlift (interpret (\_ operation -> liftLocal (record operation)) action)
  where
    record :: State.State CollisionRecord :> es => DocumentAccess m a -> Eff es a
    record ReadCurrent = fst <$> State.get @CollisionRecord
    record (ReplaceCurrent bytes) = State.modify @CollisionRecord (\(_,count) -> (Just bytes,count + 1))
    record _ = error "Unexpected catalog operation"
