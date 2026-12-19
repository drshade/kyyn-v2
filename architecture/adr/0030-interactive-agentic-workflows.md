---
id: 0030
title: 'Interactive agentic workflows'
---

# Interactive agentic workflows

## Context

A sales portfolio flow starts opportunity reviews. Each review queries Salesforce,
asks an owner for clarification, waits for a Teams reply and proposes a KB update.
Captured evidence is optional in this path. A live response need not be published
into the evidence store before the workflow can use it.

Open/closed describes who directs the work; interactive describes its lifetime.
An open recipe guides an external agent. A closed recipe supplies an authored
Agentic flow. Either may be interactive. The recipe declaration explicitly selects
interactive execution; ordinary recipe invocations retain the single-invocation
contract in [ADR 0028](0028-agentic-workflows.md). Interactive closed entries have checked request and result types;
the existing recipe declaration is their registration point, not a second registry.
Their effect context additionally supplies the capabilities below. Pure queries,
renderers, evolution functions and ordinary investigation tools do not gain them.

## Decision

### Interactive flows have a durable lifetime

The library owns flow interpretation, model/tool orchestration, durable operation
identity and generic suspension/resumption semantics. Kyyn owns persistent
instances, their checked inputs and bindings, event routing, execution attempts
and links to evolution workspaces. The accepted interactive declaration advertises
its action bindings and allowed child-flow references. Description exposes the
transitive set of child definitions and their actions before start, traversing
recursive references once. Starting the instance authorises that captured set,
including unattended child execution, subject to the caller's existing authority.
Child references bind definitions/configuration from this captured execution
revision; new revisions or dynamically named undeclared children require a new
explicit start. A model cannot grant itself additional bindings.
The host is an executor of authored decisions,
not an additional model deciding goals, reminders or escalation policy.

```haskell
-- Typed guest flow combinators; lower-level request rows remain generated.
type InteractiveFlow input output = Agentic InteractiveProgram input output

data FlowRef input output
newtype FlowHandle output = FlowHandle FlowInstanceId

data FlowStatus output = FlowStatus
  { execution :: ExecutionStatus output
  , outstandingWaits :: [WaitId]
  }

data ExecutionStatus output
  = Runnable | Running | Waiting | Finished (FlowOutcome output)

data FlowOutcome output = Completed output | Failed [Diagnostic] | Cancelled

data CancelScope = ThisFlow | FlowAndDescendants

startFlow :: FlowRef input output -> InteractiveFlow input (FlowHandle output)
inspectFlow :: InteractiveFlow (FlowHandle output) (FlowStatus output)
awaitFlow :: InteractiveFlow (FlowHandle output) (FlowOutcome output)
cancelFlow :: CancelScope -> InteractiveFlow (FlowHandle output) ()
```

`InteractiveProgram` is the generated guest effect program with the selected
interactive capability row and typed failures, not arbitrary IO.
`FlowRef` resolves an accepted declaration with its checked input/result contracts.
Starting a flow records its original input, execution revision and selected
configuration. Each instance has a stable ID, optional parent ID, execution owner (hosted or
external), checked request/result contracts and status.
Runtime state lives locally under `.kyyn/flows/`, outside accepted
facts and recipe state. Operations validate handles against the selected KB and
stored contracts. Inspection is read-only; `awaitFlow` returns a terminal outcome
or durably waits. Failure is observable data, not automatic sibling cancellation.
Outstanding waits are visible independently of execution status: an instance can
be Running with earlier unanswered waits. Waiting means an attempt returned a
waiting frontier and there is no currently scheduled execution. Fulfilling any
one wait makes it Runnable; the authored composition still determines whether
other replies are needed before a join can progress. Runtime storage/dispatch
failures retain ADR 0019's operational failure boundary. A reported attempt failure
blocks further dispatch until an explicit retry; polling must not repeatedly run
an uncertain action. Missing execution prerequisites may be revalidated without
an attempt, but that does not clear an attempt-failure block. An unreported process
loss leaves interrupted work eligible for replay under the at-least-once contract.

### Parents author how they manage children

A start made by a hosted flow records that instance as parent. Parentage is
immutable provenance and navigation, not a requirement to join children before
returning. The parent may await all, some or none; normal completion leaves its
children running. A daily scanner can finish after launching opportunity reviews,
and a campaign can await those same reviews to assemble its summary. Failure of
a parent does not silently cancel children either.

Replay of the same child-start occurrence returns the same child handle. Starting
another child on replay is a correctness bug. Preventing a new daily scan from
starting another review of the same opportunity is separate authored business
policy: the scanner inspects active reviews before choosing to start one.

`ThisFlow` stops only the selected instance. `FlowAndDescendants` requests
cancellation throughout its subtree, including active descendants of terminal
parents. Already terminal outcomes are preserved. Cancellation is persisted and
checked before further dispatch and resumption; it interrupts active work where
possible and closes pending waits. Subtree cancellation also covers descendants
created by a start racing with that request; publishing a child and checking the
ancestor's cancellation state must be coordinated in the instance store.
Acknowledging the request does not assert that an in-flight external action was
undone or even interrupted. Late replies are retained as unmatched/closed-wait
outcomes and never restart a cancelled instance. Existing draft evolutions remain
available; cancellation neither accepts nor deletes them.

### Preserve the initiator across waits

At a registered interactive entry use `InteractiveFlow (Caller, input) output`.
The host pairs the [initiating caller](0032-principals-and-mandates.md#supply-the-caller-at-execution)
with the decoded input. Public references, child requests and model tools
still take only `input`. The graph stays independent of the caller.
Capture the binding with the instance before its first step. Children
inherit it. Knowledge queries and nested KB operations use that binding.
A responder, operator inspecting the run or worker polling it cannot
replace the initiator.

Replay supplies the recorded caller and completed results. Never repeat
an effect to recover identity. Reject incomplete identity records and
start a new instance for an incompatible bundle. Before fresh work,
re-establish the initiator's current authority, including both grants
and host limits for delegation. Keep the captured execution inputs.
Refuse continuation if authority is revoked, cannot be renewed, or cannot
cover the required work and retained inputs. A saved operator marker
cannot authorise a worker. Separately check whoever requests a control
operation. No worker inherits the controller's rights. These rules
do not enable governed flow execution where it is otherwise refused.

### Live query invocation and replay

[ADR 0015](0015-plugins.md#live-query-connector-contract) owns live-query registration,
provider execution and explicit CLI invocation. Interactive flows receive generated
typed references to those methods. A reference identifies the plugin, connector
type, configured instance and method, with generated input/output codecs and
contracts. It is captured with the flow's executable and configuration; resumption
does not select a new account, method implementation or current working tree.
Instance configuration is captured; named secrets are read at execution time, so
a subsequent login supplies refreshed credentials for a new invocation.

```haskell
-- Generated bindings construct these; authors do not assemble wire requests.
data LiveQueryRef input output

liveQuery :: LiveQueryRef input output -> InteractiveFlow input output

-- Shape of a generated binding for an installed connector method.
queryMethod :: ConnectorInstance ConnectorTag -> LiveQueryRef Input Output
```

`liveQuery` uses upstream `durablyWith` with explicit generated request/result
codecs. The request contains the checked binding and typed input; the result is
the typed output. The upstream operation/occurrence key in the instance namespace
is the identity. Upstream validates the recorded input on restoration; Kyyn does
not invent an input-based cache or a second deduplication mechanism.

On a journal miss, the generated request invokes the captured live-query binding
through the host broker. Only a checked successful output completes that durable
operation. Expected provider answers which callers can act on, such as a rejected
query, belong in the plugin’s output contract and are journalled normally. Failure
to obtain an answer is a `FetchError` in the flow's existing
failure channel, not a successful journalled `Either` value. Host execution failures
retain their diagnostic boundary. A returned `FetchError` finishes the instance
as failed; start a new instance after correcting the problem. Host diagnostics
block the attempt and preserve their structured codes until explicit `flow retry`;
worker visits do not reissue the query while blocked.

On a journal hit, the output is restored without executing the provider adapter,
authentication or callbacks. A different occurrence, such as the next repeat
iteration or a later model tool call, is a new query and may see newer provider
data. An interrupted operation can execute again after explicit retry. Live queries
must tolerate repeated reads; this does not promise a consistent
provider snapshot across separate calls or exactly-once execution.

The query can be a direct step or an authored Agentic tool body supplied to a draft.
A tool body that fails the step monad fails the attempt: upstream does not convert
that failure into a model-visible tool result. A rejected query returned as typed
output lets the model correct its query in a subsequent tool call.
Provider results are returned only to that caller unless the authored workflow
explicitly uses them in a later proposal. They do not automatically become evidence
or accepted facts. Query output can be retained in the completion journal and sent
to the selected model, so the integration's bounded-result contract remains visible
to authors. Observation summaries remain payload-free; the existing Executing and
Restored signals describe operation selection and restoration without copying rows,
credentials or raw provider payloads into recordings.

### Live plugin capabilities and waiting

Plugins expose typed live queries, actions and incoming event contracts alongside
captured sources and sinks, using the same vendored package, instance configuration
and authentication ownership in [ADR 0015](0015-plugins.md). Generated proxies
hide transport. A query reads the provider at execution time; an action may change
it. Neither implicitly fetches evidence or accepts KB changes. An explicit action
may invoke an existing sink through ADR 0017's delivery boundary without requiring
a renderer. Input/options remain checked and delivery uncertainty remains visible.

```haskell
-- Method-specific generated bindings implement these typed boundaries.
liveQuery :: LiveQueryRef input output -> InteractiveFlow input output
performAction :: ActionRef input output -> InteractiveFlow input output

data EventRef request reply
-- Generated persistence envelope; authors use the typed EventRef binding.
data EventRequest request = EventRequest EventBindingRef request
data ReplyOrigin
  = ProviderReply PluginInstanceRef EventIdentity
  | ManualReply InvocationSurface

data ReceivedReply reply = ReceivedReply
  { origin :: ReplyOrigin, value :: reply }

awaitReply :: EventRef request reply
           -> InteractiveFlow request (ReceivedReply reply)

-- Upstream primitives, not a second Kyyn interpreter.
await :: Codec request -> Codec reply -> Agentic m request reply
resumable :: Monad m => Runtime m -> Agentic m input output
          -> input -> m (Progress output)
data Progress output = RunFinished output | RunWaiting (NonEmpty PendingWait)
fulfil :: Monad m => Runtime m -> Agentic m input output -> PendingWait -> Value
       -> m (Either ReplyRefused ())

-- Host application operation; ingress sets origin, never the submitted payload.
fulfilWait :: (FlowStore :> es, Failure :> es)
           => KnowledgeBase -> WaitId -> ReplyOrigin -> CheckedValue
           -> Eff es FulfilOutcome
```

Refs bind a specific declared method/event and checked types; they are not an
untyped provider RPC escape hatch. Runtime identities, codec projections and
wire envelopes are generated. The durable action combinator derives its operation
key from the library occurrence and instance namespace; the author does not choose
it. Only the adapter receives the key. The plugin owns provider-specific reception and
correlation; the host validates the resulting event against the registered wait
contract before committing it. `FulfilOutcome` distinguishes accepted, duplicate,
conflicting, invalid and closed-wait deliveries. The first valid fulfilment is
immutable; a conflicting value never overwrites it. Provider-origin identities
come from the authenticated adapter. CLI/MCP fulfilment records ManualReply with
the actual surface; it cannot claim provider origin. Origin is saved with the
value, returned to the flow and retained in any supporting proposal rationale.
It describes ingestion provenance, not proof that a remote person's assertion is true.

The generated awaitReply binding supplies explicit persistence codecs to upstream
await. Its typed request carries the selected event binding and authored question,
recipient and correlation metadata; the library does not interpret those fields.
EventBindingRef identifies the captured plugin/instance/event declaration; its
configured request/reply contracts are checked against the EventRef. The generated
wrapper passes EventRequest request to await, so the host routes the persisted
request by this binding, not by schema shape, labels or question text. The worker
rejects bindings outside the instance's captured declarations when a wait is
published: the attempt blocks with an instance/event diagnostic, with no provider
dispatch or reply wait recorded. Preparation rejects missing or duplicate declared
events; the compiler checks authored uses against the current plugin types. The
published wait is checked against its captured request/reply contracts. Preparation does not execute
an arbitrary flow to discover every event a later data-dependent branch may use.
No separate openWait operation or explicit send before await is required.
The persistence envelope reserves the top-level `kyynWait` field: `"event"`
selects an event binding and `"child"` selects a child-completion wait. A bare
upstream await must not use that reserved field for unrelated request data.
Malformed or unknown Kyyn envelopes are refused rather than treated as ordinary
reply requests. The event request/reply/cursor and dispatch/poll contracts are
owned by [ADR 0015](0015-plugins.md#event-connector-contract).

An unanswered await stops its branch. Independent branches continue until each
has finished or suspended; sequential waits become reachable one at a time. The
library returns RunWaiting with the reached frontier, whose descriptors contain
journal identity, stable key, encoded request, request/reply schemas and path notes.
An unbounded sibling can prevent an outcome; this is an authored-flow concern.
The attempt can then release its process. This works over the existing pure guest
request program under ExceptT; no native exception or MonadIO capability is added.
A real failure remains a failure, not a partial successful waiting outcome.

Kyyn persists the frontier before asking the plugin to dispatch its questions.
Each event wait retains its dispatch state (`NotRequired`, `Pending`, `Started`
or `Completed`), adapter cursor, last-poll time and current adapter diagnostic.
A connector with no dispatch starts in `NotRequired`; its first poll has no
cursor. Otherwise the host records `Started` before invocation. A successful
dispatch publishes its initial cursor and `Completed` together. Polling begins
only after that publication. A completed dispatch is never repeated, including
when the guest reports the same unanswered wait again. The wait therefore exists
before any fast reply can arrive.

The stable wait identity is the dispatch operation key. The plugin owns its
mapping to provider idempotency and correlation. A `Started` dispatch whose live
adapter owner has gone away is uncertain: `SafeToRepeat` permits another attempt
with the same identity; `RequireExplicitRetry` produces a sticky block naming the
wait until `flow retry` authorises another dispatch. A returned `FetchError` is a
reported dispatch failure and also requires explicit retry, regardless of repeat
safety. Every block after `Started` for `RequireExplicitRetry` warns that the
provider may already have received the request and retry sends it again. Retry
resets only reported dispatch blocks; an unreported `Started` remains for the
adapter pass to classify, even when retry clears an unrelated attempt block.
Neither local persistence nor a stable identity implies exactly-once
provider delivery. Child completion and bare manual waits require no dispatch.

Only open event waits are dispatched or polled. Polling additionally requires a
`Completed` or `NotRequired` dispatch state. Answered and closed waits are no
longer polled. Further arrivals for them, including later arrivals from the same
batch, retain duplicate, conflicting or closed-wait outcomes; they cannot replace
the accepted reply or reopen the wait.

Event waits remain manually fulfillable through CLI and MCP, with `ManualReply`
provenance supplied by that surface. Manual fulfilment does not change dispatch
state or the adapter cursor. Child-completion waits cannot be manually fulfilled.

Polling is read-only and uses the retained cursor and authored request. Each
contract declares a positive minimum poll interval. The host persists the poll
attempt time before invocation and does not poll that wait sooner than the
interval permits. A poll failure preserves its cursor, keeps the wait open and
surfaces a per-wait diagnostic; it may retry at the next interval. This interval
bounds retry frequency. It is transport pacing, not a business timer: elapsed
time alone neither fulfils nor times out a wait.

A successful poll saves its arrivals and next cursor in one catalog transaction.
Provider identities are deduplicated for the bound event wait; an identity reused
with conflicting contents cannot overwrite the first arrival. Received values
are checked against the captured connector reply contract before ingress, then
against the actual flow codec at fulfilment. A malformed adapter result cannot
advance the cursor. The host supplies `ProviderReply` provenance from the bound,
authenticated adapter; submitted reply payloads cannot choose their own origin.

Poll failures retain a consecutive failure count and the declared next-attempt
time; a successful batch resets the count and diagnostics. Worker reporting
identifies a poll failure with its retry time, separately from a sticky dispatch
or attempt block. A due poll with no new pending arrivals reports no progress,
so an idle provider does not produce alternating progress/no-work messages.

The provider deduplication key is the bound wait plus its provider event identity.
Delivery IDs identify retained receipts, including conflicting reuse of that key,
so they cannot be the provider key itself. The catalog transaction allocates an
unused `internal-event-N` receipt ID from its existing delivery count. Repeated
identical arrivals do not create another receipt. A poll racing an answered wait
records Duplicate or Conflicting immediately; a closed or terminal wait records
ClosedWait. These results cannot replace the accepted reply or resume the flow.

A worker pass visits an eligible guest, services each due event wait at most once,
and performs at most one further guest visit if arrivals were queued. It never
loops until quiescence. Waiting instances without unresolved deliveries do not
acquire the guest journal lock. Foreground idle checks remain bounded by one
second for new ingress, shortened when a persisted poll is due sooner. `--once`
performs the bounded pass without sleeping. Tests inject the clock.

Adapter entries execute from the instance's pinned program with its captured
connector configuration. Secret references are resolved by name only during an
actual invocation. Inspection does not load secret values or call the provider.

Each event-adapter conversation has one fixed host-wide 60-second deadline,
including HTTP and Waiting callbacks; expiry records `flow.adapter-timeout`,
handled as a paced poll failure or a post-Started dispatch block with the existing
repeat-safety warning. The deadline bounds the conversation; cleanup sends
SIGTERM and waits for the guest to exit before releasing adapter ownership.

Dispatch and polling share one process-held, nonblocking adapter lock per
instance, separate from its journal lock. A worker unable to acquire it skips
that instance's event work for the pass. The owner services event waits
sequentially; under this lock, finding a saved `Started` state identifies a prior
interrupted dispatch rather than another worker's live operation. Polling reads
and advances its cursor under the same ownership. Only short catalog transactions
are nested under the adapter lock; it is never held while acquiring the journal
lock. Ingress and guest execution can proceed independently, including when the
instance is Running with older open waits. Clearing finished instances first probes each adapter lock, releasing it, then
acquires all selected journal locks nonblockingly in stable instance-ID order.
If any lock is busy, it refuses without removing anything. It revalidates terminal
status and tree constraints under the catalog lock, removes the catalog entries,
and removes their journals while still owning the journal locks. Adapter and
journal locks are never held together. Lock files retain their inodes after clear:
unlinking them could let a contender holding an old inode race a new lock owner.
Adapter ownership itself creates no per-instance data directory.

Two invariants make the probe sufficient: an adapter pass reloads the instance
after acquiring its lock and before every call, starting nothing for a finished
or missing instance; every adapter result commits before releasing that lock.
A result for a missing instance is a no-op, never a resurrection. Terminal status
is immutable. Thus an in-flight call makes the probe fail, and no new call capable
of publishing can start after a successful probe of a terminal instance. A guest
still unwinding after cancellation is caught by the journal try-lock. Cancellation
itself never waits for the adapter. Dispatch results are retained even if a manual
reply or cancellation closes the wait during the call.

Reported dispatch failures and uncertain dispatches requiring operator action
block only that wait's adapter, not manual fulfilment or unrelated waits.
`flow retry` clears those dispatch blocks as well as the instance's attempt block.
An uncertain `RequireExplicitRetry` diagnostic explicitly warns that the provider
may already have received the request and that retry sends it again.

No lease, expiry or background service is used to establish
ownership.

Ingress may queue a received delivery without loading guest code; it is not yet a
fulfilled reply. Under the instance writer lock, the worker loads the retained
flow and calls upstream fulfil, which finds the actual reply codec structurally
without executing actions, models, observers or replay. It canonicalises, decodes
and commits the reply. ReplyRefused is an actionable refusal; journal failures
remain operational errors. Unavailable builds prevent fulfilment with a diagnostic.
Kyyn checks origin and whether the wait is still open before that call. Only a
validated committed reply makes the instance Runnable; receipt alone does not.
The next attempt calls resumable again from the original input, restoring saved
results. Identical duplicate replies are accepted, conflicting replies refused.

Only a successful RunFinished/RunWaiting outcome is authoritative for withdrawing
previously reported waits absent from that frontier; failed/interrupted attempts
leave prior waits intact. Attempts and fulfilment mutations share one writer lock.
The library does not revoke withdrawn keys: Kyyn refuses late replies to closed
waits before fulfilment. Whole-instance cancellation prevents future execution;
no library cancellation verb is needed. A domain timeout can be a value in the
authored reply type, distinct from whole-instance cancellation. Duplicate wakeups
do not start concurrent writers for one instance. Time-based triggers enter through explicit external
CLI/MCP input or a declared plugin event source. The worker does not supply a
business timer or launch a daily scanner on its own. An author needing a deadline
must configure a source for that event; the passage of time alone does not wake a
wait. Reminder and escalation decisions remain authored policy.

### Replay reconstructs execution, not the external world

Use the library's durable recording contract, with Kyyn supplying its store.
Interactive execution requires both completion replay and the typed
blocked/fulfilment contract specified above from the library. Kyyn does not
implement a competing arrow interpreter to obtain them.

Each instance fixes the original request, execution revision (code, codecs and
provider configuration) and journal namespace. Resumption reuses that execution;
it does not silently switch to newly accepted code. Persist secret names, not resolved credentials; inspection never reads the secret
store. Resolve credentials only for new live operations. Live payloads follow the
same authored provider/redaction policy as captured payloads, including any
required people redaction before sending data to Jev.
Keep its guest build available
while the instance is resumable. Missing code/build or a revision/input mismatch
is a diagnostic, not an automatic migration or a compatibility reader. Inspection
of persisted status does not require executing the old build. Such a diagnostic
leaves the instance blocked from execution, with cancellation still available;
it cannot silently resume against another contract.

The interactive authoring bindings for liveQuery, performAction, selectKnowledge,
queryKnowledge, startFlow, inspectFlow, cancelFlow, prepareProposal
and inspectProposal are durable Agentic
combinators with explicit persistence codecs. They record their returned values
at the library occurrence. Their lower-level guest requests alone do not journal
anything. Captured-evidence reads must likewise be wrapped in the library's
explicit durable combinator when their results drive resumed execution.
Completed operations return stored results rather than reopening changed data.
Existing evidence reads inside `act` are unchanged and execute again; making
a recipe interactive does not automatically make arbitrary act bodies durable. A model completion is
replayed; an incomplete model call can be repeated under the upstream limitation. Model decisions
and provider tool-call identities are restored through the same journal.
An unfinished tool re-enters its body, whose completed durable sub-actions replay.
Plain `act` still runs: values affecting control flow must come from fixed inputs
or recorded operations. Refreshing external or KB data is a new durable operation,
not replacement of an earlier read result during replay. Kyyn-owned operations
which start children or prepare proposals return their existing handles
when repeated under the same operation key.

The journal stores completed results only. An action that ran but failed to save
its result can run again. External actions receive the stable instance-qualified
operation key; their adapter must establish repeat safety or report that safe
resumption cannot be provided. A destination may not support idempotency, and a
local receipt alone does not close the send/save crash window. Do not promise
exactly-once delivery or add an implicit retry of an uncertain send. Message
adapters must state and test their delivery semantics before enabling replay.

### Knowledge access and proposals remain explicit

Interactive execution composes selected-snapshot reads and evolution application
operations; it does not gain filesystem mutation of accepted facts.

```haskell
-- Guest-facing capabilities; host handlers use existing application operations.
selectKnowledge :: InteractiveFlow () KnowledgeSnapshot
queryKnowledge :: KnowledgeQueryRef input output
               -> InteractiveFlow (KnowledgeSnapshot, input) output
prepareProposal :: InteractiveFlow
                   (KnowledgeSnapshot, RecipeProposal edits state) EvolutionId
inspectProposal :: InteractiveFlow EvolutionId ProposalStatus
```

A `KnowledgeSnapshot` identifies an accepted Git revision and its checked root
contract. Queries use that selected snapshot, including across several calls;
the journal retains results required for replay. Selecting knowledge again is an
explicit refresh. A changed schema incompatible with the running entry produces
a contract diagnostic rather than coercion or silent reuse of stale types.

`prepareProposal` uses the ordinary frozen assertion-edit proposal and recipe-state
contract in [ADR 0028](0028-agentic-workflows.md), with the snapshot revision as Before. The host checks edits and
state against the selected recipe/root contracts. A long conversation need not
create a workspace at its start; it may refresh knowledge and prepare a proposal
when ready. It must not relabel an old proposal as based on a newer root. Multiple
proposals are allowed, each with its own explicit base. Instance progress and
conversation state stay in the instance store; they are not a shared recipe-state
checkpoint that every child must overwrite. A child with no recipe-state change
preserves the state from its selected snapshot.

For a consolidated portfolio update, children return typed review results and the
parent refreshes knowledge and prepares one proposal. Independently finishing
children may instead propose separately. If one proposal's acceptance makes
another stale, inspectProposal reports that outcome; the author refreshes the KB,
reconsiders the edits and shared recipe state, then prepares a new draft with a
new operation occurrence. It does not repeat the conversation unless its assumptions
need clarification. Old drafts remain inspectable. Neither automatic rebasing nor
blind replay of a full old recipe state is allowed. Expected-head checking can
still reject a new race; there is no promise every parallel draft accepts at once.

Evolution checking and acceptance remain the existing host application operations.
There is no accepted-ref guest capability and flow success never accepts a
proposal. An authorised external agent or external script may explicitly check,
mark Ready and accept through those operations as in ADR 0025. The interactive
worker has no automatic acceptance policy or acceptance-on-completion hook. The interactive flow can inspect or await their recorded
outcome through the event interface. Checking a proposal never re-executes the
conversation. Rationale explains the proposed changes; conversation references
or summaries may support it without becoming mandatory evidence captures. Persist
the material live observations needed to explain an edit in the existing
`ProposedStep`'s `Rationale.explanation :: Text`. Include the relevant assertion
or query result summary, its provider/manual origin and available source identity;
a remote URL alone is insufficient. This text is part of the frozen proposal and
accepted evolution committed to Git under ADR 0010. `Rationale.evidence` contains
only actual captured EvidenceRefs and may be empty. No new citation store is
required. The explanation remains meaningful if local execution state is removed.

### Runtime ownership and observation

`kyyn-v2 flow worker`, exposed by [ADR 0018](0018-surfaces.md#interactive-flow-operations),
explicitly runs a foreground worker for the selected KB. It
executes runnable hosted instances and resumes them when fulfilled waits permit
progress. A process-scoped per-instance writer lock prevents two execution attempts
writing the same instance; process exit releases the lock without inventing a
terminal outcome. The worker also polls declared plugin event adapters for pending
waits, persisting received events and adapter cursors before advancing those
cursors. Duplicate provider event identities are deduplicated at fulfilment.
This event path introduces no inbound network listener. A provider requiring
webhooks needs a separately designed transport rather than an implicit listener.
CLI/MCP manual fulfilment remains available independently of the worker. Persisted runnable work survives worker shutdown;
reopening does not require a browser. While the worker is down, no hosted guest
advances; accepted event deliveries remain queued. An offline event receiver
cannot promise delivery: its plugin must document provider retry or catch-up
behaviour and report gaps rather than manufacture replies. Starting/stopping this worker is distinct
from starting/stopping Web and from cancelling a flow. A process loss leaves an
interrupted attempt, not a fabricated failure/completion of the durable instance.
Native process interruption and cleanup still follow ADR 0019.

CLI and MCP expose the same start/inspect/fulfil/await/cancel application operations.
Web observes instances, parent/child relationships, waits and attempts; it remains
read-only under ADR 0023. An external agent can use the same KB, plugin and
interaction operations to implement an open interactive recipe. Its harness owns
its next model turn and resumption. Kyyn persists the external instance's interactions and operation handles; it
does not journal or restore the external harness's private reasoning or execution.
A pending reply in Kyyn does not automatically
launch or reconstruct a Codex/Claude session. Externally coordinated instances
retain status and correlation records but are not dispatched as hosted guest flows.
The external harness explicitly reports its checked terminal result through a
host application completion operation; it cannot replace an existing terminal
outcome or bypass a cancellation. Disconnection alone does not mark it Completed.

### Continuous interactive observation

Durable instance state, reply values and the replay journal are distinct from
the disposable viewer recordings in
[ADR 0028](0028-agentic-workflows.md#record-recipe-execution-for-live-viewing-and-playback).
Existing attempt recordings remain the observation source of truth. An instance
page projects them into one retained diagram and logical operation history;
resumption does not replace or reset that diagram. No second observation store,
persistent guest or scheduler mechanism is introduced. Raw attempts remain
inspectable as diagnostics. Child instances are links, not merged graphs; a
completed parent can visibly have active children.

The captured execution fixes the graph. The view uses the earliest readable
attempt recording of that execution, without compiling current source or running
the guest. Graphs from later attempts must agree with that captured graph; a
difference is a diagnostic, never a graph merge. Missing captured graph data is
a diagnostic. Instance completion, cancellation, blocking,
waits and accepted deliveries come from the catalog, not the latest attempt's
terminal. A suspended attempt is not a completed flow; an interrupted attempt
is not automatically a failed flow.

#### Identity and execution episodes

The guest records upstream's canonical operation identity alongside each keyed
classification, as specified in ADR 0028. The logical identity is qualified by
instance; an execution episode also retains its attempt and observation sequence.
The host and browser never derive journal identities from display labels,
timestamps, list positions, or a private copy of upstream's Each/call/repeat
projection. Scope ancestry uses the explicit occurrence/parent metadata within
its attempt. Observation equality alone never establishes restoration.

`Executing` and `Restored` classify operation episodes without implying scope
completion. `Executing PlainAction` is a fresh live selection every time,
including at a previously observed scope. A keyed operation has one logical
identity but may have several live retry episodes. Retrying does not overwrite
an earlier failure or unknown outcome. A later restoration does not inflate
live-operation or logical-completion counts. If earlier observation is missing,
show the available restoration and the gap without inventing its original
completion time.

Await suspension means that the scope exited while waiting in that attempt.
A later `Restored AwaitedReply` and observed return can advance that wait for the
first time; restoration must not be discarded indiscriminately. A draft can
restore turn zero and then select turn one live within the same scope. There is
no global replay/live phase. Scope entry, drafting and tool resolution establish
context only. Without classification the operation remains unclassified;
without an observed result/terminal its corresponding outcome remains unknown.
Selection for execution cannot prove that a callback ran, and a host attempt
terminal cannot supply missing child scope terminals.

#### Ordering and gaps

Observation history uses catalog attempt order, then each recording's sequence.
Elapsed time is local to its attempt; it does not establish a total order across
attempts, catalogs or parallel branches. Waits, replies, deliveries, dispatch
and polling state remain a separate catalog view. They are correlated by their
explicit wait identities where supplied; reply values are not inserted into the
observation stream by guessed timestamps or positions.

Missing, cleared, corrupt or incomplete recordings produce visible diagnostics
at their attempt position; later available attempts remain usable. Missing
canonical identity metadata is a gap in logical correlation, not permission to
reconstruct it. Unreadable current-contract graph or recording data is unavailable.
There is no compatibility migration or historical decoder. Clearing viewer
recordings never deletes replay state or abandons waiting work. Reading the
projection never reads secrets, invokes providers or resumes a flow.

#### Incremental viewing

The page keeps in-memory cursors per attempt and consumes each newly received
observation once. Its retained state comprises the captured graph, current
catalog snapshot, per-attempt read position and availability, classified episodes
and the logical operation identity map. It neither rereads completed attempts
on every live update nor refolds the complete conversation at every poll. Reload
reconstructs the view from available recordings. This does not promise linear
total recording volume: resumption itself can emit repeated observations.
Reload may therefore read a quadratic volume in the number of conversational
turns; that is the accepted trade-off of retaining existing recordings without
a second store. Projection work is proportional to newly consumed raw
observations, rather than repeatedly reconstructing all earlier attempts.

The default view retains the diagram and appends newly observed activity.
Restoration updates context and logical progress without animating another live
provider/action execution. Pausing inspection prevents automatic navigation and
viewport resets, not execution of the flow. Raw attempt recordings retain their
own elapsed-time playback; the instance projection does not invent a unified
wall-clock replay timeline. Web remains read-only and independent of the worker.

## Verification

Use deterministic provider/event fixtures to exercise query, await, frontier
persistence, send, process stop, reply, resume and proposal creation. Prove the
completed send is not re-executed, a reply arriving immediately after send is retained, and malformed or
conflicting replies cannot advance the flow; manual replies retain their actual origin. Exercise incomplete-action repeat
semantics without claiming to solve an unsupported provider crash window.

Exercise partial tool completion, two waits in parallel, duplicate wakeups,
child-start replay, a parent completing before children, selective await, failure
without sibling cancellation, subtree cancellation beneath a completed parent,
and a start racing with cancellation. Verify late replies cannot resurrect a
cancelled instance. Preserve a draft and any accepted changes after cancellation.

Exercise a KB refresh before proposing, a changed schema, a stale base after a
sibling accepts followed by refresh/reconsideration/new proposal, one parent
proposal assembled from child results, and unchanged ordinary recipe/tool
capability boundaries. Prove child authority stays within the captured declared
set and that no worker path accepts an evolution. The
external-agent journey uses the same application operations without launching a
hosted model loop. Restart with the retained build and journal; report missing
builds and changed input/revision honestly. Clear viewer recordings while waiting
and prove resumption still works.

