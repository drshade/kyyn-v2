---
id: 0009
title: 'Typed capability rows describe program effects'
---
# Typed capability rows describe program effects

## Context

“PluginHost” and “KnowledgeBaseHost” are useful contexts but become service
locators if every operation is available everywhere. Hidden `IO` would reproduce
the prototype's boundary problems on the other side of the pipe.

## Decision

[Mandates](0032-principals-and-mandates.md) constrain who may use an
application operation. A policy entry is pure over accepted knowledge and
the host's decision inputs. It has no host callbacks. The host gives a
governed snapshot reader only the authorised subset. A principal's grant
cannot expand a program's effect row.

The capability row is the contract; role names are useful descriptions, not a
separate product permission taxonomy. Retain these explicit boundaries:

- Validators and pure transformation helpers calculate over supplied inputs.
- Evolution execution follows [ADR 0010](0010-evolutions.md#pure-evolution-execution).
- Snapshot queries and output renderers may read their selected immutable snapshot,
  not live providers. A renderer can compose multiple queries in that context.
- KB tools compose captured-evidence plugin reads and
  [model judgements](0027-judgement.md); they do not acquire evidence, invoke sinks
  or propose/accept roots.
- Interactive recipes additionally compose declared live plugin methods, durable
  waits, child management, selected KB reads and proposal preparation under
  [ADR 0030](0030-interactive-agentic-workflows.md#interactive-flows-have-a-durable-lifetime).
- Accepted-root publication is not a guest capability.
- [ADR 0028](0028-agentic-workflows.md) defines model-turn requests in KB tools
  and explicit recipe flows, without adding them to evolution, validation,
  query or renderer contexts.
- Closed recipe execution additionally supplies the generated observation request
  defined in [ADR 0028](0028-agentic-workflows.md#record-recipe-execution-for-live-viewing-and-playback).
  Nested flow tool bodies use that invocation context.
- Delivery invokes a configured plugin sink with its prepared typed input under
  ADR 0017; it does not implicitly render or accept knowledge.

Capability boundaries by program context (not a separate permission-role system):

| Program | Available work | Excluded work |
| --- | --- | --- |
| Validator / pure transformation helper | Pure input-to-result calculation | Host calls, current time, provider access |
| Snapshot query/output renderer | Typed reads of one selected immutable snapshot; pure computation and query composition | Proposal writes, live providers, sink invocation |
| Evolution entry point | [ADR 0010's transformation contract](0010-evolutions.md#pure-evolution-execution) | Accepted-root publication, nested proposal authoring, delivery |
| KB tool | Typed plugin captured reads, model judgements and agentic model turns under ADRs 0027/0028 | Evidence acquisition, sinks, proposal/accepted-root writes |
| Interactive recipe | Declared live queries/actions, waits and child management; selected KB reads and proposal preparation under ADR 0030 | Direct accepted-root writes |
| Live plugin method/event adapter | Declared provider transport and instance authentication; checked input/output/event contracts | KB acceptance or implicit evidence publication |
| Source acquisition method | HTTP/filesystem acquisition, secret read/write, prior evidence snapshot reads | Interactive login, KB acceptance, sink invocation |
| Explicit connector login | HTTP, secret read/write, user instructions and cancellable waits | Evidence publication, KB acceptance |
| Captured-evidence plugin method | Typed reads of the selected evidence snapshot; pure interpretation | Live acquisition, secrets, sinks, KB acceptance |
| Sink connector method | Prepared typed input, separately typed invocation options and instance config; filesystem/Git/HTTP/Secrets as declared | KB acceptance or implicit curation |

Live provider queries use [ADR 0015's concrete query row](0015-plugins.md#live-query-connector-contract):
HTTP, named secrets and cancellable waits under the existing adapter deadline.
Interactive `liveQuery` and explicit connector CLI invocation share that checked
execution boundary. Registering a live method does not widen the ordinary KB-tool
or closed-recipe context, or expose the method to a model without authored wiring.

A plugin can export captured sources, sinks and live connectors, but registration and host
dispatch use the declared capabilities of the selected method. Provider-read
intent is declared by the plugin author, not proven by an HTTP verb or method
label. The host checks supported methods, contracts and available capabilities;
generic HTTP cannot establish that a remote operation is read-only.

Application operations compose output preparation and explicit sink invocation
as specified in ADR 0017. The KB renderer computes the typed input; it does not
invoke the sink itself or use the KB-tool entry point. Prepared
values are inspectable, but types do not prove that someone inspected them.
Configured headless automation can call the same operations without human approval
at each invocation. Query browsing does not pass through this output path.

Use composable typed request algebras with a pure `Program capabilities a`-like
representation in the guest. The exact guest encoding is not
assumed to be host `effectful`. `PluginHost` and `KnowledgeBaseHost` can be aliases
for selected capabilities, not an all-access record. A request's result type
determines the continuation input; a raw wire value never reaches it unchecked.

The request/result relationship uses a typed request tree, without selecting a
type-family-based row library:

```haskell
data Program request a where
  Pure    :: a -> Program request a
  Request :: request x -> (x -> Program request a) -> Program request a
  Concurrent :: [Program request x]
             -> ([x] -> Program request a) -> Program request a
  ConcurrentEither :: [Program request (Either e x)]
                   -> (Either e [x] -> Program request a) -> Program request a

request :: effect a -> Program effect a

interpretProgram
  :: Monad m
  => (forall x. effect x -> m x)
  -> Program effect a
  -> m a
```

The existential `x` links a request to exactly the value accepted by its
continuation. `interpretProgram` is a pure fold into an explicit handler, not
native IO hidden in the authored program. The generated transport handler uses
private adapter IO; ordinary code builds `Program`. The shared implementation
compiles in the host and selected guest builds, including dependent continuations
whose read operations return different payload types.
The continuation stays in the running guest and is never encoded on the wire.

### Independent acquisition workflows

Expose generic SDK combinators, re-exported by `Kyyn.Plugin`:

```haskell
concurrently :: [Program request a] -> Program request [a]
concurrently branches = Concurrent branches Pure

concurrentlyE :: [Program request (Either e a)]
              -> Program request (Either e [a])
concurrentlyE branches = ConcurrentEither branches Pure
```

The author declares that branches are independent; neither the host nor the SDK
infers independence from a GET method. Results preserve input order, and each
branch preserves its ordinary monadic dependencies. `concurrently []` returns
`[]` without a host call. A nested group must finish before its parent continuation
runs. The generic `interpretProgram` folds groups sequentially in input order;
ordinary Applicative/Monad composition remains sequential. Acquisition's transport
interpreter schedules groups as below. Other program contexts retain sequential
group interpretation and acquire no additional host capabilities.

The acquisition guest steps branches to Pure results or suspended typed requests.
It uses no threads and never serializes continuations. Suspended leaves have stable
positions, with nested groups flattened in depth-first input order. A deterministic
round-robin cursor selects at most the host-supplied width of runnable leaves for
each request round. Completed leaves leave the rotation; newly exposed leaves
join at their stable positions, after the previous selection cursor. Thus long
branches cannot indefinitely starve later siblings. Each response resumes only
the typed continuation that emitted its request. Completed results are assembled
in original branch order, regardless of native completion order.

One round completes before the next is emitted. Waiting on Retry-After therefore
holds up that round, including unrelated branches; this is a deliberate initial
tradeoff, not a separate provider-wide throttle service. All requests count toward
the same bound, including cheap local effects. Nested groups share that bound;
they do not create nested worker pools or multiply concurrency. Width bounds active
requests and per-round response buffering, not the total authored branch list.
An infinite or diverging pure branch retains ordinary nontermination semantics.

Concurrent acquisition batches permit HTTP, blob downloads, waits, secret reads,
file reads, captured-evidence reads and text digests. They refuse secret writes,
login interaction, sink calls and every unknown capability/method as protocol
failures before dispatching any member of that batch. The whole input frame is
checked before effects run. Even one remaining request inside a group uses the
batch protocol; singleton groups must not bypass this restriction. Authentication
and token rotation occur before fan-out. Sequential acquisition retains its existing
secret-write capability. This restriction does not prove that an arbitrary HTTP
request is read-only: the plugin author still owns provider intent.

Native concurrency belongs to an explicit plumbing capability, not IO hidden in
the protocol broker. Its higher-order operation runs a bounded group of actions:

```haskell
concurrentlyBounded
  :: ConcurrentExecution :> es
  => Int -> [Eff es a] -> Eff es [a]
```

The native interpreter owns scoped workers and concurrent unlifting. It returns
results in action order, cancels and joins workers on fatal failure/cancellation,
and creates no detached work. The broker validates batch IDs and descriptors
serially, then calls this capability with already-decoded requests. Process pipes
and frame parsing remain single-owner: GuestExecution still invokes one responder
per complete frame. Do not run its sequential unlift or pipe writer concurrently.
Mutable interpreter state reached by workers must be explicitly shared and atomic
or confined to the owning thread; copying a local State handler is not a mechanism
for collecting worker mutations. Blob accounting is governed by ADR 0029.

For identical supplied request results, sequential and concurrent interpretations
of `concurrently` must produce the same final typed value. This is not a promise of identical values
when independent live provider requests observe changing external state. Typed
`Left` results remain ordinary branch values; the scheduler does not interpret
application errors or cancel siblings when one branch returns a `Left`.

`concurrentlyE` is the explicit fail-fast variant for independent workflows whose
final values are Either. Its sequential fold short-circuits on the first Left in
input order. In acquisition, inspect completed branch results before dispatch and
after each fully completed round. If any direct child has finished with Left,
finish that group with the error at the lowest input index among the children
that have failed at that boundary. Discard the group's remaining continuations;
do not select more of its requests. Pure immediate failures require no dispatch.
Do not confuse an intermediate request's Left with a branch's final Left: the
branch may recover or retry. Nested failure propagates through its parent only
when that parent's program chooses to return Left; unrelated outer branches remain
subject to their own group's policy. Empty groups return Right [].

The in-flight round is already joined when fail-fast is decided, so no partial
batch response or per-request cancellation protocol is needed. Earlier effects
are not rolled back. Successful `concurrentlyE` results match sequential order;
when multiple branches fail, its diagnostic may differ from the sequential fold's
first error because a slower earlier branch may not have reached its failure.
The concurrent choice is deterministic for a fixed width and supplied response
transcript, not invariant under changing width. Tests must exercise that distinction.

The first snapshot interpreter is entirely local and pure. Its typed
instructions operate on the selected assertion set.

```haskell
data SnapshotRead a where
  ReadValues :: EntityId -> Attribute c v -> SnapshotRead [v]
  ScanAttribute :: Attribute c v -> Maybe v -> SnapshotRead [EntityId]
  Exists :: EntityId -> SnapshotRead Bool
  Subjects :: SnapshotRead [EntityId]

newtype Query a = Query (Program SnapshotRead a)

runLocally :: Root -> Query a -> Either Text (a, [ReadAccess])
data ReadAccess = AttributeRead AttributeId | EntityRead EntityId AttributeId
```

The opaque `Root` pairs the assertion set with the selected attribute
descriptors. The interpreter checks the handle against these descriptors
even for an absent pair. Generated bindings supply the handles.
The same interpreter runs `queryEdit` on the in-progress knowledge supplied
by the pure edit.

The adapter receives the whole root and query arguments on stdin and returns the
result and ordered logical read trace. There is no request wire encoding or host
request loop in this implementation. Missing values still appear as entity-read
requests; repeated reads and conditional branches retain their execution order.
This is execution information, not declared evolution evidence, a cache key, or
a claim that arbitrary Haskell computation is statically understandable. It does
not list every physical read needed to load the root.

Generated bindings expose the SDK’s `Query a` type. Changing
the storage/transport interpreter must not force business queries to handle wire
values or continuations themselves. Neither paging nor plugin calls are implicit
capabilities of SnapshotRead.

Use `ReadValues` for one entity and attribute, including absence. It
returns at most one element for `One`. Use `ScanAttribute` for enumeration,
selection and direct inverse lookup. Return distinct entities in ID order.
For `allEntities`, `Subjects` unions all attribute scans, recording one
`AttributeRead` per declared attribute in ascending ID order. Evaluate both
branches of a population intersection left to right.
Subject existence probes declared attributes in ascending ID order,
stopping at the first present value. Record
the logical accesses under the existing trace rules, even if an index
answers a selection. `Nothing` scans all entities for the attribute and
`Just value` selects entities with that exact value.

```haskell
data Projection a                 -- Applicative in a
project :: EntityId -> Projection a -> Query (Either (NonEmpty Missing) a)
runQueryOn :: Root -> Query a -> a
```

[ADR 0031](0031-typed-assertions.md) specifies how independent inputs
combine. A missing input is a value in the query result. `runQueryOn`
is pure and accepts only a supplied root. It opens no store and cannot
select another revision. Validators may use it on the concrete candidate
they receive, without gaining a host capability or a validation marker.

Plugin acquisition composes capability algebras using a typed sum:

```haskell
data (left :+: right) a = InLeft (left a) | InRight (right a)

data EvidenceRead payload a where
  ListEvidenceIds :: EvidenceSnapshot payload
                  -> EvidenceRead payload (Either FetchError [EvidenceId])
  ReadEvidence :: EvidenceSnapshot payload -> EvidenceId
               -> EvidenceRead payload (Either FetchError (Maybe (Evidence payload)))

data FileRead a where
  ListFiles :: FilePath -> Bool -> FileRead (Either FetchError [FilePath])
  ReadTextFile :: FilePath -> FileRead (Either FetchError CapturedText)

data CapturedText = CapturedText Text EvidenceFingerprint FilePath
  -- Resolved absolute source path, suitable for evidence references.

type CapturedRead payload a = Program (EvidenceRead payload :+: BlobRead) a
```

Sink execution has its own request row; acquiring or reading evidence does not
grant writes. The initial row supports the text-file sink:

```haskell
data SinkError = SinkRejected Text | SinkUncertain Text

data FileWrite a where
  WriteTextFile :: FilePath -> Text -> FileWrite (Either SinkError FilePath)

type SinkCalls = FileWrite
```

WriteTextFile uses the `files/write` request with `{ path : Text, content : Text }`.
The host encodes content as UTF-8, resolves a relative path against the invocation's
KB directory, creates parents, and atomically replaces the target as specified in
ADR 0017. Its checked response is Either SinkError FilePath; Right contains the
resolved absolute destination. The wire adapter supplies codecs; guest authors
do not construct wire envelopes. No bytes/base64 contract is implied by this
text-only request. FileRead and FileWrite share path resolution: relative paths
resolve against the invocation's KB directory, never the shell working directory
or temporary guest directory; absolute paths remain supported. ListFiles returns
paths relative to its selected directory, so the folder connector joins that
directory to each returned path before requesting ReadTextFile.

A host failure known to precede replacement returns SinkRejected (parent directory
creation may already have occurred). If replacement may have happened but success
cannot be established, it returns SinkUncertain. The file sink propagates these
results and delivery maps them under ADR 0017. Cancellation or transport loss may
prevent a guest response; the host must not infer a rejected write from that loss.

`BlobRead` and acquisition-only `BlobAcquisition` are defined by
[ADR 0029](0029-evidence-blobs-sync.md). Both read contexts remain tied to the same
invocation-local evidence capture; blob reads do not grant filesystem browsing.

A registered captured method implements:

```haskell
content :: Input -> EvidenceSnapshot Payload -> CapturedRead Payload (Either FetchError Result)
```

The compiler derives `Input`, `Payload` and `Result` from the authored signature
under ADR 0015, then generates the execution adapter. SDK types/helpers are generic
in payload, so inspection needs no pre-generated bindings. The author writes neither an IO entry nor a codec. The host supplies
the latest captured evidence at invocation start; method failure does not fetch or
change that evidence. ADR 0015 owns registration and checked native dispatch.

The snapshot argument is explicit. `Host.Acquisition` is the SDK row defined below;
captured readers have the snapshot questions above and reads of its referenced blobs. Native text
acquisition decodes UTF-8 and computes a lowercase hexadecimal SHA-256 fingerprint
from the same captured bytes. The SDK's `readTextFile` returns both together.
The folder connector accepts both KB-relative and absolute directories using the
same host path resolution as the file sink. Enumeration failure is a typed error, never an empty
directory. The generated adapters and request/response transport are exercised
under host and guest builds with recording responses. The native guest broker additionally
exercises live filesystem acquisition and EvidenceStore publication, including
invocation-local reads and failed acquisitions that leave the previous head unchanged.

### Provider acquisition and explicit login

Microsoft Graph supplies the concrete consumer for HTTP and secret requests.
Keep these ordinary typed guest algebras; the broker delegates to host plumbing
interpreters rather than performing IO itself. These declarations define the
UTF-8 text HTTP boundary, sufficient for JSON Graph and form-encoded token requests.
The adapter transports bodies in ADR 0007's raw byte section, not inside the JSON
envelope; the author still receives packed `Text`:

```haskell
data HttpRequest = HttpRequest
  { method :: Text, url :: Text
  , headers :: [(Text, Text)], body :: Text
  }
data HttpResponse = HttpResponse
  { status :: Int, headers :: [(Text, Text)], body :: Text }

data Http a where
  SendHttp :: HttpRequest -> Http (Either HttpError HttpResponse)

data Secrets a where
  GetSecret :: Text -> Secrets (Either SecretError Text)
  PutSecret :: Text -> Text -> Secrets ()

data LoginInteraction a where
  DisplayInstructions :: Text -> LoginInteraction ()

data Waiting a where
  WaitSeconds :: Int -> Waiting ()

type AcquisitionRequests payload =
  Http :+: (BlobAcquisition :+: (Secrets :+: (Waiting :+: (FileRead :+: EvidenceRead payload))))
type Acquisition payload a = Program (AcquisitionRequests payload) a
type PluginLogin a =
  Program (Http :+: (Secrets :+: (Waiting :+: LoginInteraction))) a
```

The SDK exposes the same evidence helper names in both acquisition and captured
reads. A `Member`-style class supplies injection into a request sum:

```haskell
class Member request row where
  inject :: request a -> row a

listEvidenceIds
  :: Member (EvidenceRead payload) row
  => EvidenceSnapshot payload -> Program row (Either FetchError [EvidenceId])
listEvidenceIds = request . inject . ListEvidenceIds

readEvidence
  :: Member (EvidenceRead payload) row
  => EvidenceSnapshot payload -> EvidenceId
  -> Program row (Either FetchError (Maybe (Evidence payload)))
readEvidence snapshot key = request (inject (ReadEvidence snapshot key))
```

The SDK provides compositional membership instances for the request sums. Authors
do not write depth-specific `InLeft`/`InRight` chains or generate an instance for
each acquisition row. Reusable helpers retain membership constraints; registered
entries supply concrete supported rows and data contracts under ADR 0015. The
compiler must resolve each helper's membership unambiguously. Duplicate members
are not a mechanism for selecting different handlers; explicit capability types
identify distinct operations.

Native HTTP handles TLS and UTF-8 transport. HTTP status responses remain values
for provider code to interpret; transport failures have sanitized diagnostics,
not a serialized native exception containing request details. Secret storage
failures and cancellation remain invocation failures. Validate secret names at
the host boundary using ADR 0016's existing rule. Waits require nonnegative
durations and remain cancellable. No host OAuth implementation is introduced.

Every source connector uses this one acquisition row, generated adapter and host
dispatcher. Membership helpers hide sum injections and private adapters own
protocol codecs; a fetch can
combine file, HTTP, streamed-blob, secret, waiting and evidence requests without another registration
declaration. Acquisition can save a rotated credential and wait, but cannot display
interactive instructions. Optional login uses its separate row and can guide a user
but cannot publish evidence. Absent capabilities fail compilation or protocol dispatch.
Neither row is added to captured-read methods, KB tools, validators or evolutions.

Graph acquisition honours valid `Retry-After` delays on 429/503 responses through
`WaitSeconds` before retrying the failed request. Without a usable delay it returns
an actionable retry-later error, not a tight retry loop. Cancellation interrupts
the wait and abandons acquisition without publishing a partial batch. Retry policy
belongs to the plugin; HTTP transport does not hide retries of arbitrary requests.
This follows [Graph's throttling guidance](https://learn.microsoft.com/en-us/graph/throttling).

`DisplayInstructions` is deliberate output of a selected login operation, not
generic logging of an HTTP response. The CLI writes those instructions to stderr
so `--json` stdout remains the final structured result. Routine traces follow
[ADR 0016's secret/transport omission rule](0016-connections.md#trust-and-consequences).
Provider code chooses the user-facing instructions and safe errors; token response
bodies are not echoed. [ADR 0016](0016-connections.md#authentication-belongs-to-the-integration)
owns login registration and authentication behavior.

### KB-tool read composition

For a [mandated invocation](0032-principals-and-mandates.md#grant-invocation-of-a-registered-kb-tool),
admit the checked entry before installing its handlers. Bind the caller
privately. Use the same tool row as local execution. It includes captured
evidence enumeration and reads, captured plugin methods, judgements and
model turns. A model request can transmit arguments, caller-derived data
and captured content to the configured provider.

Trust the accepted KB code to select dependencies and constrain data
disclosure. Review the entire reachable row, including branches selected
by input. Never expose a general plugin dispatcher, path, credential or
provider selector through an approved helper. The broker still checks
each request against the prepared KB. Refuse live connector calls,
acquisition, flow control, journal access, nested host tool invocation,
sinks and evolution writes. Do not return host-resolved blob locations
through the governed result. Verify denied requests with recording
handlers and no live credentials.

The initial generated `Tool a` is `Program Calls a`, where `Calls` is a closed
GADT with one typed constructor per advertised captured-read method, plus the
judgement and model-turn operations specified in [ADR 0027](0027-judgement.md)
and [ADR 0028](0028-agentic-workflows.md). Its input
and output refer to the plugin's actual Haskell types. Generated proxy functions
hide these constructors and wire codecs from authors:

```haskell
content :: Files.Instance -> ContentId -> Tool (Either FetchError Content)
```

The host resolves the named instance against the selected code/configuration,
checks its connector type and method, and lazily loads its latest captured input
on first use. It reuses that explicit input for subsequent calls to the same
instance during this tool invocation; it does not reopen the evidence store per
callback. Each method executes in the plugin's captured-read context. The first
implementation starts a method guest per call, without a plugin-process pool.

A method's declared `FetchError` remains a typed value that the helper may handle.
Not-fetched and invalid stored evidence stop the invocation
with a diagnostic naming the instance; these are not converted into catchable
method failures. Acquisition and sink requests are absent from this caller row.

Acquisition and captured reads have distinct request algebras. A KB tool may compose
`MailReads :+: CalendarReads`, but its interpreter supplies neither acquisition nor
sink handlers. Plugin read implementations likewise receive captured-store reads,
not HTTP/Secrets. Calling a read method therefore does not hide a fresh fetch in
browsing. Pure helpers can be shared by both kinds of plugin implementation.
The generated signatures and installed handler rows must agree.

### Typed dispatch

Membership-constrained helpers perform sum injections, so KB authors need not
write `InLeft` or `InRight` at each call. Use compositional membership instances
rather than generated injection boilerplate for each row.
A request interpreter for `SnapshotRead` cannot accept `ReadEmail` by type. This
does not establish an OS sandbox or prove two runtime snapshot IDs are equal.

Generated private adapters interpret guest requests via the native host's
semantic operations. A guest package cannot import the adapter implementation
as its ordinary API. No native accepted-ref capability is exported to guests.

A generated plugin-call capability is also a typed request in the **caller's**
algebra. The host routes it to a separately interpreted plugin invocation. The
plugin's implementation requirements do not become requirements available to the
caller. The generated caller proxy, plugin registration and host dispatch must be
proved together; registering a `Method PluginHost input output` does not by itself
make that method callable through the generated `Tool` interface.

On the host, the broker requires GuestExecution plus precisely the capabilities
it dispatches, not GuestCompilation. For example:

```haskell
executeAcquisition
  :: (GuestExecution :> es, EvidenceStore :> es,
      FileAcquisition :> es, HttpTransport :> es, BlobStorage :> es,
      SecretStore :> es, Waiting :> es, Failure :> es)
  => CompiledEntry -> Value -> Maybe EvidenceIndex
  -> Eff es (Either [Diagnostic] Value)
```

The acquisition workflow opens the current evidence index before entering the broker.
Its argument value is assembled from checked config and typed fetch options;
the envelope is wire data, not a value stamped with the config-only contract.
Guest evidence enumeration uses that captured index; individual reads use
EvidenceStore to decode only the selected payload under [ADR 0014](0014-evidence.md).
The broker does not reopen a newer index for each request. Publication uses the
captured fetch as its expected base.
Source edits retain the captured baseline. Selected payload reads decode against
the current plugin contract.

GuestExecution supplies both one-shot evaluation and conversational execution
(ADR 0002). The latter preserves the broker callback's effect row while the guest
continuation waits for a reply; moving process execution does not grant additional
guest capabilities or change the request protocol.

## Alternatives and consequences

Reject arbitrary `IO`, a universal untyped host RPC escape hatch, or serialisation of arbitrary Haskell continuations. Interactive resumption uses
the explicit durable-operation boundary in ADR 0030. Also reject pretending capability omission is an OS
sandbox. Host-authored adapters legitimately perform transport IO; authored
programs do not. New capabilities require a real use case and a reviewed type,
not speculative stubs for every possible integration.

## Verification

Compile ordinary composition and examples with missing required capabilities in the selected GHC guest environment.
Script host responses and test a live continuation across several requests.
Reject an unexpected capability before dispatch. Prove a captured-read method call
routes through the plugin's own context without granting acquisition capabilities
to the caller or causing a broker deadlock. ADR 0027 owns judgement-specific proofs.
