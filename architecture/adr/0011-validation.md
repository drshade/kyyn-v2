---
id: 0011
title: 'Validation checks a complete candidate, not reality'
---
# Validation checks a complete candidate, not reality

## Context

Per-fact checks are useful, but cross-record relationships and reconciliation
are central to the working KBs. Types alone cannot verify business meaning.

## Decision

Validation and examples use the complete snapshot. After validation,
[mandated reads](0032-principals-and-mandates.md) restrict the assertions
supplied to the query, coverage calculation and projection batch together.
Bind this read view to the validated source and caller. A view cannot serve
as a validated candidate or replace the full root for export or acceptance.

Keep three distinct results: structural decoding/contract errors, KB-authored
semantic diagnostics, and executable example expectations. A diagnostic has
severity, stable code, readable message, and optional assertion/field/source location.
Errors block validation; warnings remain visible without automatically rejecting
useful partial knowledge. A failed required example blocks readiness to accept.

These outcomes must retain diagnostics even when a checked value is returned:

```haskell
data Severity = Warning | Error

data Diagnostic = Diagnostic
  { severity :: Severity
  , code     :: DiagnosticCode
  , message  :: Text
  , location :: Maybe DiagnosticLocation
  }

newtype ValidationReport = ValidationReport [Diagnostic]

data CheckResult a
  = Rejected ValidationReport
  | Passed a ValidationReport
```

`DiagnosticLocation` identifies a assertion/field, source span or example, rather than
requiring callers to parse the message. `Passed` may contain warnings. These are
pure values shared with the guest SDK; they do not contain native exceptions.
Authors use `assertionLocation :: EntityId -> AttributeId -> Maybe Text -> DiagnosticLocation`
to construct `AssertionLocation entityKey attributeKey field` with an optional
field. The other cases are `SourceLocation file line column` for a one-based
source position and `ExampleLocation name`. A compiler without a structured position
leaves the diagnostic's location absent. `errorDiagnostic` constructs an error
without a location for structural/compilation failures. `checkReport` classifies
a supplied report and retains it on either result; it does not itself execute
checks or turn the supplied value into a `Validated` value.

The fixed SDK report codec carries a list of diagnostics over the JSON boundary.
Severity and locations use tagged alternatives; optional locations/fields use
the wire's None/Some form, and source coordinates use canonical integer strings.
Malformed protocol data is a decoding failure, not a semantic error report or an
empty successful report. The guest author returns `ValidationReport`; the runtime
encoder and host protocol decoder own serialization.
The optional location is deliberate: compiler messages without structured spans
remain useful diagnostics with `Nothing`, as specified in ADR 0019. Neither a
missing span nor a warning may be mistaken for a missing diagnostic.

The semantic baseline is complete-root validation against the candidate's own
schema and code. Offer per-fact functions as composition helpers and aggregate
checks. Rules needing both before and after values belong in the evolution's
fallible transformation; the root validator receives only its selected root.
Do not replace arbitrary
whole-root rules with a summary API that cannot express them.

Selected-root application operations belong to porcelain, not a CLI adapter:

```haskell
checkRootAt
  :: (RootOpening :> es, RootExecution :> es, RootStore :> es)
  => KnowledgeBase -> GitRevision -> Eff es (CheckResult (Validated Root))

inspectRootAt
  :: (RootOpening :> es, RootExecution :> es, RootStore :> es)
  => KnowledgeBase -> GitRevision
  -> Eff es (CheckResult (Validated Root, CheckedKnowledge))
```

Both open and check the explicitly selected revision. Inspection obtains the
structural browsing value only after checking succeeds, retaining warnings.
This pair is internal to porcelain. Authorise the read before exposing
any data to a surface. Render only diagnostics safe for that caller.

The authored validator consumes the **guest's complete knowledge snapshot**, with no capability
row. The native host's execution capability invokes that code on decoded data:

```haskell
-- Guest module. Root is the SDK alias for opaque Knowledge.
validate :: Root -> ValidationReport
```

Reuse the same [product](0031-typed-assertions.md) as the business
operation. For example, a KB can check the inputs of every approved
payee with one pure program, where `missingInputs` is the KB's function
from an entity and missing attributes to located error diagnostics.

```haskell
validate root = ValidationReport (runQueryOn root checks)
  where
    checks = concat <$> (approvedPayees >>= traverse checkPayee)
    checkPayee entity = do
      result <- project entity payee
      pure (either (missingInputs entity) (const []) result)
```

An unapproved supplier may lack terms. Being able to construct a
`Payee` does not itself grant approval. A rule requiring approval
to imply supplier membership is a separate KB predicate. Report a
missing attribute against the entity and stable attribute ID even
when there is no assertion. The
[local query runner](0009-capabilities.md) reads only the supplied
root. Structural errors, including malformed attribute sets, fail
before this business rule runs. Check each attribute against the
candidate vocabulary, enforce at most one value per `One` pair and reject
duplicates before set construction. Run complete validation even on a
schema-only change. A projection's success never proves membership.

On the **host**, `Root` is instead the opaque snapshot from
[ADR 0004](0004-knowledge-base.md). These selected execution constructors make
evaluation distinct from persisting or publishing its output:

```haskell
data RootExecution :: Effect where
  PrepareRoot
    :: Root -> RootExecution m (Either [Diagnostic] PreparedRoot)
  ValidateRoot
    :: PreparedRoot -> RootExecution m (Either [Diagnostic] ValidationReport)
  ExecuteQuery
    :: Caller -> ReadInput -> QueryDescriptor -> CheckedValue
    -> RootExecution m (Either [Diagnostic] QueryResult)
  ExecuteProjection
    :: ReadInput -> Text -> [EntityId]
    -> RootExecution m (Either [Diagnostic] [(EntityId, CheckedValue)])
  PrepareOutput
    :: Caller -> Root -> OutputDescriptor -> CheckedValue -> RootExecution m PreparedOutput

runRootExecution
  :: (RootStore :> es, GuestCompilation :> es,
      GuestExecution :> es, PluginPreparation :> es, ToolPreparation :> es,
      SchemaInspection :> es, DhallHandling :> es, Failure :> es)
  => GuestSources -- captured source and locked build environment
  -> Eff (RootExecution : es) a -> Eff es a
```

`PreparedRoot` is an opaque capability value containing the selected Root, its
compiled validator, registered query descriptors and named projections
with their checked descriptions, result contracts and compiled entries.
Preparation reads the captured definition once, inspects query contracts and
compiles every registered entry without executing validators or queries. It does
not load examples or mint Validated. Constructor access belongs to the porcelain
interpreter; the public capability exposes pure accessors:

```haskell
preparedRoot :: PreparedRoot -> Root
preparedQueries :: PreparedRoot -> [QueryDescriptor]
```

Compiled programs are the domain values from [ADR 0002](0002-runtime.md), not
callbacks, process handles or paths depending on a live build scope. Subsequent
validation/query operations consume this same prepared snapshot without compiling
or inspecting schemas again. Each independent root/candidate check prepares afresh;
prepared values do not depend on retained interpreter state. Compilation may reuse
artifacts under ADR 0002's content-keyed cache; schema inspection reuse is owned by
ADR 0005. Neither cache substitutes for semantic checking.

RootStore's `ReadRootDefinition`
decodes the captured manifest and extracts captured authored sources; its
`LoadRootValueForChecking` supplies the structurally checked whole-root value.
The manifest-selected validator is compiled with a generated root codec and a
fixed adapter requiring `Root -> ValidationReport`. Facts travel at runtime over
stdin, not as generated source literals. The host decodes the SDK report on stdout.
The contract already belongs to the supplied root; execution does not inspect
a new schema or read current workspace files. SDK/runtime sources are explicit
interpreter inputs, not acquired through the KB's manifest.

Preparation's `Left` means captured definition/schema/source rejection. Validation's
`Left` means its selected facts cannot be loaded. `Right report` means the validator ran, including when the
report contains semantic errors. Process failures and malformed protocol replies
remain Failure, identifying the selected validator. This operation alone does not
mint `Validated Root`: the checking function below owns that decision.
Query discovery/execution use the same captured-source boundary; output preparation
uses that boundary under ADR 0017.

Query contracts are selected through the named declarations in ADR 0008.
PrepareRoot inspects input/result contracts without executing the query;
preparedQueries exposes those descriptors without effectful rediscovery.
Use `ReadInput` internally. Validation and example checking can use
`Complete PreparedRoot`. A governed reader uses `Restricted`, which
bundles the checked vocabulary, visible knowledge and compiled bindings
from the same snapshot. The opaque `VisibleRoot` binds that input to the
host-selected KB, accepted revision and caller. The restricted input has
no full snapshot to fall back to for missing assertions.

The shared operation derives the query or renderer caller from the
same host selection as the read input. A restricted input cannot be paired
with another caller. Complete-root executable examples use a fixed
caller supplied by the example, regardless of who runs validation. This
internal check still uses the complete prepared root and grants no
public read. Test visibility separately through application operations.

ExecuteQuery resolves the root-local name in the prepared snapshot, compares those
contracts with the supplied descriptor, checks the arguments and invokes the retained
entry. The result is checked against its declared contract and accompanied by
the logical read trace from ADR 0009. Unknown names, changed contracts, invalid
arguments return diagnostics; compilation rejection belongs to preparation. Process failure, malformed
replies and a returned value violating its contract remain operational Failure.
Examples compare the checked result, not the trace.

The porcelain operation owns the split between result rows and incomplete
subjects. The raw effect gives surfaces no authority to skip validation.

```haskell
data ProjectionReport = ProjectionReport
  { results :: Either [Diagnostic] [(EntityId, CheckedValue)]
  , incomplete :: [(EntityId, NonEmpty Missing)]
  , opaqueInputs :: Natural
  }

projectionRecords
  :: (RootExecution :> es, RootStore :> es, Failure :> es)
  => PreparedRoot -> VisibleRoot -> Text
  -> Eff es (Either [Diagnostic] ProjectionReport)
```

Resolve the name against the retained catalogue of the prepared root.
Require a view derived from that exact validated root. Reject mismatched
roots, unknown names and invalid snapshots before execution. Use the same
visible assertions for the partition and the guest batch. Compute
[structural coverage](0031-typed-assertions.md#inspectable-products-on-read)
once. Partition the ordered selection into complete keys and incomplete
subjects with their missing pairs. Only the complete keys go to
`ExecuteProjection`. Return both tables together, preserving the opaque
count even when empty. With no complete keys return `Right []` for results
and skip guest invocation. A batch diagnostic occupies `results` and keeps
independent missing pairs available. The execution interpreter converts a failed
batch to its operational diagnostic in `results`. Failures before the
partition is available retain their
failure channel.

Invoke one retained guest entry for the requested projection and snapshot,
using the [snapshot query interpreter](0009-capabilities.md) and its read
trace rules. The guest applies the registered product to each requested
complete subject using `project`. Membership relies on the equivalence in
ADR 0031 and is not rescanned per subject. The guest evaluates the authored constructor and
computed reads, and encodes each result with the registered codec. Skip
incomplete subjects before running computations. Do not generate separate
authored queries or run a guest per row. Keep projection dispatch separate
from ordinary query names, even for equal text.

Check the entire reply against the requested ordered keys and the result
contract. Preserve keys independently of the result, including when two
subjects produce identical values. Unknown names are diagnostics. A missing,
extra, reordered or duplicate key, a missing input reported for a complete
key, an invalid value or a guest failure fails the batch under the query
failure rules. Never return partial success or reinterpret a failed
computation as missing data. Identify the projection name and export in batch failures.
Include the subject key whenever the failure can be attributed to a row.
Validate the ordered read trace under the query rules and discard it after
the call. No result or trace is persisted as KB data.

Effectful entry evaluation belongs to [EvolutionExecution](0010-evolutions.md),
not this snapshot-checking/query effect. It derives `After`, generates bindings,
compiles the proposed program and returns the target contract with its structurally
checked result. The application materializes that result before candidate checking.
RootExecution checks the selected snapshot; it does not invoke the evolution again.
It delegates adapter builds to [GuestCompilation](0002-runtime.md) and invocation
to GuestExecution. Their interpreters own process execution. Checking a loaded candidate compiles its checking code as needed;
loading the saved value itself does not compile or execute code.
Compiler flags and toolchain paths remain in the compilation interpreter.

EvolutionExecution compiles the evolution and its captured dependency closure
before materialization. Independent target validators and queries compile during
candidate checking through PrepareRoot, including entries the evolution never
calls. Their compilation diagnostics reject checking without erasing the saved
candidate. Before contributes schema/decoding definitions, not its unrelated
validators. ADR 0010 owns the evaluation/materialization boundary.

The root checker calls PrepareRoot before semantic/example evaluation.
It compiles the validator and every registered query and projection entry using generated typed
adapters, including queries no example invokes, without executing those entries.
Only entries selected by this root's declarations and their imports participate;
unrelated source files, drafts and archives do not. Registered plugin methods, tools, closed recipes and output renderers also belong
to this compilation gate; preparing them must not execute their effects.
The evolution entry itself is compiled at the separate evaluation boundary in
ADR 0010. Checking returns compiler diagnostics in CheckResult.Rejected.

The source input need only be structurally readable; semantic errors in its
validation report are information for review, not a prerequisite failure for
evaluation. This allows a typed transformation to repair an invalid head.
`ValidateRoot` reads the selected snapshot's
code/facts, never latest workspace files. None of these constructors can accept a root
or fetch live evidence. RootStore owns fact/config-file decoding, SchemaInspection
owns extracting query contracts, and binding generation is pure. Query execution
uses DhallHandling's structural value check for arguments/results against the
checked contract; it does not parse storage files itself. Runtime helper names
and native process protocol are owned by [runtime](0002-runtime.md) and
[wire](0007-wire.md), not repeated implementations here.
RootStore supplies the explicit whole-root checking read; the interpreter does
not smuggle filesystem callbacks into `Root` to obtain its facts.

`PrepareOutput` evaluates an output's renderer against the supplied root and returns
its typed sink input/binding as defined in [outputs](0017-outputs.md). This result
may be recomputed; it is not an approval or persistent preview object. Like query
execution it can use selected-snapshot reads, but does not invoke the sink or any
live source. The normal application wrapper requires `Validated Root`; the raw
effect input is not permission for ordinary adapters to bypass that requirement.
Output adapters/renderers and their query dependencies belong to the proposed
code compilation gate, including outputs the evolution does not execute.

Examples are current-root material, not only attachments to a pending evolution.
Under the [storage layout](0006-storage.md), they live in `root/examples/`;
authoring edits the workspace's `target/examples/`. Materialization includes them
in the candidate's CodeSnapshot, and publication installs that complete set.
Both `checkCandidate` and `checkRootAt` obtain examples through RootStore's
`ReadExamples` and execute them alongside semantic validation. Loading an accepted
root therefore retains their meaning after the authoring workspace becomes an
archive. Deleting or weakening an example is an ordinary visible root change.

Executable examples use a concrete, data-based form. An
example names a registered snapshot query, a fixed caller, typed arguments and expected
typed result. The host does not
know the query's Haskell types, so it checks these values against its descriptor:

```haskell
data Example = Example
  { name        :: String
  , query       :: QueryDescriptor
  , caller      :: Caller
  , arguments   :: CheckedValue
  , expected    :: CheckedValue
  , requirement :: ExampleRequirement
  , explanation :: Text
  }

data ExampleRequirement = Required | Illustrative

encodeExample
  :: RootStore :> es
  => Example -> Eff es (Either [Diagnostic] FileTree)
```

The author can select a caller to test a query such as `myDirectReports`
for two different managers. Default to `Anonymous` when authoring. Even
an operator or identified example supplies only data to a pure query.
It cannot launch an operation as that caller or affect the validator.

`Example` is ordinary data. EncodeExample checks its argument and expected-value
identities and shapes before producing files; two arbitrary `CheckedValue`s are
not sufficient. Loading checks the recorded identities before decoding either
value against the current query contract. `QueryDescriptor`, owned by
[authoring](0008-authoring.md), admits only selected-snapshot reads and pure
calculation. The example has no saved answer from a different root smuggled in
as a result of running it. Evaluation always receives the explicit target root:

```haskell
checkExample
  :: RootExecution :> es
  => PreparedRoot -> Example -> Eff es ValidationReport

checkRoot
  :: (RootStore :> es, RootExecution :> es)
  => Root -> Eff es (CheckResult (Validated Root))

checkCandidate
  :: (RootStore :> es, RootExecution :> es)
  => Candidate Root
  -> Eff es (CheckResult (Candidate (Validated Root)))

```

`checkRoot` is composition of RootStore and RootExecution, not a
new effect or IO interpreter. It prepares code and query contracts, loads examples
using the prepared descriptors, runs the validator and checks every example against
that same prepared root.
Errors reject; warnings remain attached to a returned Validated value. Runtime
Failure propagates unchanged. A root with no examples still requires code and
semantic checking. `checkCandidate` composes this checker, preserving context and
report and wrapping only the returned Validated payload. `checkRootAt`, defined
above, adds RootOpening to load the explicit accepted revision before checking.

`checkExample` uses `ExecuteQuery`, not another effect. That operation resolves
the named query in the supplied root, checks arguments and checks the response
contract. Its prepared-root input admits candidate checking, not an implicit relaxation
of ordinary query/browsing requirements. Required mismatches are errors;
illustrative mismatches remain visible warnings. Compare values using their
contract's exact structural/semantic equality, not floating-point coercion or
source spelling. The current supported wire subset has canonical scalar values,
so equality is structural Value equality: object key order is irrelevant, list
order remains significant. Only a well-formed illustrative result mismatch is a
warning; malformed example files, missing queries, incompatible contracts and
execution rejection remain errors regardless of that label. A small named query
can expose the one amount a person wants to
test; no field-selector/assertion language is required. Agents may additionally
author code-based checks in the ordinary validator.

Checking examples is allowed on structurally readable candidates before they earn
`Validated`; ordinary browsing still requires validation. Incompatible query
contracts after schema migration produce actionable diagnostics, not silent skips.
Persist the example's argument/result values. Metadata records its name, query, caller,
requirement and explanation. Decode arguments and expected results against the
selected query's current contracts; a decode failure identifies the example.
An example whose values decode remains usable after documentation or metadata
edits. Authors repair values that do not decode under a changed query type.
`checkCandidate` compiles the candidate's checking code, runs semantic checks and
examples, and returns the same context and fixed
evolution report with its validated payload. It does not infer supporting evidence
from validator reads or rewrite the author's rationale. A passing validator does
not prove the declared explanation or evidence justified the change.
Its `Rejected` result reports checking-code compilation, semantic and example
failures, including incompatible example contracts. Editing the proposed code
requires a fresh capture and evaluation before checking the new result.
`checkRootAt` pins an explicit accepted revision
at the call site and admits failure of an unknown ordinary Git commit. A failing
validator therefore does not manufacture `Validated Root` or erase its report.
Callers obtain a local revision through Git's explicit `ResolveRevision`, or
use the revision already recorded in Before. For repair, use `LoadRootAt` instead
of requiring a successful `checkRootAt`. The preview application retains
the source's validation report alongside the evaluation/checking outcome;
source errors do not earn validation
and do not by themselves reject the repair. Actual runtime failure remains Failure.

Capture source/configuration, dependencies and supporting input files before entry
evaluation. The workspace's `evolution` binding selects its helper and binds its
arguments in source (ADR 0010), not in a separate invocation manifest.
Tools and closed-recipe flows may gather inputs through their declared capabilities;
the evolution entry itself is pure and receives captured inputs as values (ADR 0010). Candidate checks use
only the materialized result and captured checking inputs, never fresh acquisition
or rerunning the evolution entry. Time-dependent checks take a declared as-of
value; no hidden “now”. Checks apply to the actual evaluated
result and the schema, validators, examples, dependencies and inputs used to
produce/check it. Editing any of them or rebasing `Before` requires evaluation,
checks and diffs to be rerun; an earlier preview is not the revised result.
No separate sealing/approval protocol is required. Show edits to checks/examples
beside fact/report changes, especially removed checks. Passing the newly relaxed
validator is not evidence that the old intended rule survived.
Plugin configuration receives structural checking and any advertised pure
`validateConfig` checks as part of checking the selected root's config files.
This imports/calls the pure validation function through generated code, not an
effectful health method or secret lookup. Missing local credentials therefore do
not make a structurally/semantically valid configuration invalid on a fresh clone.

## Alternatives and consequences

Reject compile-all-facts validation and Bool-only reports. Start with complete
validation on each explicit check or load for validated use, without a validation
cache or per-fact invalidation mechanism. A `Validated Root` describes a fixed
snapshot, not a request lifetime. Code already holding that value may use it
across calls or requests without rechecking; it does not thereby describe a newer
head. This permits ordinary value reuse, not a requirement to retain roots or
build a cache, head watcher or invalidation service. Saved reports support inspection, not
skipping checks on a subsequent load. Measure whole-root cost honestly before
changing this baseline. Per-fact composition helpers do not imply incrementality.

## Verification

Fixtures cover dangling references, impossible durations, warning-only uncertainty,
empty roots, changed validators and aggregate discrepancies. A deletion that
passes structural checking can still fail an example. Loading a root for validated
use runs its checks, including when an earlier report exists for that revision.
Test that a compile error in an unused proposed validator or query rejects candidate
checking, while broken unrelated drafts/archives do not
enter that build. Test source validation errors remaining visible during a
successful repair, with candidate failures still blocking acceptance.
