---
id: 0010
title: 'Target-owned evolutions over stored snapshots'
---
# Target-owned evolutions over stored snapshots

## Context

Assertions, schema, recipe state and executable meaning change together. A migration
must be able to repair readable data even when the old application cannot compile
under the target compiler or dependencies. Requiring old recipe implementations
merely to recover their saved-state types couples migration to obsolete code.

## Decision

### One target application

An evolution compiles the complete target application and its migration helpers
under the target `flake.nix` and `flake.lock`. It does not compile the accepted
application, import its schema, discover its old flow signatures or rebuild its
old dependencies. The input is a fixed snapshot of stored data and source.
For Git-backed authoring the host reads that snapshot at the selected revision.
The input requires no historical Haskell Root type.

The host supplies a structurally checked snapshot at runtime. Assertions,
recipe state, evidence and secrets do not become Nix compilation inputs. The
target schema, codecs, generated handles and entry adapters remain compiler-owned
under ADRs 0002 and 0005.

Live module names describe their responsibilities, for example `Training.Schema`.
There is no requirement to rename a live module when its definition changes, and
no Before/After source namespace or versioned-schema coexistence rule. Optional
old-shaped input declarations live in `change/Input/`; they compile as current
migration helpers, not as a copy of the old application. Ordinary module-name
uniqueness still applies within the target-plus-helper build.

### Stored snapshot and decoding views

The host reads the complete [assertion file](0006-storage.md#materialising-attributes)
and recipe definitions and state. Check structural encoding and uniqueness,
recipe-definition structure and state presence. An empty set is distinct
from missing data. At this boundary neither an old application nor its
vocabulary is required. Multiple distinct values for one pair are readable
before the target decides cardinality.

A migration helper selects a strict decoding view for existing values.
Require exact fields, tags and scalar codecs. Never coerce, project away
unknown fields or default missing values. The stored form identifies the
individual assertions, not a historical nominal type or all possible cases.
An empty value set proves nothing about the old declaration.

ADR 0014 owns recipe state declarations and current-type decoding.

All retained assertions and recipe states must eventually decode under the
complete target application and pass its normal validation. Untouched data does
not bypass that check. Semantic repairs may start from structurally readable but
business-invalid data; there is no prerequisite run of the old validator.

### Preparation followed by typed edits

The public guest entry uses an opaque `Root` holding `Knowledge` and the
selected attribute descriptors. Only the assertions are persisted as data.
In the combinators below `root` relates the preparation, target edits,
recipe state wrapper and result to the same snapshot type. `Edit` also
focuses on smaller values or the whole `KnowledgeBase root`. These
parameters do not call for a KB-specific product. Both phases are
pure, fallible SDK computations. Preparation works on stored data; typed edits
work on the resulting target value. A preparation cannot be inserted after typed
editing has begun.

```haskell
data Rationale = Rationale
  { explanation :: Text, evidence :: [EvidenceRef] }
data EvolutionFailure = EvolutionFailure [Diagnostic]

data Preparation root a       -- pure Monad over the working stored snapshot
-- Constructors and raw document mutation are not public.
data TargetEdits root         -- ordered Semigroup/Monoid of target steps
data Evolution root          -- one preparation followed by target edits

prepare :: Preparation root () -> TargetEdits root -> Evolution root
prepareWith :: Preparation root a -> (a -> TargetEdits root) -> Evolution root
withSources :: [Declaration] -> Preparation root a -> Preparation root a
step :: Rationale -> [Declaration] -> Edit (KnowledgeBase root) () -> TargetEdits root
edit :: Rationale -> Edit (KnowledgeBase root) () -> TargetEdits root
edit why = step why []
declare :: Rationale -> [Declaration] -> TargetEdits root
identityEvolution :: Evolution root
-- identityEvolution = prepare (pure ()) mempty

type Edit root = StateT root (Either EvolutionFailure)
```

`Preparation` has ordinary `do` sequencing and failure propagation. Each mutation
below supplies its own rationale. Reads do not fabricate change observations.
`TargetEdits` composition uses `(<>)`, retaining step order and rationale; `mempty`
is an empty sequence. The generated `Kyyn.Workspace.Evolution` facade specializes
these operations to the target Root and supplies private encoding bindings.
Authors do not construct host values, encode Dhall or write protocol wrappers.

For example, convert a text attribute into a typed business value
under the same stable ID. Here the declaration changes in place and the
manifest still selects the same export.

```haskell
evolution :: Evolution Root
evolution = prepare
  (withSources [Modify (Module "Training.Schema")] $
    migrateAttribute (Rationale "Distinguish payment terms." [])
      "terms" Attributes.paymentTerms convert)
  mempty

convert :: EntityId -> [Text] -> Either EvolutionFailure [PaymentTerms]
convert _ = traverse parseTerms
```

A same-shape or code-only change uses `prepare (pure ())`. Corrections
use `edit` and typed assertion operations. Source/dependency changes still
re-decode every retained value and run target validation, even with no assertion diff.

### One rationale per authored step

The workspace explanation describes the whole proposal. Each authored step gives
one reason, its evidence references and the work justified by that reason.
Step position identifies the group within the captured evolution. Equal prose or
citations never merge steps. Use separate steps when the reasons differ.

There are two ways to express work. An operation that already changes typed
state is its own instruction. A change authored in the target tree has a
declaration of intended scope. Both can belong to the same step:

```haskell
evolution = prepare (pure ()) $
  step (Rationale "Ask owners about promises without access dates" citations)
    [ Add (Query "missingAccessDates"), Add (Module "Review") ]
    (createInteractiveRecipe (RecipeId "weeklyReview") Review.weeklyReview)
  <> declare (Rationale "Show outstanding promises to Support" [])
    [Add (View "outstanding"), Add (Page "views/outstanding.html")]
```

Here the first step registers a query, supplies its implementation and a flow
in one module, and creates a recipe. The recipe and its initial state come from
the observed edit. A second `Add Recipe` would duplicate that instruction.
One edit may create several recipes or change multiple records. The same rule
covers updates, removal, recipe state and assertions. A registration
alone can use `prepare (pure ()) (declare why [Add (Query name)])` when its
implementation already exists. `identityEvolution` declares no target changes.

`declare why ds` requires a nonempty list and otherwise behaves like
`step why ds (pure ())`. In preparation, `withSources ds action` adds declarations
to the one mutation observed inside the action, keeping its rationale, result
and data boundaries. Reject empty declarations or zero or multiple mutations
with a located diagnostic. This also covers a `migrateRecipe` changing its
flow module. Reads do not count as mutations.

Declarations describe the complete target relative to the base. They never
sequence file installation between edits. All steps see the same compiled
target. Preparation still runs before projection and retains a rationale per
mutation. Recipe-based and frozen proposals keep their restricted operations
and cannot declare target changes. Running a flow, fetching evidence and
publishing an output are separate from changing their definitions.

### Checking semantic scope

```haskell
data Declaration = Add Subject | Modify Subject | Remove Subject
data Subject
  = Query Text | Tool Text | View Text | Output Text
  | AttributeBinding Text | ProjectionBinding Text | MetadataBinding | ValidatorBinding | ModelConfiguration
  | PluginPackage Text | PluginConfiguration Text
  | Module Text | Page RelativePath | Example Text
  | BuildDefinition | DependencyLock | SupportingFile RelativePath
  | DefinitionSource | MandateBinding | Manifesto

checkScope :: DhallHandling :> es
           => FileTree -> FileTree -> [[Declaration]]
           -> Eff es (Either [Diagnostic] ScopeReport)
data ScopeReport = ScopeReport
  { claims :: [[Declaration]]  -- aligned with all step positions
  , observed :: [SourceEffect] -- each actual subject once, even when unclaimed
  }
data SourceEffect = SourceEffect Declaration (NonEmpty RelativePath)
                  | PackageEffect Declaration  -- PluginPackage, references report.plugins
scopeProblems :: ScopeReport -> [Diagnostic]
```

The host compares the captured base code and target independently of the
declarations. Each observed operation must match one claim, except that
distinct steps may share a module, page or supporting file by claiming the
same operation on it. Display its single diff from every claiming step.
No hunk ownership is inferred. Flag missing, stale, conflicting and incorrect
operations, duplicates within a step and repeated claims on exclusive subjects.
Identify the subject, path and relevant step positions. Renames are removal and addition. A valid scope
is a condition of checking, independent of the advisory commit preview.

- Compare attribute registrations by qualified export, e.g.
  `Add (AttributeBinding "Schema.roles")`. A renamed export requires
  removal and addition even when its stored ID survives. A change to a
  declaration inside a module requires the module claim. Host scope
  checking never evaluates the old module to infer semantic changes.
  Compare projection registrations by public name (`ProjectionBinding`).
  Changing the implementation export under that name is a modification.
  Compare the optional [policy](0032-principals-and-mandates.md) as
  `MandateBinding`. Claim installation with `Add`, a change of export with
  `Modify` and removal with `Remove`. Claim module edits separately.
  Compare the optional `manifesto` by its decoded Text. Use `Add Manifesto`,
  `Modify Manifesto` or `Remove Manifesto` independently of other edits.
  Compare other decoded `kb.dhall` registrations by kind and name and singleton
  settings by role, including views and model settings. For example, adding a
  query and changing the model in the same file requires both declarations.
  Show the full file diff once, linked from both effects. Use
  `Modify DefinitionSource` for a source-only rewrite with equal declarations
  (including registration order alone). It is stale alongside a semantic change or when the bytes are equal.
- A module is identified by its source path (base for removal) relative to the source
  root, expressed as a module name. Compare its bytes independently of any
  registrations. Do not infer which callers changed behaviour. Pages have their own paths.
  Group an example or vendored plugin package by its owning name, retaining
  every changed path and plugin origin. The existing report plugin list
  alone records package origins and paths. Resolve each package reference
  against exactly one entry by name and derive the operation from presence
  before and after. Reject dangling or duplicate entries and inconsistent
  operations. Configuration is scoped to the named
  plugin, separate from its package. Show all changed instance settings.
- Classify build inputs and lock changes separately. Use an exact supporting
  file path only for otherwise unclassified authored files. Cover every authored
  target path, excluding workspace helpers in `change/` and `notes/`.
  Formatting of materialized data, file modes, generated
  bindings and the retained workspace do not require author declarations.

Compare definitions using host-readable data, without compiling the old
application. If a definition cannot be decoded, report the side and path;
never substitute an empty definition. An unreadable base definition requires
correction on disk and a commit by the trusted local operator before it
can serve as a base. Scope comparison and migration require no base build.
[Governed authorisation](0032-principals-and-mandates.md) separately builds
the accepted policy. Explicit local recovery skips that policy build.
If the proposed program cannot compile, the live diff still exists but its
declarations are unavailable. This check verifies the scope claimed by a
proposal; it cannot protect the build or certify the author's motivation.

### Attribute preparation

```haskell
readAttributeValues
  :: Contract a => Text -> Preparation root [(EntityId,a)]
migrateAttribute
  :: Contract a => Rationale -> Text -> Attribute c b
  -> (EntityId -> [a] -> Either EvolutionFailure [b])
  -> Preparation root ()
removeAttribute :: Rationale -> Text -> Preparation root ()
```

Source names are stored attribute IDs. Check the text as for an
`AttributeId` and read the working snapshot after preceding operations.
Group by entity in ascending ID order, with values in canonical
assertion order. Decode every matching value with the authored input
view. A missing ID reads as empty. There is no stored empty declaration.
Migration calls the conversion once per nonempty group and replaces the
source assertions with its checked output for the same entity. Empty
output withdraws that group. Reject duplicate outputs, a second value
for `One`, or a populated different destination. In-place conversion is
allowed. A conversion of an empty source does nothing. Removal withdraws
all matching assertions and refuses an empty selection. Use a source
declaration alone to retire an unused binding.

For a split, merge or identity change, use `prepareWith` to read
inputs, withdraw obsolete attributes in preparation and construct typed
edits using the captured inputs. Changing `Many` to `One` with competing values requires an explicit
selection or combination. Never silently keep the first value. When
existing assertions already satisfy a changed schema, record the source
change alone. Newly declared attributes start without assertions. Reject
any remaining undeclared ID at target projection.

### Recipe preparation

Preparation can replace a definition and transform its state without inspecting
or executing the old flow. Definition handles and target state types come only
from target/helper source. Ordinary typed creation/removal/update after preparation
remain owned by ADR 0014. `migrateRecipe` converts stored input into the target
shape; `updateRecipe` operates target-to-target after that boundary.

```haskell
readRecipeState :: Contract input => RecipeId -> Preparation root input
migrateRecipe
  :: Contract input
  => Rationale -> RecipeId -> RecipeDefinition output
  -> (input -> Either EvolutionFailure output) -> Preparation root ()
retireRecipe :: Rationale -> RecipeId -> Preparation root ()
```

Migration and retirement require an existing recipe and state. Migration strictly
decodes the stored state as `input`, applies the conversion, and installs the
new definition and encoded state together under the same recipe ID. The output
codec is carried by the generated `RecipeDefinition output`. An identity state
conversion can replace only a flow reference or instructions. Retirement removes
the definition and state explicitly and reports both.

Unmentioned definitions and state are preserved. Before typed edits begin, every
remaining definition resolves in the target and its saved state strictly decodes
under that definition's target contract. A preserved obsolete flow reference is
a diagnostic, not a request to compile old code or reset state. A missing or
malformed state is an input error even when an author intended retirement; direct
explicit storage repair remains possible under the architectural principles.

### Typed target editing

After preparation, assemble the target Root using target metadata and decode
all recipe states against target definitions. This is a structural boundary, not
premature business validation; typed edits can repair remaining business errors.
Do not substitute the author-selected input types for this target check.

```haskell
refuse :: [Diagnostic] -> Edit root a
```

The [attribute edits](0031-typed-assertions.md#write-through-evolutions)
focus on the target knowledge. The same operations work unchanged
inside a recipe's `editAssertions`. Use `zoom assertions` once for a
group of such operations in an ad hoc step. The enclosing step edits
`KnowledgeBase Root`. For example, with `acme :: EntityId`:

```haskell
approve :: TargetEdits Root
approve = edit (Rationale "Approve Acme under the signed agreement." []) $
  zoom assertions $ do
    assert acme Attributes.paymentTerms Net30
    assert acme Attributes.roles ApprovedPayee
```

A step changing source as well uses `step` with its declarations and
the same focused edit. Recipe assertion edits use `editAssertions` directly and
retain the prohibition on source changes. No attribute operation edits
the accepted root.

Attach the rationale to the step. The set remains opaque to authors.
Any failed phase returns no candidate or partial successful result. After all
edits, perform full target validation and the existing example/recipe/plugin
checks before a candidate is eligible for acceptance.

### Pure evolution execution

Preparation and edits request no host/plugin/model effects. Investigation remains
separate authoring work. The host supplies an explicit stored snapshot to the
private adapter and receives the resulting target value and observations.

```haskell
data StoredSnapshot -- structurally checked assertions and recipe documents
-- Host type: storage structure, not an old Haskell contract or a filesystem handle.
data EvolutionOutput root  -- target KnowledgeBase plus ordered observations

evaluateEvolution
  :: Evolution root -> StoredSnapshot
  -> Either EvolutionFailure (EvolutionOutput root)
```

The generated adapter transports stored structural types/values through the
existing framed protocol. The SDK's snapshot representation is private and has
no filesystem capability. The host materializes/validates the returned target
using the independently inspected target description. Host and guest types remain
separate implementations of that protocol, not linked KB Haskell types.

### Observation and report contract

The SDK records an ordered observation for each preparation mutation and each
typed edit. Each contains its rationale and complete structural data at its
input/output boundary. Read-only helper values have no observation.
Compare exact assertion sets, recipe definitions and typed state,
ignoring Dhall formatting and comments.
It never equates two values merely because their rendered text looks similar.

The host checks the entire chain: first input equals the independently captured
stored snapshot; adjacent boundaries agree; the target-projection boundary equals
the checked result of assembling the target from prepared data; and the final
boundary equals the candidate's encoded material. An empty authored sequence is
valid only when no data change occurred beyond the explicit target projection
rules below. A missing boundary, duplicate identity or inconsistent final value
is a rejection, not a successful candidate with an inferred rationale.

Target projection checks all prepared assertions under the target
vocabulary. It may not silently change a triple. A new unused attribute
or compatible union extension produces no assertion diff. Preserve a
system-labelled observation with the workspace explanation for any
recipe representation change caused by target decoding and encoding.

```haskell
data StepOrigin = Authored | TargetProjection

data SnapshotStep = SnapshotStep StepOrigin Rationale [SnapshotChange]
data AssertionChange = Withdrawn Assertion | Asserted Assertion
data SnapshotChange
  = KnowledgeChange AssertionChange
  | SnapshotRecipeChange RecipeId (Maybe RecordedRecipe) (Maybe RecordedRecipe)
data RecordedRecipe = RecordedRecipe RecipeDefinition RecordedValue

data EvolutionReport = EvolutionReport [PluginChange] [SnapshotStep] ScopeReport [SourceDelta]

data SourceDelta
  = Added RelativePath ByteString
  | Modified RelativePath ByteString ByteString  -- before, after
  | Removed RelativePath ByteString
```

For each step the host computes withdrawals as input minus output,
then additions as output minus input, each in canonical storage order.
Emit one `KnowledgeChange` per triple. Encode the complete canonical
triple as JSON text in the Dhall report, using ADR 0006's row codec
without the LF. Check it on read. Keeping one self-contained report
avoids a second file whose entries must remain aligned to steps.
Accept the extra escaping on disk. Inspection renders decoded values. Neither cardinality nor an old
declaration is needed to interpret a withdrawal. A replacement appears
as a withdrawal and addition, and retiring an attribute keeps its
withdrawals inspectable. Compare each recipe independently by ID with
its complete before and after definitions and state, retaining a missing
side for creation or deletion.

A change cancelled inside a step has no net assertion change. Preserve
the step and its rationale. Keep changes across separate steps even
when they cancel. Removing withdrawals and adding assertions to that
step's input must produce its exact output set. Reversing the delta
recovers its input only when starting from that output. This property
does not establish ancestry or authorise replay over a divergent set.

Before records retain storage shape/value, not a fabricated old RootContract.
The target contract is independently inspected and checked; decoded input views
may be labelled by their selected type but never replace the raw baseline. Code,
metadata, lock and configuration changes are attributed through source effects
and remain visible in the complete workspace comparison.
Unchanged assertions are not relabelled as changes merely because the
target Haskell module name changed. Historical semantic metadata cannot be
recovered without old code and is not manufactured for the report.

Reports can retain whole boundary values during checking. Archive
only changed assertions and changed recipes in the step differences.
Retain recipe values using a report-local union over inferred shapes.
No incremental-memory or archive-size
promise is made. Measure these costs rather than adding a history database or
reconstruction service. A report proves data continuity and captures declared
rationale; it does not prove that a rationale or evidence citation is true.

### Host capture, workspace and candidate

```haskell
newtype Before = Before GitRevision
data WorkspaceManifest = WorkspaceManifest
  { proposedBy, acceptedBy :: Maybe LocalCaller
  , beforeRevision :: GitRevision, name, explanation :: String
  , state :: EvolutionState, kind :: EvolutionKind }
data WorkspaceSnapshot = WorkspaceSnapshot WorkspaceManifest FileTree FileTree FileTree
data EvolutionContext = EvolutionContext KnowledgeBase EvolutionId Before WorkspaceSnapshot
data CapturedEvolution = CapturedEvolution EvolutionContext StoredSnapshot FileTree
data Candidate result = Candidate
  { context :: EvolutionContext, report :: EvolutionReport, value :: result }

data EvolutionExecution :: Effect where
  EvaluateEvolution
    :: CapturedEvolution
    -> EvolutionExecution m (Either PreviewRejection EvaluatedEvolution)
```

Preparation captures the workspace, reads its base revision's data through the
storage checks above, and inspects the target. It does not read the base as a
validated executable Root. Discovery inspects target schema/generated bindings
without compiling an unfinished `change/Evolution.hs`; it does not evaluate the
evolution, load assertions or run validation. The implementation effects stay beneath
the porcelain boundary in ADR 0003.

```text
evolutions/<id>/
  manifest.dhall   base, name, explanation, kind, lifecycle, originator and acceptor when applicable
  target/          complete proposed code/configuration/examples for root/
  change/          Evolution.hs and optional Input/ helpers, or frozen assertion data
  notes/           the author's working notes, excluded from evaluation inputs
  result.dhall     accepted report, including scope and source differences
```

There is no copied `before/` source tree. Creation copies accepted code/configuration
and examples to target, without building the old application. Target is a complete
replacement subtree for code; removing a target file proposes deletion. Assertion and
recipe material is produced through the evolution, not through parallel editable
`target/assertions.jsonl`, `target/recipes` or `target/recipes.dhall` overrides. Snapshot data
preservation is not an overlay rule for source publication. Change helpers are
archived, not installed into the accepted root.

For a governed principal, check `createEvolutions` before opening a
workspace or resubmitting a revision. Acceptance of an unchanged proposal
uses the separate grant in [ADR 0012](0012-acceptance.md).

The local host records the assertion-only principal in `AssertionOnly`
and an explicit caller on other proposals in `proposedBy`. Use `originator`
to read either form. An accepted workspace records the explicit acceptor
in `acceptedBy`. Inspection uses the saved capture for a saved report and
the retained manifest for accepted history. These identities describe the
proposal and carry no authority on a later invocation.

Capture the governed originator (acting context and delegation reference)
or explicit local operator mode with the proposal inputs in the workspace
manifest. Copy this provenance into the checked candidate. A changed input
or rebase invalidates the capture. The principal submitting the revised
proposal becomes its originator and must cover the entire revision.
Unchanged rechecking and review preserve the original capture. The host
supplies provenance independently of user-editable rationale. Re-establish
delegated authority at acceptance. Stored identity is never a credential.
Omit provenance for ordinary ungoverned use without an identity. A
governed proposal missing its capture must be resubmitted.

When a recipe or flow uses its caller to construct proposal values, freeze
the values and retain the initiating identity as provenance. A reviewer
or acceptor never substitutes their identity into the computation.
An open recipe guides an external agent. Its individual invocations use
their own current binding. The authored edits remain pure and receive
no ambient caller during checking, replay or acceptance.

A candidate owns one explicit KB/base context, the captured target/change inputs,
the fixed report and the validated target result. It is a snapshot, not a live
worktree or executable closure. Checking, examples and acceptance use this same
result. Evaluation returns `Candidate Root`; normal checking produces
`Candidate (Validated Root)` for ADR 0012. Acceptance does not silently rerun the migration. Capture comparison
includes base, kind, captured originator and delegation reference,
name/explanation and exact evaluation-input paths and bytes including
any frozen data. The accepting actor is added only at publication.
Lifecycle readiness and notes are excluded. Actual edits invalidate the
saved result even if an external editor left the Ready label unchanged.

Domain-view authoring preview under [ADR 0018](0018-surfaces.md#accepted-snapshots-and-live-draft-pages)
is a separate read-only use: it may serve live `target/views/` files before checks
succeed. Its query freshness comparison may ignore those view files while still
requiring every other evaluation input to match the checked candidate. That does
not update, validate or replace the candidate's captured source. Acceptance keeps
the complete comparison above, including view files; a page edit therefore needs
a new check before acceptance even though browser preview needs only a refresh.

### Optional input-type scaffolding

`evolution new --input-types` emits editable decoding declarations under
`change/Input/` from the selected stored snapshot. It is optional assistance,
not required for creation, checking or migration. Normal creation performs no
old code inspection. The scaffold also uses stored structure, never old application
imports, helpers, validators, plugins or custom deriving dependencies.

Inspect every value of an attribute. Emit carriers only for observed
compatible structures. Include the observed union cases without claiming
exhaustiveness. Empty lists and absent optionals alone provide no element
type. Diagnose insufficient evidence and ask for an authored view. No
declaration can be recovered for an attribute with no assertions.

Unsupported, heterogeneous or unrepresentable shapes produce precise diagnostics;
no partial invented schema or implicit old build is substituted. A failed flagged
creation publishes no partial workspace; ordinary creation without the flag
remains available. Never overwrite authored helpers on rebase. Regeneration is
explicit and writes only with the author's requested replacement; the base
revision identifies what the scaffold was derived from.

### Ad hoc, assertion-only and recipe-based authoring

```haskell
data EvolutionKind = AdHoc | AssertionOnly Principal | RecipeBased RecipeId

data RecipeEvolution root state
data RecipeEdit root state a
recipeEdit :: Rationale -> RecipeEdit root state () -> RecipeEvolution root state
editAssertions :: Edit root a -> RecipeEdit root state a
getRecipeState :: RecipeEdit root state state
putRecipeState :: state -> RecipeEdit root state ()
modifyRecipeState :: (state -> state) -> RecipeEdit root state ()
instance Semigroup (RecipeEvolution root state)
instance Monoid (RecipeEvolution root state)
```

`AssertionOnly principal` captures the direct submitting principal. It carries a nonempty sequence of steps with rationale and
[generated RootEdit data](0028-agentic-workflows.md#describe-assertion-edits-as-data)
in `change/proposal.dhall`. No recipe or authored transformation is
required. Reject any other change input or changed target. Use the fixed
generated adapter for the accepted vocabulary to apply these edits in
order. Preserve all code, configuration, examples, recipe definitions
and state. Emit ordinary assertion step differences, empty claims and
an empty source diff. Check the original requested edits as well as
their effects under [ADR 0032](0032-principals-and-mandates.md).

Like `TargetEdits`, `RecipeEvolution` composes ordered steps with `(<>)` and uses
`mempty` for an empty sequence, preserving each step's rationale.

Ad hoc work can migrate data, change source/configuration and create/update/remove
recipes. Recipe-based work selects one existing recipe and preserves domain schema,
source/configuration and all recipe definitions/state types. It changes domain
assertions and that recipe's state, preserving all other state. These are checked
artifact constraints, not a conclusion from equal Haskell types alone.

For recipe runs the selected current application is intentionally compiled and
executed under ADR 0028; this is not compilation of an obsolete application for
migration. The selected current state is decoded normally. Open-agent and closed
recipes both use one recipe-based workspace per run, the same report checks and
the same conditional acceptance. Frozen proposals are pure checked input; checking
or acceptance never repeats model/provider effects. A schema or state-type change
requires ad hoc preparation rather than a special recipe-run migration path.

## Updating the base before acceptance

A rebase selects a new immutable revision, reloads its stored data and invalidates
the candidate. It does not regenerate or overwrite migration helpers, synthesize
new defaults or silently merge target source. Authors reconcile target/change code
and rerun checks. Acceptance never replaces the checked base with newer data.
Two independently checked evolutions cannot both publish against the same old
head after one advances it; ADR 0012 owns the conditional publication.

## Composition and lifecycle

Persist only Draft, Ready and Accepted. Ready expresses intent to submit, not
successful validation. Checking/evaluation alone never accepts. Acceptance requires
Ready, a valid saved candidate, matching captured inputs and the expected current
head. Notes and readiness changes do not invalidate unchanged evaluation inputs;
source/base/configuration changes do. New work uses a new workspace.
An accepted workspace cannot return to Draft. Owners choose which accepted
records to retain and may correct their representation directly. There is no watcher, approval token, scheduler or
persisted Stale state.

## Declared rationale and record history

The guest returns declarations on the corresponding preparation or target
observations. The host checks scope and snapshot continuity independently.
A declaration-only step has equal data boundaries and verified source effects.
Projection and recipe-based observations carry empty declaration lists.
Projection remains system-labelled even when its explanation equals an
authored rationale. Keep the ordered report, including empty steps, through
check and publication. Rebase requires fresh checking against its new
base. Editing declarations changes captured inputs just like editing an action.
A successful comparison returns both lists even for a mismatch. Save that
candidate before validation. Derive scope problems from claims and observations
on every validation, including acceptance. Report unclaimed actual changes
separately and mark unmatched claims on their steps. Any discrepancy blocks
acceptance. An inability to construct the comparison (e.g. unreadable input)
is an evaluation failure; do not replace the previous candidate.

### A self-contained evolution report

Use one current report contract for candidates and accepted results. Scope is
required. Align the claims with every step and check the correspondence between
observed subjects, plugin references and changed paths. A recipe run carries
empty claims at each position and an empty source diff.

Capture a single delta per changed authored path from the same trees used for
scope comparison. Include deletions and vendored plugin files. Record exact
bytes as base64 text in Dhall, once per side, even if several steps cite the
same path. This duplicates changed after-values in the retained target, but
keeps the comparison readable if the target is edited later. Measure that
cost for package upgrades and lock changes. The report itself is editable
evidence. It cannot certify its own authenticity.

Keep intermediate changes even if the final values cancel. Preserve no-op
rationales and references to unavailable evidence. The host archives the report
with the captured target, transformation and base selection under ADR 0012.
Inspection of a retained report requires only that report under the current
contract. It never requires a parent, Git object, guest build or run recording.

### Retention and unreadable reports

The materialised root is authoritative. Opening, validating and evolving it
must work with all, some or none of the past reports, even with unreadable
reports left in place indefinitely. This applies to history only. An invalid
candidate cannot be accepted.

When a requested report is missing or fails the current contract, identify the
evolution, path and specific failure. Keep the error local to that record.
Return readable results alongside diagnostics for history scans. State that
the result is incomplete even if no readable record matched. An absent
evolution directory alone establishes nothing about earlier history.

The owner or agent decides whether to correct, truncate or leave history
alone. Kyyn neither rewrites reports nor supplies defaults, historical
decoders or a repair operation. An empty comparison asserts that the checked
sources were equal. Never substitute it for unknown changes or invent prior
claims. A later change to the contract can make retained reports unreadable
again. The same rule applies.

Look up changes by attribute ID and entity. Preserve step order within each
report. Identity changes imply no lineage. A gap or a direct edit cannot be
explained by borrowing an adjacent rationale. Reading a report and compiling
a retained transformation are independent operations. A frozen proposal
carries the edits needed by the transformation independently of the workflow
that produced them.

## Alternatives and verification

Reject compiling old recipes to discover state types, copying old application
source as a migration prerequisite, a historical-contract registry and a parallel
raw-filesystem editing API. Migration input records are normal editable source;
they are not permanent compatibility readers in the accepted application.

A host-readable manifest of claims would permit checking before compilation,
but would split declarations from the operations and rationales that justify
them. Keep them together in the guest and expose raw source diffs before
evaluation. Coverage establishes acknowledgement, not prior intent.

Verify a query-only registration with unchanged data, then add an undeclared
model change in the same file. Check deletion, duplicate claims, a source-only
rewrite, plugin updates and a shared module separately. Combine a declaration
and multiple interactive recipe creations under one rationale. Verify the
recorded order, evidence, before/after values and linked paths across CLI,
Web and archive. Repeat with identical rationale text on separate steps and
a later edit reversing an earlier one. Check a recipe run's empty scope,
shared module claims, one migration with a module change, a saved mismatch
that cannot be accepted, invalid report diagnostics and plugin links.
Copy a retained evolution without Git, neighbouring records or local caches.
Verify its explanations, deleted source bytes, binary package changes and
intermediate values. Leave a malformed report between two readable ones.
Inspect both, check the located error and partial history, then check the
current root and accept a new evolution with the broken file untouched.
Repeat with no history. Verify that a broken current candidate still fails.

Verify a populated schema migration with an uncompilable old application and a
closed recipe whose state changes. It must complete in one evolution, retain
stable live module names and preserve identities/state except explicit changes.
Cover binding renames, lock-only changes, unused declarations, retirement,
explicit reduction to `One`, incompatible scalar changes, missing/extra
fields, missing states, duplicate triples and destination collisions.
Verify every retained item is checked under target contracts and validation.

Check report continuity for preparation, target projection and typed edits;
include schema-only edits, cancelled replacements, strict withdrawals,
recipe retirement, missing observations and a forged final value. Exercise normal
recipe-based runs, frozen proposal rechecking, stale-base refusal and acceptance
failure/cancellation under ADR 0012. Optional scaffolding must work without old
Haskell, diagnose ambiguous empty/None input shapes and absent payload
types and never overwrite authored work implicitly. Reopening accepted results
must not require the migration helpers or historical executable to run.
