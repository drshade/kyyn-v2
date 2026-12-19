---
id: 0032
title: 'Opt-in mandates for people and agents'
---

# Opt-in mandates for people and agents

## Context

Sarah owns a deal worth 5m and James owns one worth 3m. Both report to Mike.
One pipeline query should return 5m for Sarah, 3m for James and 8m for Mike.
Mike may see both deals without being able to change either. In that case
he cannot accept Sarah's edits either. An assistant
working for Sarah may update her contact details without inheriting every
permission she has.

A personal KB should need no principal registry, policy file or login. A
trusted local author should be able to introduce policy through an evolution
and exercise the same operations under different identities. A caller with
access to the checkout can already read files and run code. Local simulation
cannot protect that checkout from its operator.

## Decision

### Bind identity at the host

A principal is a stable, opaque, nonempty identifier within a KB. A person,
service or autonomous agent can be a principal. The KB decides whether a
principal represents an entity, holds a role or belongs to a team. Neither
roles nor any particular identity provider are built in.

```haskell
newtype Principal = Principal Text
data Acting = Direct Principal | OnBehalfOf Principal Principal
-- OnBehalfOf actor represented
type Policy = Acting -> Root -> Maybe Mandate
```

Here `Root` is the guest query view over accepted knowledge. The local
CLI supports direct simulation and operator mode. A trusted launcher can
also bind a delegated reader to a private stdio MCP child.

The host supplies the acting context and any further restrictions. Bind it
to the selected KB and operation. Only a trusted host can establish that
an actor may represent another principal. A message, prompt, guest result
or tool argument cannot establish that relationship. Record both identities
with a governed proposal and the accepting identity at acceptance.

A KB opts in by registering one pure Haskell export of type `Policy` in
`kb.dhall`, for example `mandates = Some "Mandates.policy"`. Omission
and `None Text` both mean no policy. The accepted definition determines
the mode before any draft or target is consulted.

| Accepted registration | Caller | KB grant |
| --- | --- | --- |
| Absent | Local anonymous or direct caller | Universal |
| Absent | Delegated MCP reader | Refuse operation |
| Present | Missing principal or policy returns `Nothing` | Empty |
| Present | Recognised principal | Returned mandate |
| Unreadable definition, broken registration or failed evaluation | Any ordinary caller, including a delegated reader | Refuse operation |

Universal is relative to the operations Kyyn already supports. Host limits
always apply. A host serving other people must explicitly decide whether to
admit a KB with no policy. Removing a policy restores universal local access.

### Supply the caller at execution

A directory reader may see every colleague. Visibility alone cannot tell
a query which colleague is asking “Who reports to me?”. Give KB code an
explicit identity value derived from the same host binding used to select
the read scope. Keep the host's delegation ceiling and grants private.

```haskell
-- Guest SDK, reusing Acting and Principal from the policy interface.
data Caller = Anonymous | Operator | Identified Acting

representedPrincipal :: Caller -> Maybe Principal
representedPrincipal (Identified (Direct p))        = Just p
representedPrincipal (Identified (OnBehalfOf _ p)) = Just p
representedPrincipal _                            = Nothing
```

With no switch use Anonymous, even when local access is universal.
Explicit operator mode has no represented person. A direct invocation
identifies the selected principal even in a KB without policy. Delegation
supplies both the service and represented principal in that order. Never
infer a person from a grant, the service, a display name or visible rows.

Each registered snapshot query, KB tool and executable recipe or flow
entry receives this value at invocation. Queries and KB tools take it
first, closed recipes receive it in `RecipeInput`, and interactive entries
receive a pair of caller and input. Plugin methods, including live queries,
receive `NoCaller`. A tool can still pass a key as ordinary plugin data.

Treat all such results as
caller-relative, including those whose implementations ignore the value.
A single signature avoids two registration paths and an effect for
discovering identity mid-computation. Ordinary query composition retains
its pure snapshot interpreter. Policy, validation, registered projections
and pure evolution application keep their existing inputs.

The host binds identity once. The request, model, guest and stored history
cannot select or override it. Carry that binding through nested host calls
and apply the same limits plus any narrower operation restrictions. A KB
function can compute with arbitrary values in Haskell. None can rebind a
host operation, reopen knowledge or confer rights. Supplying identity
does not enable any previously refused operation. Governed recipe runs
and output preparation still require operator mode and see `Operator`.
The one-turn delegated read binding cannot start or resume a flow.

A [validation example](0011-validation.md) can supply a simulated caller
only for the pure computation over the complete validation input.

A KB can register an ordinary zero-argument query such as `whoAmI`.
Resolve the principal against visible data using the KB's own rules.
Return a person only for an unambiguous match. A shared scope may have
no corresponding person. No global entity convention, reserved query
name or principal registry is required. Principal keys are visible to
authored code. Review what it emits to clients, logs and providers.

Scope any result reuse to the caller **and** authorised view as well as
the usual revision, entry and input. Preserve the binding in execution
provenance. A citation naming only a query and revision locates source
and cannot establish that another caller would get the same answer.

### Delegate one personal turn over private stdio

The trusted host authenticates the sender on each turn, checks that the
conversation is personal and maps the sender to a principal for each
configured KB. It independently selects its own service principal. Refuse
a missing or ambiguous binding. A stored conversation can retain previous
answers, but neither its ID nor its history establishes today's authority.

The host owns the executable, checkout selection, process arguments and
private pipes. It starts [one MCP child](0018-surfaces.md) per selected KB
for this turn. Launch conveys the host's decision to allow only the fixed
MCP reads for this pair. In the mandate algebra the explicit ceiling allows
all reads and no assertion changes, structural changes, mandate management
or evolution actions. The KB can narrow those reads further. No policy
predicate or credential needs to cross the process boundary.

The launcher and child share one trust boundary. Anyone able to launch
arbitrary processes against the checkout already has local operator access.
The identifiers are labels, never proof of authentication. Keep the child
private, stop issuing calls and discard outstanding results on expiry or
cancellation, and close it when the turn ends. Never pool it across turns
or expose this launch interface as a network service.

Require valid registration at launch. If absent or invalid, exit before
MCP initialisation with nothing on stdout. Recheck registration on every
call. Missing or broken registration refuses every tool, including
discovery, before the ordinary ungoverned path can run.

For each read evaluate `OnBehalfOf actor represented` and `Direct represented`
against the same accepted revision used to check registration and answer
the request. The actor's own direct grant plays no part. Under a valid
policy, either grant returning `Nothing` means empty knowledge. In this
case public discovery metadata remains visible under the ordinary rules
for an empty read scope. A policy evaluation failure refuses the read.

Shared conversations need a separate decision about who may receive an
answer. The intended default disclosure policy belongs to each KB. A
personal delegation alone never authorises delivery to a group.

### Compose complete permissions

```haskell
newtype Scope a = Scope (a -> Either PolicyError Bool)
none, universal :: Scope a
union, intersection :: Scope a -> Scope a -> Scope a
complement :: Scope a -> Scope a

data DataMandate = DataMandate
  { readable, assertable, withdrawable :: Scope Assertion }

data Structure
  = Attributes | Projections | Queries | Recipes | Validators
  | Tools | Plugins | Views | Outputs | Configuration | Source

data Mandate = Mandate
  { knowledge        :: DataMandate
  , structure        :: Structure -> Bool
  , manageMandates   :: Bool
  , createEvolutions :: Bool
  , acceptEvolutions :: Bool }
```

These types describe the logical algebra. Keep [assertions](0031-typed-assertions.md)
opaque to authors. Supply typed selectors for entities, attribute handles
and values, along with pure reads of the accepted knowledge for deriving
relationships. A scope tests a complete triple. It can admit future values.
Universal includes future attributes, so prefer explicit grants for a
limited audience. An entire nested product is one assertion.

Empty and universal return false and true. On successful decisions union,
intersection and complement act pointwise as OR, AND and NOT. Evaluate
both operands. Errors propagate through every combinator, even union with
universal. A different attribute ID is a non-match. If a predicate uses a
typed value for its own attribute ID and cannot decode it, refuse the
operation. In particular, negating a salary-band test cannot grant a write
after a change of representation breaks its codec. Keep errors outside
the Boolean algebra. Only trusted policy construction may use complement.

Union independently granted permissions within one mandate. For direct
action evaluate `Direct actor`. For delegated action intersect the policy
results for `OnBehalfOf actor represented` and `Direct represented`, the
explicit delegation limit and all host limits. Either missing policy
result yields empty. Require a host-verified delegation and its limit even
when that limit explicitly grants everything. Refuse missing, expired or
unverifiable delegation. An assistant can have an empty direct grant and
a different ceiling for each user. Never union its users' grants.

Union the predicates for complete actions. Granting reads of all names and
writes to one's own skills must never produce writes to everyone's names.
A structural flag covers adding, modifying and removing definitions of one
kind throughout this KB. It grants no right to invoke a tool, contact a
provider, run a recipe, publish output or read its state.

### Evaluate once per snapshot, then read the visible knowledge

Policy runs against the authoritative accepted snapshot, with trusted
access to relationships the caller may lack. It has no provider, mutation
or publication capabilities. Bind each decision to its KB, accepted
revision, principal context and restrictions. Refresh it for each new
operation, including each Web request. Do not retain a grant across a
change of head or caller.

```haskell
visible :: Mandate -> Knowledge -> Either PolicyError Knowledge
visible m = filterAssertions (readable (knowledge m))
```

At the porcelain boundary, keep the full checked root and the read view
distinct. A mandate interpreter owns evaluation and refusal.

```haskell
data LocalCaller = Unspecified | Impersonate Principal | LocalOperator
data Purpose = Submit | Review | Accept

data MandateEvaluation :: Effect where
  AuthoriseRead :: LocalCaller -> Validated Root
                -> MandateEvaluation m (Either [Diagnostic] ReadDecision)
  AuthoriseAssertions :: LocalCaller -> Validated Root -> Purpose -> [Changes]
                      -> MandateEvaluation m (Either [Diagnostic] ())
  AuthoriseSource :: LocalCaller -> Validated Root -> Purpose -> [Structure]
                  -> MandateEvaluation m (Either [Diagnostic] ())

openVisibleRoot :: (RootOpening :> es, RootExecution :> es,
                    RootStore :> es, MandateEvaluation :> es)
                => KnowledgeBase -> GitRevision -> LocalCaller
                -> Eff es (Either [Diagnostic] VisibleRoot)
```

The host binds a caller to a selected KB and revision. `openVisibleRoot`
uses the read decision to construct an opaque view with selected knowledge
and the checked bindings needed to read it. An unrestricted view contains
every assertion in this accepted snapshot. Recheck that equality on each
source operation.

The host checks source authority and observed structural subjects before
building a draft. The shared `checkedProposal` operation binds captured
inputs, originator, saved step report and result to the accepted base.
For assertion proposals it reconstructs the edits. For authored source it
recomputes the source comparison and checks the step chain as data.
A supplied claim cannot substitute for either check. Validate the candidate
again at acceptance after the mandate checks.

The native host selects the accepted policy entry and supplies the checked
snapshot and acting context. The guest evaluates the predicates. Return
only selected assertions and concrete decisions to the host through the
[checked guest protocol](0007-wire.md). The host checks membership in the
original set and the exact correspondence of answers to requested actions.
Never serialise a Haskell predicate or accept a caller-supplied grant.
Private wire encoding and batching are implementation details.

Validate the complete root under [ADR 0011](0011-validation.md). Then give
the ordinary reader only the visible assertions, with the original checked
vocabulary. Do not revalidate the subset as a whole KB or mark it suitable
for acceptance. Selection, enumeration, counts, joins, graph traversal,
computed inputs, coverage, projections and query aggregation all run on
that subset. Filtering a finished aggregate is too late.

A hidden assertion behaves like an absent assertion. A visible reference
can reveal its target key even when no target assertions are visible.
Withhold the reference too if its key is sensitive. Never resolve a hidden
title or reveal that a missing input was withheld. A filtered total is a
total over visible data. Label the view with the acting context and avoid
claims about completeness beyond that view.

The KB manifesto is public metadata, visible even to an anonymous caller
with an empty data scope. It carries no authority. Governed reads obtain
it from the same checked view as other public metadata.

Registered business code and public model metadata must themselves be
trusted for the intended audience. Do not pass full-root diagnostics,
trace payloads or hidden values through errors, explanations or logs
returned to that audience. Keep caches and conversational context from
crossing authority boundaries.

### Authorise the changes that would actually happen

Use accepted policy and accepted knowledge **before** the proposal. Each
withdrawal must satisfy `withdrawable` and each addition `assertable`.
Check both sides of replacement, implicit changes and migrations. Check
the verified sequence of step differences, including changes reversed
in later steps. A step reports its net difference. For restricted input
also check every requested edit in order before applying it, including
edits that would cancel within a step.

Restricted writers submit only [generated RootEdit data](0028-agentic-workflows.md#describe-assertion-edits-as-data)
for existing attributes in an [assertion-only evolution](0010-evolutions.md#ad-hoc-assertion-only-and-recipe-based-authoring). Exclude `queryEdit`, arbitrary Haskell, recipe
state and callbacks. The trusted host applies the data to the complete
base through the ordinary evolution machinery. Authorise any implicit
withdrawal against the actual displaced value. Refuse the whole operation
on any uncovered change. Require visibility of the value being withdrawn.
Return the same outward refusal for an absent, hidden or unauthorised
withdrawal. Never return the old value in a refusal. A successful write
into an empty slot can still distinguish it from an occupied hidden slot.
Keep write scopes within readable areas when existence is sensitive.

For example, an ownership rule grants Sarah writes to deals she already
owns. It grants no right to create a deal. A separate creation rule can
allow an owner assertion for a fresh deal key in Sarah's allocated range,
only with Sarah as owner. Accept that first, then add a value under the
ordinary ownership rule in a later evolution. A KB requiring both facts
together needs explicit grants for both on new keys and a validator
requiring the owner and value together. Never infer ownership from a draft.

For migration, compare canonical triples in their respective vocabularies.
Pass proposed additions to the accepted policy as structural values. A
typed test on a matching attribute follows the codec error rule above.
Universal can grant new attributes without importing the target schema.
The accepted policy build is independent of the target evolution build.
Never compile a historical application to interpret old reports.

Check observed structural effects under [ADR 0010](0010-evolutions.md),
including removals. Check recipe definition changes separately from recipe
state. Classify metadata with attributes, model and plugin settings with
configuration and page assets with views. Adding, changing or removing
a vendored plugin package requires `Plugins`, `Source` and `manageMandates`
together because the package contains executable code.
Require `Source` for executable modules, build inputs, locks, examples,
supporting files, manifesto changes and definition-only rewrites. Require all applicable
permissions. A new projection in a new module needs both `Projections`
and `Source`. Shared Haskell can change behaviour without changing a
registration. Running author-supplied Haskell over the complete base
implies full read access. Reserve `Source` for trusted authors with
unrestricted reads. Do not execute their changes as restricted edits.

Policy installation, replacement and removal require `manageMandates`.
Require it alongside `Source` for every governed source change, including
build inputs and locks. This conservative rule avoids guessing a policy's
transitive dependencies. Check source authority before building supplied
code.

KB authors must protect authority-bearing assertions such as identity bindings, deal ownership and
reporting lines in their write predicates. Kyyn cannot infer which business
facts confer authority from arbitrary Haskell. A candidate cannot use a
new relationship, policy or removed registration to authorise itself.

### Grant creation and acceptance independently

`createEvolutions` permits opening a draft and submitting or revising
a proposal. Require it before creating the workspace. Check the
originator's authority over every change at submission. Editing or
rebasing for resubmission requires the same creation grant.

`acceptEvolutions` permits accepting an existing proposal. The acceptor
must be able to review the entire proposal and independently have the
data, structural and governance permissions needed for every change.
Acceptance does not require the creation grant. Neither flag implies
the other or grants any underlying write permission.

| Create | Accept | Permitted when all other checks pass |
| --- | --- | --- |
| No | No | Neither create nor accept |
| Yes | No | Submit a proposal for another principal to accept |
| No | Yes | Accept an existing proposal without creating or revising it |
| Yes | Yes | Create and accept, including one's own proposal |

At acceptance, recheck the originator for submission and the acceptor
for acceptance against the current accepted base and exact checked
proposal. Apply both checks even when they are the same principal.
An operator-originated proposal has no submission grant to recheck.
A governed acceptor still needs every acceptance permission. An operator
accepting a principal's proposal bypasses both grant checks.
Keep [the existing acceptance conditions](0012-acceptance.md), including
freshness. Readiness, validation and successful workflow execution grant
no authority. Never publish a filtered snapshot in place of the full root.

### Review the checked proposal

Render a bounded review from the exact checked proposal. Include the
originating context, base, ordered changes and affected structural
subjects. Require the reviewer's read scope to admit every removed and
added assertion under accepted policy. If any value is hidden or the
view cannot be constructed, refuse both review and acceptance. Never
present a partial diff as complete. Require source authority to inspect
source changes. Do not expose arbitrary notes, evidence, raw reports or
candidate queries through this view. A source review lists the workspace paths to inspect and names the
omitted content. Inspect those files before accepting. A review does
not grant acceptance.

### Start locally and keep the boundary explicit

```text
kyyn-v2 --as sarah root entity list
kyyn-v2 --as mike web serve
kyyn-v2 --as sarah mandate show
kyyn-v2 --operator evolution check 000001-repair-policy
```

The local CLI accepts either `--as PRINCIPAL` or `--operator`. Reject
both together. With neither, retain the defaults in the registration
table. Never infer operator mode from missing identity or policy failure.

`--as` selects a direct principal for trusted local simulation. Fix it for
the lifetime of a Web or stdio MCP server. Neither a URL nor tool arguments
can change it. `mandate show`
reports the selected mode, identity and effective flags, identifying
conditional scopes without attempting to enumerate infinite predicates.
An explanation can test a specific permitted-to-disclose action. It must
not reveal hidden facts or prove that a private entity exists.

Enforce mandates at shared application operations. For governed requests
support accepted assertion reads, registered snapshot queries and
projections, checked proposal review and changes covered above. Refuse
draft reads including `query execute --evolution ID` even for a fresh
candidate. Refuse paths without a defined permission and safe result, including unfiltered
exports, arbitrary source execution, historical reports, raw draft views,
recipe state, evidence, plugin effects and configuration inspection.
Do not expose an unrestricted fallback through a CLI alias, MCP, Web
asset or background worker. Keep the existing behaviour for ungoverned
local KBs. A restricted host must never give its callers a shell, direct
Git access or control over local impersonation.

`--operator` is an explicit choice by a trusted local operator for one
invocation. It bypasses KB mandate checks for ordinary local work,
including recipes, evidence sync, plugins and administration. Keep host
limits, credential requirements, validation, readiness, capture checks
and conditional acceptance. Display operator use and record it in
proposal and acceptance provenance. A stored operator marker never
elevates a later caller. Web and MCP servers refuse `--operator`.
A worker started by an operator command keeps that mode only for the run
it was started for. Resuming later requires `--operator` again.
Never offer this mode to remote or delegated
callers or let them select it through a tool or request.

Use the same mode for recovery.
If the accepted `kb.dhall` cannot be decoded, the trusted operator must
correct it on disk and commit the repair before using it as a base.
If the manifest is readable but policy compilation or evaluation fails,
or a healthy policy leaves nobody able to govern or accept, use an
operator-created recovery evolution. Skip the broken accepted policy
build for authorisation. Validate the target including its policy binding
and preserve the ordinary acceptance conditions.

### Verify caller-dependent work

Use two principals with identical visible assertions and different direct
reports. Verify distinct results with identical arguments, agreement for
direct and delegated representations, and a distinct service identity.
Exercise anonymous, operator, unknown and ambiguous matches. Check that
a hidden relationship stays absent and that supplying a principal as
business data cannot switch the binding. Exercise nested calls, replay,
revocation and a different acceptor. Check that the same complete root
validates identically for each invoker, including examples for different
represented principals. Reject missing, malformed and unexpected wire
contexts. Refuse an incompatible saved bundle instead of assuming anonymous
execution.

## Consequences and verification

- Exercise an unchanged KB, then add, change and remove policy by evolution.
  Check omitted, unknown, malformed and known identities, broken policy,
  first installation, explicit repair and the next request after acceptance.
- Run the same pipeline query, projection and Web graph for Sarah, James
  and Mike. Verify 5m, 3m and 8m, then reassign a deal. Check a second
  domain where self-service changes are limited to one's own skills.
- Exercise all four creation and acceptance combinations, including
  self-acceptance, an acceptor who cannot submit, a read-only manager
  and an originator whose creation grant was withdrawn. Reject both CLI
  options together. Verify operator-only recipe and evidence operations
  and refusal of remote or delegated operator selection.
- Check empty and universal identities, complement, independent unions,
  delegation intersections and future values. Test hidden references,
  computed inputs, counts, errors and attempts to bypass through other routes.
- Refuse a hidden replacement, mixed allowed and denied edits, self-grant,
  shared source edit, unapproved policy removal, stale proposal and acceptance
  by a reviewer lacking scope. Verify unrelated hidden data survives a
  permitted edit. Run through a real guest and the installed CLI and Web.
- Check that a complemented predicate refuses an incompatible value,
  delegated grants cannot be used directly, missing delegation fails,
  and a restricted edit cannot query the full base. Refuse blind review
  and hidden withdrawals. Check recapture after edits and rebase, locks,
  direct operator repair and recorded acceptance identities.
- Exercise delegated stdio with a real policy. Narrow each grant separately,
  check public discovery with a missing grant and remove or break registration
  between calls. Check silent stdout on launch refusal, conflicting caller
  options and unchanged local direct simulation on an ungoverned KB.
- Host authentication mechanisms, remote credential exchange, distributed storage,
  revocation of disclosed copies and isolation of untrusted code require
  separate decisions. Local impersonation makes no such guarantees.
