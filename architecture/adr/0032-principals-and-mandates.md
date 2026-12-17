---
id: 0032
title: 'Opt-in mandates for people and agents'
---

# Opt-in mandates for people and agents

## Context

Sarah owns a deal worth 5m and James owns one worth 3m. Both report to Mike.
One pipeline query should return 5m for Sarah, 3m for James and 8m for Mike.
Mike may see both deals without being able to change either. An assistant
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
type Policy = Principal -> Knowledge -> Maybe Mandate
```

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
| Absent | With or without a principal | Universal |
| Present | Missing principal or policy returns `Nothing` | Empty |
| Present | Recognised principal | Returned mandate |
| Unreadable definition, broken registration or failed evaluation | Any ordinary caller | Refuse operation |

Universal is relative to the operations Kyyn already supports. Host limits
always apply. A host serving other people must explicitly decide whether to
admit a KB with no policy. Removing a policy restores universal local access.

### Compose complete permissions

```haskell
newtype Scope a = Scope (a -> Bool)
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
  , acceptEvolutions :: Bool }
```

These types describe the logical algebra. Keep [assertions](0031-typed-assertions.md)
opaque to authors. Supply typed selectors for entities, attribute handles
and values, along with pure reads of the accepted knowledge for deriving
relationships. A scope tests a complete triple. It can admit future values.
Universal includes future attributes, so prefer explicit grants for a
limited audience. An entire nested product is one assertion.

Empty and universal are constant false and true. Union, intersection and
complement act pointwise on predicates and Booleans. Union independently
granted mandates. Intersect the result with every applicable limit. For
delegation intersect the actor's and represented principal's grants with
the delegated scope and host limits. Empty grants nothing. An omitted
limit contributes universal. Only trusted policy construction may use
complement. Never invert a refusal or a failed policy lookup into a grant.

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
visible :: Mandate -> Knowledge -> Knowledge
visible m = filterAssertions (readable (knowledge m))
```

At the porcelain boundary, keep the full checked root and the read view
distinct. A mandate interpreter owns evaluation and refusal.

```haskell
authoriseRead :: MandateEvaluation :> es
              => Caller -> Validated Root
              -> Eff es (Either [Diagnostic] VisibleRoot)
authoriseChange :: MandateEvaluation :> es
                => Caller -> ChangePurpose -> Before -> CheckedProposal
                -> Eff es (Either [Diagnostic] ())
data ChangePurpose = Submit | Accept
```

These are logical operation boundaries. The host owns the opaque caller
(including absent identity), base and proposal bindings. An unrestricted view
contains every assertion. A read view carries only visible data and the
checked bindings needed to read it.
Keep constructors and effect interpreter plumbing private.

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

Registered business code and public model metadata must themselves be
trusted for the intended audience. Do not pass full-root diagnostics,
trace payloads or hidden values through errors, explanations or logs
returned to that audience. Keep caches and conversational context from
crossing authority boundaries.

### Authorise the changes that would actually happen

Use accepted policy and accepted knowledge **before** the proposal. Each
withdrawal must satisfy `withdrawable` and each addition `assertable`.
Check both sides of replacement, implicit changes, migrations and every
step, including intermediate edits that cancel. Check the final difference
as well. A value hidden from the writer still requires withdrawal
authority when replaced. Restricted writers submit typed edits against
existing attributes. The trusted host applies them to the complete base
through the ordinary evolution machinery. Do not hand restricted writers
a copy of that base or compile arbitrary code on their behalf.
Refuse the whole operation on any uncovered change. Return a safe refusal without disclosing the old value.

For migration, compare canonical triples in their respective vocabularies.
Pass proposed additions to the accepted policy as structural values. A
typed predicate matches only if its handle and codec admit that value.
Universal can grant new attributes without importing the target schema.
The accepted policy build is independent of the target evolution build.
Never compile a historical application to interpret old reports.

Check observed structural effects under [ADR 0010](0010-evolutions.md),
including removals. Check recipe definition changes separately from recipe
state. Classify metadata with attributes, model and plugin settings with
configuration, page assets with views and plugin packages with plugins.
Require `Source` for executable modules, build inputs, locks, examples,
supporting files and definition-only rewrites. Require all applicable
permissions. A new projection in a new module needs both `Projections`
and `Source`. Shared Haskell can change behaviour without changing a
registration. Source authority requires a trusted author and review.
A scope report cannot make arbitrary compilation safe.

Policy installation, replacement and removal require `manageMandates`.
Treat changes to the policy implementation and its dependencies as
governance changes too. Where source impact cannot be separated, require
governance authority for that source change. KB authors must protect
authority-bearing assertions such as identity bindings, deal ownership and
reporting lines in their write predicates. Kyyn cannot infer which business
facts confer authority from arbitrary Haskell. A candidate cannot use a
new relationship, policy or removed registration to authorise itself.

A principal may submit covered changes for review without acceptance
authority. The accepting principal must independently cover the changes
and have `acceptEvolutions`. Recheck the proposal's originator and the
acceptor against the current accepted base and the exact checked proposal.
Keep [the existing acceptance conditions](0012-acceptance.md), including
freshness. Readiness, validation and successful workflow execution grant
no authority. Never publish a filtered snapshot in place of the full root.

### Start locally and keep the boundary explicit

```text
kyyn-v2 --as sarah root entity list
kyyn-v2 --as mike web serve
kyyn-v2 --as sarah mandate show
```

`--as` selects a direct principal for trusted local simulation. Fix it for
the lifetime of a Web server. A URL cannot change it. `mandate show`
reports the selected mode, identity and effective flags, identifying
conditional scopes without attempting to enumerate infinite predicates.
An explanation can test a specific permitted-to-disclose action. It must
not reveal hidden facts or prove that a private entity exists.

Enforce mandates at shared application operations. For governed requests
support accepted assertion reads, registered snapshot queries and
projections, and changes whose effects can be checked as above. Refuse
paths without a defined permission and safe result, including unfiltered
exports, arbitrary source execution, historical reports, raw draft views,
recipe state, evidence, plugin effects and configuration inspection.
Do not expose an unrestricted fallback through a CLI alias, MCP, Web
asset or background worker. Keep the existing behaviour for ungoverned
local KBs. A restricted host must never give its callers a shell, direct
Git access or control over local impersonation.

An explicit trusted local maintenance operation is separate from ordinary
principal selection. It can repair an unreadable accepted policy using the
existing evolution path without first executing broken policy code.
Require deliberate local operator selection, display and record maintenance
use, preserve validation and acceptance checks, and never expose it to
delegated callers. Missing identity and policy failure never select it.

## Consequences and verification

- Exercise an unchanged KB, then add, change and remove policy by evolution.
  Check omitted, unknown, malformed and known identities, broken policy,
  first installation, explicit repair and the next request after acceptance.
- Run the same pipeline query, projection and Web graph for Sarah, James
  and Mike. Verify 5m, 3m and 8m, then reassign a deal. Check a second
  domain where self-service changes are limited to one's own skills.
- Check empty and universal identities, complement, independent unions,
  delegation intersections and future values. Test hidden references,
  computed inputs, counts, errors and attempts to bypass through other routes.
- Refuse a hidden replacement, mixed allowed and denied edits, self-grant,
  shared source edit, unapproved policy removal, stale proposal and acceptance
  by a reviewer lacking scope. Verify unrelated hidden data survives a
  permitted edit. Run through a real guest and the installed CLI and Web.
- Host authentication, delegated credential exchange, distributed storage,
  revocation of disclosed copies and isolation of untrusted code require
  separate decisions. Local impersonation makes no such guarantees.
