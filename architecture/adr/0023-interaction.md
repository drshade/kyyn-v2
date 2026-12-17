---
id: 0023
title: 'Web is a read-only surface for showing a KB'
---

# Web is a read-only surface for showing a KB

## Context

Kyyn is a set of tools for whoever works on a KB, human or AI. Those working
together on a KB need a way to show each other the thing under discussion: a
record, a type, a query, a flow or a proposed change. Assertion files, Haskell
source and evolution directories are a poor way to see it.

## Decision

Web is a tool for showing a KB; CLI and MCP change it. Whoever is working on
the KB starts `kyyn-v2 web serve` and opens or shares a link, for example an AI
agent showing a proposed change to the person it works with. Web has no mutation
endpoints, forms that change a KB, accept control, review notes or inbox.

In a [governed view](0032-principals-and-mandates.md) keep the server's
principal fixed. Use the same visible assertions for every page, link,
count and query response. Omit inaccessible navigation and refuse direct
requests for unsupported pages and assets. A shared local link lets its
recipient see the server principal's view. It does not authenticate the
recipient.

Web has two kinds of page:

- **Inspection pages** are host-owned and generated. They render what Kyyn
  already knows about any KB, so nothing is authored to use them.
- **Domain views** are KB-owned HTML and JavaScript for readers of results.
  [ADR 0018](0018-surfaces.md#kb-owned-domain-views) owns their serving and
  [ADR 0008](0008-authoring.md) their declaration.

### Inspection pages

| Route | Shows |
| --- | --- |
| `GET /` | Index: Entities, Attributes and Projections, then evolutions, types, queries, tools, recipes, local runs and a link to `/kb/` |
| `GET /evolutions/<id>` | Explanation, lifecycle state, changes grouped by rationale, before/after values and linked source diffs against the base |
| `GET /entities` | Searchable subjects with titles and attributes |
| `GET /attributes` | Declared attributes including unused ones, cardinalities and element types |
| `GET /attributes/<attribute>` | Contract, participating projections, current subjects and values |
| `GET /projections` | Registered products on read and their populations |
| `GET /projections/<name>` | Executed records, missing inputs and a collapsible definition |
| `GET /entities/<id>/graph` | Expandable local graph of typed references |
| `GET /records/<attribute>/<id>` | All values of one attribute on this entity, links to references and history |
| `GET /records/<attribute>/<id>/history` | Retained changes to this pair, even after withdrawal |
| `GET /entities/<id>` | Entity key, optional title, current assertions and retained history link |
| `GET /entities/<id>/history` | Accepted assertion changes across attributes for this entity |
| `GET /types/<name>` | A schema type's fields, their types and descriptions |
| `GET /queries/<name>` | Description, input and result types, the module that implements it and, when `input` is given, the result |
| `GET /tools/<name>` | Description, input and result types, model selection and the module that implements it |
| `GET /recipes/<name>` | Instructions or flow structure, state type and saved checkpoint, without executing actions |
| `GET /flows` | Durable interactive instances and lock-derived activity |
| `GET /flows/<id>` | Parent/children, waits, reply provenance, delivery outcomes and linked attempts |
| `GET /runs` | Local recipe runs, optionally filtered by recipe |
| `GET /runs/<id>` | Captured flow graph with live progress or recorded playback |
| `GET /runs/<id>/events?after=N&limit=L` | A bounded page of recorded events after the exclusive sequence cursor |
| `GET /recipes/<name>/types/<type>` | Types reachable from this recipe's checked state contract, with fields, descriptions and nested type links |
| `GET /plugins/<plugin>` | Captured plugin origin/pin, connector types, contracts, methods and configured instances |
| `GET /plugins/<plugin>/types/<connector>/<role>/<type>` | Types scoped to a plugin connector contract |
| `GET /outputs/<output>` | Output renderer, input/result contracts and destination sink |
| `GET /outputs/<output>/types/<role>/<type>` | Types scoped to an output renderer contract |
| `GET /connectors/<plugin>/<instance>` | Accepted connector configuration, latest local fetch/report and evidence items |
| `GET /evidence/<plugin>/<instance>/<id>` | Current local payload, fingerprint, references and blob metadata |
| `GET /connectors/<plugin>/<instance>/types/<role>/<type>` | Payload or report contract types scoped to the connector capture |

Each page is complete when opened directly from a link, and links to related
pages and to the index. The routes are stable and listed in the guide, so a link
can be composed from a name.

Snapshot inspection pages show the accepted KB or one draft, and state which. `?evolution=ID`
selects a draft for that page, and its links carry the parameter; without it the
page shows the accepted KB. A draft evolution page is the exception: its record
links and existence checks always use that evolution's last checked candidate,
regardless of the incoming selector. An accepted evolution's archived report
retains the selected KB context for its record links. The server's `--evolution` option applies only to
domain views under `/kb/`.

The model catalogue has a source-only fallback. With no fresh successfully
checked draft candidate, show available target attribute and projection
descriptions labelled as live target source. Mark values, usage counts,
graph and coverage unavailable with the draft diagnostic. Never show
base values or stale coverage alongside them. If projection discovery
fails, retain independent attribute information and show its diagnostic.
In Web coverage summaries, label the opaque input count “1 computed input”
or “2 computed inputs” as appropriate. Omit the label and count when zero.
Use “Computed” for individual inputs. Keep the underlying count unchanged.

Otherwise draft facts, types, declarations and query results come from the evolution's
last successfully checked candidate, not from live target source, so the pages
of one draft agree with each other. Pages read current state on each request, so
a reload shows the latest successful check. A GET never runs a check.

The evolution page takes its step report from that candidate, or from the
archived report of an accepted evolution. The report carries each change's
before and after values, so removed records and intermediate steps are shown
there. A changed record links to its record page only when it exists in the
context shown. Render the source diff from the report's recorded deltas. The
base label is informative. A missing Git revision or unavailable current
record page must not prevent inspection of the retained change.
An evolution with no checked candidate shows its explanation and a
source diff of the live target, labelled as unchecked. Check diagnostics are
not stored; the command that ran the check reports them.

On the index, identify each evolution by name, lifecycle state and link.
On the evolution page, start with the workspace explanation, base and capture
status. Use the ordered [step report](0010-evolutions.md#observation-and-report-contract)
as the table of contents for review. Each authored step leads with its
rationale, then its evidence and all verified source effects and observed
data changes. Give the step a stable fragment within the displayed report.
For example:

```text
1  Ask owners about promises without access dates
   Evidence (1)
   Added query       missingAccessDates    kb.dhall
   Added module      Review                src/Review.hs
   Created recipe    weeklyReview          definition and initial state

2  Show outstanding promises to Support
   Added view        outstanding           kb.dhall
   Added page        views/outstanding.html
```

For an unreadable accepted report show its located error and any readable
workspace summary. Never substitute a live draft diff. When a retained target
is available, flag paths whose current bytes or absence differ from a recorded
after-value, including a reappearing deletion. This comparison covers only
recorded paths. Show binary changes by path and sizes.

Expand data changes to their recorded before/after values. Link source paths
to one expandable diff per file, including shared files. Show plugin origin
changes beside the package. For a saved mismatch show an “Unclaimed changes”
group and flag stale or conflicting claims on their steps. Compute these
from the saved comparison, independently of transient check diagnostics.
Keep system projection distinct from authored reasons, with its own position
and changes. Label an empty step explicitly. Never attach a live edit to an
earlier saved rationale. No render path evaluates archived code or fetches evidence.

Connector and evidence pages show this machine's current local capture and use
accepted connector configuration; `?evolution` does not select their data. The
index labels that section separately from snapshot configuration. Reads use the
existing evidence store and never fetch. Fetch summaries and reports describe
only the latest capture. Not-fetched and changed-producer diagnostics remain
visible. Evidence references in evolution rationales link to current local items
where they resolve, not to an inferred historical payload. Blob attachments are listed as
metadata. Inspection does not read the secret store.

Plugin and output pages follow the selected accepted or checked snapshot.
Plugin contract links are scoped by connector and role,
including captured-method input/result contracts, rather than matched by name
against the KB schema. Output inspection describes the renderer and sink without
running the query or publishing anything.

Query and tool pages show the captured module that contains the implementation,
whole, not an extracted definition.

Rendering is generic. Records and types are laid out from the checked contract
and its role metadata under [ADR 0005](0005-contracts.md), not from a second
reading of authored source. A query's `input` URL parameter is a Dhall expression
checked against its input contract, as `--input` is on the CLI. Presentation
designed for a domain belongs in a domain view. A one-off explanatory page is a
view declared in a draft; its pages are served live without a check.

Pages are server-rendered HTML produced by the host from the same typed
operations CLI and MCP use. The run viewer below additionally reads event pages
to update its diagram.

### Recipe run observation

Runs are local execution records owned by
[ADR 0028](0028-agentic-workflows.md#record-recipe-execution-for-live-viewing-and-playback).
Their pages use the stored graph and recorded context, independent of `?evolution`
or the server's domain-view selection. Recipe pages link to matching runs; a run
page can be opened directly even if that recipe is absent from the current root.

The event endpoint serves the same typed read operation for active and completed
runs. A small browser component polls after its last sequence, highlights node
occurrences and provides play/pause, speed and seek controls. Counts and individual
iterations appear in the node inspector rather than expanding a separate graph
for each item. An empty page while active means wait; a terminal or interrupted
run stops following. Clearing a run makes subsequent requests return not-found.

Playback and following are read operations. Starting runs, clearing recordings
and acceptance remain CLI/MCP operations. Cancellation is interruption by the
execution's owning caller; this page introduces no mutation endpoint.

### Authoring workflow

An author creates an evolution workspace, populates its `evolution` binding and
supporting files, trials and refines the result, then marks it Ready. The
evolution page and its linked pages explain the change to whoever reviews it.
Revision and acceptance are CLI or MCP operations. Ready is not proof of
validation, and acceptance still checks the local Before revision under
[ADR 0012](0012-acceptance.md).

Executable examples are KB material written under
[ADR 0011](0011-validation.md), not entered through Web.

### Record history

Scan reports only on the history page, so viewing a record does not require
decoding every archived report. Use the retained reports in EvolutionStore
to answer which steps changed
a record. Each entry identifies its evolution, step position, origin,
rationale, evidence references and recorded fact change. Link to the step
on the evolution page.

```haskell
recordHistory
  :: (EvolutionStore :> es, Failure :> es)
  => KnowledgeBase -> AttributeId -> EntityId
  -> Eff es ([RecordHistoryEntry], [Diagnostic])

data RecordHistoryEntry = RecordHistoryEntry
  { evolution :: EvolutionId, step :: Natural, origin :: StepOrigin
  , change :: AssertionChange, rationale :: Rationale }
```

```haskell
entityHistory
  :: (EvolutionStore :> es, Failure :> es)
  => KnowledgeBase -> EntityId
  -> Eff es ([RecordHistoryEntry], [Diagnostic])
```

Lead with **Entities**, **Attributes** and **Projections**. Use
[the shared model reads](0018-surfaces.md#root-browsing). From a type
link back to attributes whose contracts contain it. Show nested fields
as parts of a value. From an attribute distinguish observed usage,
selection, required and optional inputs and many-valued reads. A declared
attribute with no assertions remains discoverable. A KB without registered
projections still has an entity browser.

Opening a projection requests its [actual results](0011-validation.md).
Show the name and export, then **Selection and inputs** in a collapsed
native disclosure that can be opened without JavaScript. Follow it with
**Projected records** and a count. Link
each subject by key in the first column. Use the checked output record's
field names and declaration order for the remaining columns. Render nested
values in their cells using existing contract-aware rendering, including
links for typed references. Give a non-record one Value column. A zero-field
record still has its subject. Never infer output columns from input paths.

Below the results show **Incomplete** only when selected entities lack
required inputs. Link each subject and each ordered missing entity and
attribute pair, including missing inputs on related entities. Do not repeat
successful rows or list entities outside selection. When no rows succeed,
distinguish an empty selection from an entirely incomplete population.
Apply the computed input label rule above to the summary.

Render both tables from one `ProjectionReport`. Recompute it per request.
Reuse compiled artifacts under the ordinary build rules. Do not cache
executed results between requests. Both tables show the entire selected
population partitioned in canonical order, with no row limit, pagination
or silent truncation. This buffers a whole batch like a query and costs
time and space proportional at least to the rows displayed.
Apply the draft freshness rules above. If execution fails, keep the
definition visible with a diagnostic and mark results unavailable. Show
independently checked missing pairs only if coverage is available. Never
display an empty success table for a failed or unavailable read. Visiting
a directory, entity or attribute never executes a projected result.

Exercise a named record with a computed field and a linked parent. Verify
that a subject lacking a parent appears only under Incomplete. With an
optional parent it appears in the results and the empty section disappears.
Check empty selections, identical results under distinct keys, a scalar,
a failing computation and stale draft navigation.

On an entity show its participating projections and missing inputs alongside
assertions, incoming references and outgoing references. Offer the same
links as a graph starting one hop from the selected key. Label directed
edges by attribute. Expand only on request, reuse nodes by exact key and
preserve self-links, cycles and distinct paths. Mark absent targets.
Keep the linked list usable without scripting. A parent relationship
observed between two entities does not establish a constraint on all
entities. Describe completeness separately from validation diagnostics.

Exercise a portfolio reporting to a cluster and a customer assigned to that
portfolio. Follow both links backwards, including a reference nested in
a stored product, and check a same-spelled text field creates no link.
Change the parent in a checked draft. Both directions and projection
coverage must stay in the selected context through every navigation.

The entity page uses the same snapshot and entity grouping as
[`root entity show`](0018-surfaces.md#root-browsing), using the checked
candidate in draft context. Link every entity reference to this page,
including nested references. Preserve the selected context. If there are
no assertions, show the missing key and offer the retained history link.
Never infer membership or fabricate a target from the reference.

A record page groups assertions by stable attribute ID and exact entity
key. Filter retained additions and withdrawals by both keys for
`recordHistory`, or only by entity for `entityHistory`. Link from direct
references and record pages. Each matching assertion change appears once,
including withdrawals after retirement. No current schema is needed.
A computed product has no independent record history.

Test entity navigation with and without a title, including a reference
to a missing entity and an entity with multiple roles.
Test the lookup after retiring Acme's terms and deleting the source
workspace of the earlier agreement. Expect the withdrawal without old
code. Exclude another entity's terms and, on the pair route, Acme's
other attributes.

Group by evolution ID in lexical order and preserve step order within each
group. Label this as retained changes ordered by ID. Sequence numbers imply
neither ancestry nor completeness. Show per-report diagnostics alongside
readable matches and flag incomplete results even when the match list is
empty. Keep evidence references visible when their local content is gone.
A direct file edit or a removed evolution can leave no trace here. Repository
diffs remain available separately to users of Git.

## Boundaries and alternatives

Reject a Web workbench with review notes, example forms and an accept button.
It duplicates the conversation collaborators already have and the operations
CLI and MCP already provide.

The server binds to loopback and serves one KB. Inspection pages and domain views
share an origin; isolation between them is not provided.

## Verification

Test the journey from the guide: prepare an evolution that changes schema, facts
and a query, start the server and compose links from names alone.
The evolution page lists the changed records and links to record pages showing
draft values; the same record URL without `?evolution` shows the accepted value.
A removed record appears in the step report with its former value and no link.
The query page shows its module and a result for a given input. After a failed
check the pages still show the last checked candidate. No request changes the KB.
