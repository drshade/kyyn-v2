---
id: 0018
title: 'CLI, MCP and web share application operations'
---

# CLI, MCP and web share application operations

## Context

Web and MCP serve different audiences with substantial overlap. MCP's JSON
orientation need not dictate storage or force strings inside strings. A CLI is
useful for files, development and automation, but is not a substitute for either
first-class interface.

## Decision

Make typed application operations the shared product surface. CLI parsing, MCP
requests and web events translate into these requests; renderers format returned
values. No adapter implements acceptance rules or reaches directly into Git,
provider, runtime or persistence interpreters. Compose only the handlers needed
by the selected operation, not one global kitchen-sink environment.
Each command installs exactly the interpreters its effect row requires. When
operations need different dependencies, separate their capabilities rather than
install dummy handlers or a lazily initialized global runtime. For example,
[EvolutionAuthoring](0010-evolutions.md) owns compiler-dependent creation/capture;
EvolutionStore supports listing and metadata operations without a compiler or SDK.

Transport conversion is a real boundary, not another spelling of the domain
operation. For example, an MCP adapter may accept JSON while the store never does:

```haskell
data ListEvolutionsRequest = ListEvolutionsRequest
  { knowledgeBase :: KnowledgeBaseRef
  , filter        :: EvolutionFilter
  }

decodeListRequest
  :: Aeson.Value -> Either RequestDiagnostic ListEvolutionsRequest

encodeEvolutionSummaries :: [EvolutionSummary] -> Aeson.Value
```

This is **adapter code**. After decoding and resolving the KB reference through
[Git repository discovery](0006-storage.md), it invokes the typed `ListEvolutions` operation in
[EvolutionStore](0010-evolutions.md). The Web and CLI adapters reach that same
operation without routing through MCP. JSON does not leak into its constructor,
and the operation does not print a response or call a UI. Resolving an unopened KB
adds metadata-store work, not compilation; listing an already selected KB needs
only its workspace store and failures.

Use `optparse-applicative` for a discoverable CLI with human and stable structured
output modes, explicit KB selection, input/output file support and useful exit
codes. Keep stdout results separate from progress/errors. CLI use needs no daemon.
ADR 0025 describes agent-driven setup and per-KB Web/MCP/headless lifecycles.

### Acting as a principal

Use mutually exclusive local KB options `--as PRINCIPAL` for simulation or trusted launch
and `--operator` for trusted operation. Inspect the selected mode with
`mandate show` under [ADR 0032](0032-principals-and-mandates.md).
Bind the host-selected context before dispatch to shared operations. The
same restrictions apply to human and JSON output. A remote request cannot
choose a local principal or enter operator mode.

Pass the [bound caller](0032-principals-and-mandates.md#supply-the-caller-at-execution)
through the same operation for CLI, Web and MCP. An MCP call
inherits its private session binding. Neither discovery nor invocation
adds an identity argument to the public input contract. A domain field
called `principal` has no special meaning. A client can discover a
KB-defined identity query through the ordinary query catalogue.

### CLI navigation and KB selection

The CLI is a user interface, not an inventory of kernel functions. Use
`kyyn <noun-path> <verb> [arguments]`: noun paths express useful containment,
and verbs express the user's intention. Connectors belong beneath plugins;
schema, facts and queries belong beneath the selected root. Do not reproduce
internal module nesting or add duplicate top-level shortcuts. The KB is already
selected, so ordinary commands do not need a redundant `kb` prefix.

The command hierarchy is:

```text
kyyn
  kb
    init
    show
  root
    show
    check
    schema
      list [--evolution <id>]
      show <name> [--evolution <id>]
    attribute
      list [--evolution <id>]
      show <attribute> [--evolution <id>]
    entity
      show <entity>
    assertion
      list <attribute>
      show <attribute> <entity>
    query
      list [--evolution <id>]
      show <name> [--evolution <id>]
      execute <name> [--input <dhall>] [--evolution <id>]
    output
      list
      show <name>
      preview <name> [--input <dhall>]
      publish <name> [--input <dhall>] [--options <dhall>]
    tool
      list [--evolution <id>]
      show <name> [--evolution <id>]
      execute <name> --input <dhall>
    recipe
      list
      show <name>
      describe <name> [--dot | --mermaid]
      run <name> [--input <dhall>]
  evolution
    new <name> [--recipe <name>]
    list
    show <id>
    check <id>
    ready <id>
    draft <id>
    accept <id>
  tap
    add <name> --from <url>
    remove <name>
    list
    update [<name>]
  plugin
    install --evolution <id> (--from <source> [--path <subdirectory>] | <tap/plugin>)
    search <text>
    guide <plugin-or-tap/plugin> [--evolution <id>]
    list
    show <plugin>
    connector
      list <plugin>
      show <plugin> <instance>
      login <plugin> <instance>
      schema
        show <plugin>
      method
        list <plugin> <instance> [--evolution <id>]
        show <plugin> <instance> <method> [--evolution <id>]
        execute <plugin> <instance> <method> --input <dhall>
  evidence
    fetch <plugin> <instance> [--options <dhall>]
    list <plugin> <instance>
    show <plugin> <instance> <id>
    clear <plugin> <instance>
  secret
    list
    show <name>
    set <name>
    remove <name>
  guest
    module
      list
      show <module>
    symbol
      show <module.symbol>
  web
    serve [--port <port>] [--evolution <id>]
  mcp
    serve
  doctor
```

This defines command containment, not every argument. Do not install empty groups
or placeholder handlers: each command must perform its stated operation.
`doctor` is a standalone readiness command. The user guide describes available
commands; this ADR owns the desired navigation.
`root schema list/show` exposes the selected root contract's types, definitions,
fields and declared roles, not arbitrary compiler internals.

Tap discovery and packaged-guide commands are defined in
[ADR 0015](0015-plugins.md#discover-packages-through-kb-local-taps), including
`tap add/remove/list/update`, qualified installation and pre-install guide access.
They share the selected `--kb` scope and do not require a valid executable root.

Installation uses `plugin install --evolution ID --from SOURCE [--path SUBDIRECTORY]`
under the common `--kb PATH` selection. It prepares a copied source package in that evolution's target and
returns its installed name, location and origin in human/JSON output; it does not
compile or invoke the plugin, configure connectors, fetch evidence or commit the
root. ADR 0015 owns source selection, manifest, storage and refusal contracts.

Connector discovery uses `plugin connector list PLUGIN [--evolution ID]` and
`plugin connector schema show PLUGIN [--evolution ID]`. The default is the
accepted root; an evolution target can be inspected before its configuration is
accepted. Schema output is the derived Dhall type for
`target/plugins/config/PLUGIN.dhall`. Field documentation is a discovery-only
extension through API inspection, not a dependency of root preparation or fetching;
the derived type remains authoritative whether or not optional field comments are available.
Authors write that file and use ordinary check/ready/accept. Schema
discovery must remain available when the configuration file needs repair.

Evidence operations use their own noun path:

Recipe discovery uses `root recipe list/show` to expose method, state type and
current state from the selected accepted revision. Closed flows take their
author-defined request through `root recipe run NAME [--input DHALL]`.
An agent creates an authored recipe-based workspace with
`evolution new NAME --recipe RECIPE`; omission selects ad hoc work.
[ADR 0014](0014-evidence.md) owns the state model.

```text
evidence fetch PLUGIN INSTANCE
evidence list PLUGIN INSTANCE
evidence show PLUGIN INSTANCE ID
evidence show PLUGIN INSTANCE --all [--expect-fetch FETCH_ID]
evidence clear PLUGIN INSTANCE
```

Fetching checks the accepted configured instance; no draft acquisition context.
List shows current IDs, fingerprints and availability. Show exposes the current
payload with references and usable blob exports, not only a historical event.
Present the latest fetch identity/time/basic summary with the capture. Include the
connector's public report in that same latest-fetch presentation on `evidence list`,
individual `show` and `show --all`; no separate status verb or provider-aware host
formatter is needed. JSON puts the report's ordinary checked value in
`result.latest.report`, or null when the connector supplies no report. A nullary
report follows its checked encoding and is not treated as absent. Keep the existing
host-owned summary fields alongside it; do not flatten arbitrary plugin fields
into that summary. Connector discovery exposes `reportType` as a rendered type,
or null for a list-returning connector, so agents can discover the report shape.

Human output labels it “Report from last successful fetch” and formats it from the
stored checked contract as readable structured data. Long lists may use a generic
bounded preview with total and omitted-entry counts and an explicit `--json` hint;
never silently drop entries or apply provider-specific formatting. JSON contains the
complete report. No-report captures say that
no connector report was supplied. These reads run no provider or guest code and
never expose the private position. Failed attempts leave the previous successful
capture/report intact; the header must not call it the result of the last attempt.
A successful acquisition may have skipped or inaccessible scope; neither an empty
report nor successful command status implies complete coverage. ADR 0029 owns the
report contract, publication and omission rules.
`show --all` opens one current index and reads its items in ID order. Its result
contains one selection/latest-fetch header and an items array with IDs,
fingerprints, source references, availability-tagged payloads and resolved local
blob paths. It follows the ordinary structured response envelope, not JSON Lines;
errors refuse the whole operation rather than yielding a partial successful export.
The operation buffers the result; it is not a bounded-memory streaming API.
`--expect-fetch` checks the opened capture and refuses a mismatch before reading
payloads. It is a consistency precondition, not a historical selector. An empty
successful capture yields an empty array; unfetched and malformed captures
remain errors. Inspection neither fetches provider data nor runs plugin code.
Blob lifetime and non-overlapping read/refresh assumptions remain those of ADR 0029.
Plugin-specific methods remain available for richer views.

Native evidence-fetch execution defaults to four concurrent requests per acquisition
batch. The process-local `KYYN_FETCH_CONCURRENCY` override accepts canonical integers
1 through 8; reject invalid values before provider work. This is execution policy,
not KB/plugin configuration, a fetch option or part of a stored position/report.
Width 1 supplies a serial baseline. The host passes the effective width to the
generated adapter, enforces it for every batch and records it in opt-in timings
under ADR 0019. Other CLI operations do not parse or depend on this override.

Clearing removes only the instance's local capture, latest summary, report and position,
not accepted facts or recipe state. Distinguish unfetched,
publication conflict, malformed delta/storage and unavailable payload. Missing
evidence does not claim upstream deletion. ADR 0014 owns these semantics.

`guest module list/show` and `guest symbol show` describe the selected public SDK
and, when a KB is selected, its generated public tool modules. Public modules come from kyyn-sdk's exposed
facade declarations under [ADR 0008](0008-authoring.md), not the shared wire-profile
package's exports; checked guest-build exports determine symbol membership, including
reexports and their defining module. Display authored signatures and type aliases
when available, preserving useful names such as `Edit` and `Lens'`. Distinguish
checked expanded signatures from source declarations rather than claiming they
are the author's spelling. Private constructors are not exposed by reading their
source declarations.

Show data/newtype declarations projected to the exported constructors and
selectors: abstract types have only a header, and constructors with private
selectors use positional arguments. Do not include derived instances or generated
instance dictionaries. Derive constructor and selector signatures from those
declarations; specialize trivial root-parameter equalities in GADTs and retain
authored parameter names where unambiguous. Refined constructor results use GADT
syntax. Preprocess CPP-enabled defining sources with the compiler's macros before
extracting signatures. Mark fallbacks with `-- [compiler signature]`;
all catalogue entries are compiler-checked. Human function/constructor signatures
have no `value` prefix; kind summaries retain `type`. Display generated accessor
origins as module-qualified field names, preserving exact compiler identities in JSON.

Module inspection also shows explicit instance headers declared in that module,
using its compiler-preprocessed source after successful type-checking. Keep these
in a separate `instances` list, not the named-export namespaces. This makes generated
`Contract` and `Options` instances discoverable without exposing dictionary internals.
It is not an inventory of imported or derived instances.

Documentation uses a small source convention: a `-- |` block immediately above
a signature or type declaration, continued by adjacent `--` lines. Attach it to
the defining symbol and retain it through reexports. Store the text with the
catalogue and expose it in human and JSON output; ordinary implementation comments
are not documentation. This does not promise full Haddock parsing or rendering.

Generate the reference catalogue from the host release's SDK and ship it
as Dhall with the host. Outside a KB (no `root/kb.dhall` at the selected path), discovery reads only the
catalogue through filesystem and Dhall plumbing, without Git or guest compilation.
Within a KB, use the catalogue from its selected SDK/build, adding generated
modules from the accepted root or the evolution target selected by `--evolution ID`.
Human output supports selective exploration and `--json` returns the same symbols
as structured data. A missing module or symbol is a refusal with a navigation hint.

#### Evolution-workspace discovery

Extend the same discovery commands with an explicit `--evolution ID` context:

```sh
kyyn-v2 --kb PATH guest module list --evolution 000001-add-todos
kyyn-v2 --kb PATH guest module show Kyyn.Workspace.Evolution --evolution 000001-add-todos
kyyn-v2 --kb PATH guest symbol show Kyyn.Workspace.Target.todos --evolution 000001-add-todos
```

With `--evolution`, the catalogue also contains `Kyyn.Workspace.Evolution`
and `Kyyn.Workspace.Target`, generated from the workspace's target source.
The first exposes the preparation/edit API of ADR 0010 and the second
exposes target attribute handles. Use the existing
public-export projection, documentation and human/JSON renderers. A generated-module response
identifies the selected workspace and its declared Before revision; it does not
claim that a checked candidate or accepted result exists.

This is discovery during authoring, not evaluation with its result discarded.
The author's `change/Evolution.hs` may be absent, incomplete or ill-typed. It is
not included in the compiler's discovery source set. There is no dependency on
candidate materialization, facts, semantic validation, query execution or readiness.
The target schema and metadata must be valid because the handles depend on their
types and declarations. Invalid target source produces a diagnostic, not a stale
catalogue or placeholder types. Old application source is not inspected.
Outside a KB, the host may show its bundled reference SDK catalogue, clearly
identified as reference documentation rather than the selected KB's environment.
Within a KB/workspace, authoritative discovery uses the selected flake's SDK and
captured source through the description protocol. The guest build tools generate
the catalogue from compiler-checked public exports. `WorkspaceApi` consumes that
build-derived catalogue; the host does not link a compiler frontend. Missing
provisioned inputs produce setup diagnostics, not a fallback to the reference SDK.

#### Tool authoring discovery

KB-authored modules under the selected root's source tree participate in the same
`guest module list/show` and `guest symbol show` commands. List names without
type-checking every authored helper; showing a module or symbol checks that
module and its dependencies. Show exported declarations and documentation, not
private definitions or function execution. Vendored plugin source modules
participate in the same discovery surface, including their exported payload and
argument types. Distinguish `sdk`, `generated`, `kb` and `plugin` origins in human
and structured output. Accepted discovery reads a fixed Git revision;
`--evolution ID` selects that workspace's target source.

`Kyyn.Root` exposes the selected root's `Query` alias,
and [attribute bindings](0008-authoring.md#attribute-bindings).
For each attribute expose its stable ID, qualified declaration, cardinality
and element type. Identify entity references. A successful projection does not establish
a stored fact about the resulting product. Include the same generated source used by query execution when inspecting
an authored module that imports it. Private generated codecs and execution wrappers
are not catalogue entries.

Recipe-flow modules receive the same root-specific assertion-edit bindings used to
check and execute closed recipes. Expose `Kyyn.Workspace.AssertionEdits` even for an
empty vocabulary, where only recipe state can change. Recipe inspection uses a same-schema binding
for that root (the target root in a draft); it must not merge those modules with
the evolution's KnowledgeBase-focused target editing bindings. Inspect each context with
its own generated sources.

### Root browsing

The CLI exposes read-only knowledge inspection:

```text
root schema list [--evolution ID]
root schema show TYPE [--evolution ID]
root attribute list [--evolution ID]
root attribute show ATTRIBUTE [--evolution ID]
root entity list [--evolution ID]
root entity show ENTITY [--evolution ID]
root projection list [--evolution ID]
root projection show NAME [--evolution ID]
root projection coverage NAME [--evolution ID]
root assertion list ATTRIBUTE [--evolution ID]
root assertion show ATTRIBUTE ENTITY [--evolution ID]
```

Schema browsing uses the checked RootContract and lists reachable named types,
not every helper type in the KB. Show concrete resolved type names, structural
shape and associated field roles. Attribute browsing shows checked IDs,
bindings, cardinalities and element contracts. These operations use source
loading and schema inspection without loading fact material or executing validators
or model calls. Draft browsing checks the target source without running its evolution.

Assertion browsing uses the authorised view of the selected validated root. Use
`ReadAttribute` from [ADR 0006](0006-storage.md) to list all entity/value
pairs, or select all values for one exact entity. Show the stable keys
and complete structural values, including reference links and available
presentation roles. Diagnose unknown attributes and absent requested
pairs. A declared attribute can list zero assertions.

`root entity show ENTITY` uses `ReadEntity` on that same view.
Show the exact key, optional [title](0005-contracts.md), and every current
attribute and value in canonical order. An empty assertion set here means the entity
is absent, even when other entities refer to it. Return a not-found
diagnostic. Neither lookup consults history.

Assertion and entity commands and projection
coverage use validated snapshots, following the same draft freshness and
failure rules as query execution below. Include revision and evolution
context in every response. Never combine target definitions with base data.

Projection list and show follow the source-only rules of schema browsing.
Show the public name, export, selector and ordered inputs. Include the
checked result contract in `root projection show` and its JSON response.
Use the structural description from
[ADR 0031](0031-typed-assertions.md#inspectable-products-on-read).
Link attribute IDs to their contracts and expose reverse uses, including
selectors. An unknown name is a diagnostic. Coverage lists selected entity
keys, their complete or incomplete status and all missing pairs in order.
Return the opaque input count with every coverage result, including
the enclosing summary for an empty selection. Label completeness as
availability of declared inputs. Include intermediate reference attributes
and nested paths in reverse uses. A known projection can select no entities.

Entity list groups the snapshot's assertions by exact subject in canonical
order, returning each key, optional title and distinct attribute IDs once.
Entity show also reports projections selecting that subject and coverage, plus incoming
and outgoing typed references. Each edge preserves source key, attribute,
asserted value, structural path within that value and target key. Traverse
records, active alternatives, optional values and list positions using
the value contract. Text matching a key creates no edge. Missing targets
remain visible from the source. These are derived reads over checked
assertions, with no additional persisted graph. CLI JSON, MCP and Web
share these read operations. Keep descriptions and coverage separate so
agents can discover the model even before a draft has a checked candidate.

Use the [source inspection result](0008-authoring.md#registering-a-projection)
for the selected snapshot. If projection discovery alone fails, return
otherwise available assertions and links with a located diagnostic in
place of projection information. Explicit projection commands report the
failure. Never bypass snapshot validation or substitute a different
revision when the snapshot itself is unavailable.

[Web projection details](0023-interaction.md) additionally request
[executed results](0011-validation.md) on the same validated snapshot.
Keep this a separate operation. Catalogue, reverse uses, entity inspection
and CLI coverage remain structural. Do not run projection bodies while
answering those requests.

For governed principals only the accepted root supports query execution.
Refuse draft selection, including a checked candidate. Use the bounded
proposal review in [ADR 0032](0032-principals-and-mandates.md) separately.
Suppress open-workspace and changed-path warnings for those callers.

For unrestricted local use, the following draft rules apply.

Query commands accept `--evolution ID` and then use the draft's latest saved
successfully checked candidate under the same rule as
[draft queries in Web](#kb-owned-domain-views): captured evaluation inputs must
match the current workspace, excluding only `target/views/` files. A missing
candidate is refused with `evolution.no-candidate` and a stale one with
`evolution.stale-candidate`; both name `kyyn-v2 evolution check ID`. An Accepted
evolution is refused: omit the option to read the accepted root. Never substitute
accepted facts or rerun the evolution.

Without `--evolution`, query commands read the accepted revision and add Warning
diagnostics for work that read omitted: `root.open-evolutions` names open
evolutions and `root.uncommitted-changes` names changed paths under `root/`.
These are advisory; the outcome and exit code are unchanged. Each inspection is
isolated: when one is refused or fails operationally, the read still answers, the
other warning is still reported, and `root.uncommitted-changes-unknown` or
`root.open-evolutions-unknown` says which inspection did not complete. Once the
root is selected, a refusal such as `query.unknown` carries the same `context`
and warnings as a success, so a name that exists only in a draft is answered with
the hint that leads to it.

#### Tool authoring bindings

For the accepted root and an evolution target, expose `Kyyn.Connectors`,
`Kyyn.Agentic` and each generated `Kyyn.Plugins.P_*.*` facade in the same
list/show/symbol commands. Omit internal request rows such as `KyynToolCalls`.
Agentic's question vocabulary is available through the selected SDK catalogue.

Tool bindings are generated from the selected plugin declarations and configured
instances, even before a tool is registered. Discovery inspects these bindings,
not the tool implementation; an incomplete or incorrectly typed helper must not
prevent the author from learning the contract. Selected schema/plugin declarations
and configuration must be valid where the generated types depend on them.
Use the same binding generator for discovery and execution.

Looking up SDK modules uses the catalogue for the selected environment. Listing
adds generated modules when their source context is buildable. If generated-module
compilation fails, retain available SDK documentation with
`guest.bindings-unavailable` and the cause; never claim a complete list or silently
substitute the host reference SDK for the KB's selected one. Showing an unavailable
generated module remains a refusal. SDK-only discovery may build separately so
broken authored code does not hide the documentation needed to repair it.

`Kyyn.Connectors.Tool` documentation states the entry signature
`Input -> Tool (Either FetchError Result)`, its imports and manifest registration
fields. Upstream `Agentic.Questions` documents judgement authoring; generated
`Kyyn.Agentic` exposes workflow interpretation and captured-read integration.

Keep the two capabilities separate so fixed discovery does not acquire compiler
or repository dependencies. The host contracts are:

```haskell
data WorkspaceApi :: Effect where
  InspectWorkspaceApi
    :: EvolutionWorkspace
    -> WorkspaceApi m (Either [Diagnostic] WorkspaceCatalogue)
  InspectRootApi
    :: SourceRoot -> ApiSelection
    -> WorkspaceApi m (Either [Diagnostic] [ApiEntry])

data ApiSelection = ListApiModules | InspectApiModule String | InspectApiSymbol String
data ApiOrigin = SdkOrigin | GeneratedOrigin | KbOrigin
data ApiEntry = ApiEntry ApiOrigin ApiModule

data WorkspaceCatalogue = WorkspaceCatalogue
  { workspace      :: EvolutionWorkspace
  , beforeRevision :: GitRevision
  , modules        :: [ApiModule]
  }
```

`WorkspaceApi` is porcelain. Discovery and evolution preparation share capture of
the declared base revision and target/change source selection. Discovery inspects
the target schema and metadata only; it does not open the old executable Root,
read facts, check a copied Before tree or require the base to equal current HEAD.
It remains useful while repairing an outdated workspace. Evaluation separately
loads the base's stored data through ADR 0010's structural snapshot checks.
Source inspection must not execute the evolution, validator or queries.

Reuse the target binding generator used by evolution execution. The compiler
source set consists of the required target schema closures, target-locked SDK
dependencies and those generated bindings; it has no Before source namespace. No new
hand-maintained signatures, metadata inventory or discovery-specific combinator
generator is introduced. `WorkspaceApi` obtains compiler-derived exports through
the guest description protocol; guest build tooling owns generation and inspection.
Only the three selected public generated modules enter the workspace catalogue;
codecs, entry adapters and private root bindings remain absent.

The binding generator emits `-- |` documentation alongside its public declarations.
Document `prepare`, migration operations and `edit` with their concrete target
types, phase ordering and per-operation rationale/report rules from ADR 0010.
Document each attribute handle with its ID, cardinality, declaration and
element type. Derive these details from the checked target contracts and metadata
already used to generate the bindings, not a separate documentation manifest.
Extend documentation coverage tests to these generated declarations.
Generated public declarations spell their types in the facade vocabulary already
presented by `guest module show` (`Attribute`, `Edit`, `Evolution`, `Rationale`),
using full schema module names and importing internals only for constructors.

The composition root supplies the selected SDK catalogue and workspace catalogue
to the same navigation functions. It installs WorkspaceApi and its source/compiler
handlers for selected-root/workspace discovery. Description inspection may reuse
ADR 0005's build-identity cache; it does not write the workspace or Git
refs, and does not save or check a candidate.
Each invocation describes its captured inputs, not a snapshot promised to remain
current after the command returns. Use the normal source-collision and diagnostic
rules rather than silently selecting one of two differing same-named modules.
In workspace-scoped human output, show declarations defined in each generated
module before its reexports: the workspace-specific operations are why the author
selected this context. JSON retains a flat symbol list with exact origins.

Prove discovery in a newly created
workspace with an intentionally invalid evolution body; same-schema and changed-schema
targets; empty and populated attributes; repair after an invalid target schema;
stale bases without a HEAD restriction; uncompilable old application source; and absence of
private generated exports. Assert that workspace-scoped declarations expose no
internal module qualifiers. Recording handlers must show no fact reads, candidate
operations, semantic validator calls or evolution execution. An installed CLI
journey must discover `prepare`, `edit` and a Target attribute handle, then use
those signatures to author and check a real evolution. Existing unscoped discovery
must continue to work without a KB, Git or compiler sources.

#### Private MCP sessions

`kyyn-v2 mcp serve` binds one KB and one caller to stdio. A trusted
launcher serving a [personal turn](0032-principals-and-mandates.md)
must require policy for each KB, for example

```text
kyyn-v2 --kb ./people --as sarah mcp serve --require-policy
```

Only `mcp serve` accepts `--require-policy`. Require exactly one nonempty
`--as` identifier with it. Reject repeated options, operator mode and
paired identity options. Without the flag, retain ordinary local policy
defaults. Close the server on end of standard input. Neither initialisation
nor tool arguments can set or replace the binding.

With the flag, refuse absent or invalid registration before initialisation
and on every call, including discovery. In each successful MCP operation
context, `policyRequired` records whether the launcher required policy.
`governed` records whether the accepted KB has policy. A local session
can have `governed = true` and `policyRequired = false`.

For each personal result require `mode = "principal"`, the principal
bound to that KB's child, both flags true, a nonempty accepted revision
and no draft. The revision can change between calls. Do not pin a turn
to the first answer. Discard mismatches and refusals without retrying
under weaker conditions.

Reserve stdout for protocol messages, including through shutdown.
Discovery tools describe
the manifesto, schemas, attributes, projections and registered queries.
Resolve each read against one fresh checked accepted revision under
[the caller’s mandate](0032-principals-and-mandates.md). A query takes its
input as a JSON value. Return the revision with the answer and keep host
diagnostics out of tool errors. Keep the tool catalogue explicit so adding
a CLI command cannot grant new MCP capabilities.

#### Personal tool invocation

A trusted launcher may enable individual KB tools on a private personal
child. The names come from host configuration for that KB. For example:

```sh
kyyn-v2 --kb ./people --as sarah mcp serve --require-policy --allow-tool prepareSkillsUpdate
```

Accept repeated `--allow-tool NAME` for distinct valid registration
names only with `--require-policy`. Reject duplicates and wildcards.
A valid name absent from the current registry contributes nothing.
Allow the session to start. Do not distinguish an absent name from a
withheld one in client-visible diagnostics.
Without names retain exactly the existing read catalogue. With names
add three fixed MCP methods. The existence of those methods reveals
nothing about which names the KB registers or permits.

| Method | Exact arguments | Successful result |
| --- | --- | --- |
| `tool_list` | `{}` | Permitted names and public descriptions |
| `tool_show` | `{name}` | Name, description and checked input and result contracts |
| `tool_execute` | `{name, revision, input}` | Checked JSON result under `value` |

Apply [tool mandates](0032-principals-and-mandates.md#grant-invocation-of-a-registered-kb-tool)
in the same application operations as governed `root tool list`,
`show` and `execute`. List and show never execute a helper. Keep
implementation symbols, model settings, connector details, source,
blob paths and internal diagnostics private.

The host checks the entire checked result contract before listing,
showing or executing a tool for a governed principal. Exclude tools with
a reachable nominal `BlobRef`, including a scalar, a nested reference
or a reference in an unused alternative. Omit them from lists and give
the same refusal as an unknown name for show and execute. Do not resolve
or attach local files on this path. This restriction leaves operator and
ordinary ungoverned local access unchanged. A string can still contain
a path. Trusted authors must also keep private data out of public text.

Pass only the domain input to the public contract. Reject extra envelope
fields. A principal key
inside domain data cannot change the binding.

The trusted client supplies the revision from the reviewed tool contract
for this KB and caller. Keep the revision and the KB binding outside
model control. Resolve the current accepted revision on every call.
Before any tool effect, require an exact revision match on execution
and a fresh grant for that name. A stale revision requires rediscovery
and a new decision to invoke, even for an unrelated accepted evolution.
The revision is a precondition, never authority.
No server-side listing token or session-wide snapshot is
needed. The local CLI resolves and checks the current contract and
input in one invocation.

Finish an admitted invocation against the same immutable code, policy
and configuration. Changes after admission apply to the next call.
A revision does not freeze captured evidence or model answers. Return
the normal checked personal context, including that invocation's
revision. Discard invalid or expired responses. After a timeout, lost
reply or stale selection never automatically retry a tool. An external
request may already have occurred. Return bounded failures without
provider bodies or guest exceptions.

The personal host bounds input and result sizes and sets a deadline
before enabling a tool. Reject oversized input before dispatch and
discard oversized replies. Expiry ends the session. These limits cannot
bound work already performed. Kyyn creates no durable tool run or spend
ledger. A host needing an audit trail records principal, KB, tool name,
revision and outcome privately, using an unknown outcome after loss of
contact. Omit arguments and results. Model calls retain the
[existing limits](0028-agentic-workflows.md). If an enforceable spend
cap is necessary, require it at the provider or leave the tool disabled.

#### Personal assertion changes

Keep personal writes off by default. Allow a trusted launcher to select
one of two modes on a policy-required child bound to one principal.
Reject both together, either without `--require-policy`, and combinations
with `--allow-tool`. Keep ordinary reads on the preview child and add the preview
method. The commit child advertises and dispatches only
`assertion_commit`, with `readOnlyHint` false.
Only the trusted host uses these sessions. It can obtain suggested edits
from the ordinary conversation before opening the preview child.

| Launch option | Method | Exact arguments |
| --- | --- | --- |
| `--preview-assertions` | `assertion_preview` | `{revision, edits}` |
| `--commit-assertions` | `assertion_commit` | `{revision, edits, review}` |

Use one nonempty ordered step. Each edit has `operation`, `entity` and
`attribute`. Use the registered attribute binding and entity key.
`assert` and `withdraw` also require a JSON `value` checked against the
accepted attribute contract. `withdrawOne` takes no value and requires a
single-valued attribute. Reject extra fields. Use a fixed host rationale
and empty evidence. Exclude source, arbitrary expressions, files, recipe
state and caller selection. Before enabling this path the host sets
and documents limits on request and review size, duration, pending
review lifetime and preview attempts per person. Never silently omit or truncate changes.

The host takes the base revision from the current authorised read.
Require an exact match on both calls. Resolve policy and the accepted
snapshot afresh. Share the assertion planner, full validation and
[mandate checks](0032-principals-and-mandates.md#confirm-a-personal-assertion-change)
with governed CLI proposals. Split planning from workspace creation.
Preview returns canonical `edits` and `review` with originator, base,
ordered typed actions and per-step additions and removals. Use stable
ordering for sets. Retain the checked values without a round trip
through display text. A review is data and confers no authority.

Open the commit child only after the trusted host has consumed a matching
human confirmation. Pass the saved values directly. Repeat planning,
compare the complete checked review and ordered edits, and refuse any
difference before submission. Create the ordinary assertion-only Ready
proposal and apply the [acceptance checks](0012-acceptance.md) to that
same reviewed candidate. Check correspondence again on the candidate
used for publication. Never accept a workspace merely by ID.

Return the accepted evolution ID and published revision on success.
Use the normal personal context with that new revision and no draft.
Report acceptance separately from verification. Open a fresh read
session as the same person to verify the result through an authorised
KB query. If the read fails, hides the value or observes another revision,
report verification unavailable. Never infer success from the preview.

Return bounded failures without raw validation or workspace diagnostics.
Distinguish a stale base from a generic refusal without disclosing hidden
values. Submission and acceptance are separate operations. A failure
after submission can leave a workspace for ordinary operator inspection.
Never attach the consumed
confirmation to that workspace or accept it automatically. A lost
reply can also mean publication succeeded. Record the outcome as
unknown, never automatically retry or reuse the confirmation, and use
fresh authorised reads to establish current state. A matching value alone
does not prove which request published it.

#### KB selection and initialisation

`kyyn-v2 kb show` reads the accepted KB's optional `manifesto` field from
`root/kb.dhall`. JSON `result.manifesto` is the plain Text or `null` when
omitted. Indent human-readable lines and replace terminal controls. The
Web index displays escaped plain text when present and labels a selected
draft's manifesto explicitly. Governed reads use the accepted view only.

`kyyn-v2 --kb PATH kb init` creates a KB with an empty attribute list and
a zero-byte `root/assertions.jsonl`, then commits its validated root. PATH
may not exist yet. It returns the commit revision, branch,
absolute KB path and checkout synchronization status. Human output points to
`evolution new` as the next step. Initialization follows the ordinary exit table:
success 0, refusal 1, operational failure 3, published-but-unsynchronized 4.
Exit 4 includes a `git restore` command scoped to the initialized root, not a new
initialization recovery registry. ADR 0012 owns preparation/publication ordering.

All KB-scoped commands share `--kb PATH`, defaulting to `.`. Resolve relative
paths against the invoking process's working directory. The path selects the KB
directory itself; discover its containing Git repository and derive the KB's
repository-relative prefix internally. Ordinary use needs no separate
`--repository` argument. If the selected directory is not a KB, return an
actionable error rather than creating one or searching for another KB. Explicit
`kb new` owns creation; installation-level operations do not require a KB.
There is no remembered active KB or global selection state.

```sh
kyyn root schema list
kyyn --kb knowledge/sales evolution list
kyyn --kb knowledge/training root schema list
kyyn --kb /path/to/kb evidence fetch microsoft sales-mail
```

A KB may occupy a repository root or a subdirectory; several KBs may share a
repository. Each has its own root, evolutions, plugins and checkout-local secrets.
They share repository history and branch HEAD. Under [ADR 0012](0012-acceptance.md),
acceptance updates the selected KB's root/archive while preserving unrelated
content. Advancing HEAD for one KB also makes another KB's older Before revision
outdated, even if its files did not change. Update that evolution's Before and
prepare/check its candidate again; there is no per-KB HEAD exception. Separate
repositories provide independent histories.

Use consistent verbs: `list` returns a collection, `show` inspects one item,
and `check` validates. `evolution check` captures and evaluates the current
workspace, saves its candidate, then runs candidate validation and required
examples. There is no separate public `evaluate` command. `accept` freshly checks
and publishes the saved candidate without rerunning the evolution. Incomplete
checkout synchronization supplies Git repair instructions under ADR 0012.
Inspection never implicitly fetches
evidence, accepts a candidate or invokes a sink.

For checked and archived reports, `evolution show` and the report returned by
`evolution check` preserve [ADR 0010](0010-evolutions.md#observation-and-report-contract)
step order and origin. Human output groups verified source operations and
observed data changes under the step rationale and evidence. JSON exposes
`sourceEffects` on each step with operation, subject kind, identity where
applicable and backing paths. Preserve existing data changes and plugin
details. Resolve package references via the report's plugin list. Use
`[]` for a checked empty list. An unreadable report is a located error.
History listings preserve readable entries and report failures by evolution
ID and path. A direct request for the broken report returns that error.
Expose unmatched claims by step and unclaimed changes at report level.
A scope mismatch fails validation and saves the new report for inspection.
A failure to evaluate leaves any earlier capture explicitly identified.
The existing `commit.paths` format is unchanged. Every backing path resolves
to a repository-relative entry in that preview when available.

`evolution show` for an unaccepted evolution with a saved candidate, and a passing
`evolution check`, report the paths acceptance would commit under ADR 0012's
[planned commit paths](0012-acceptance.md#planned-commit-paths). JSON carries them
as `commit.paths`, each with `path`, `change` (`added`, `modified`, `deleted`) and
`reason` (`knowledge`, `source`, `formatting-only`, `mode-only`, `workspace`).
Human output groups them by reason and abbreviates the formatting-only and
workspace groups. The preview is advisory: when it is refused or fails
operationally, the command keeps its report and outcome, omits `commit`, and adds
Warning diagnostics led by `evolution.commit-preview-unavailable`. `show` loads
the saved candidate once for both the report and the preview, so a candidate that
cannot be loaded is reported as it was before the preview existed. Connector `fetch` is for source
connectors; sink invocation belongs to explicit output publication under ADR 0017.

| Result of evolution check | Saved result | CLI outcome |
| --- | --- | --- |
| Schema/entry compilation or transformation refusal before materialization | No new candidate; any earlier saved candidate remains unchanged | Refused, exit 1; explicitly says no new candidate was produced |
| Candidate validator/query compilation, semantic validation or required example rejection | New candidate and diff retained for inspection | Refused, exit 1; explicitly identifies the saved candidate as failing checks |
| Checks pass | New candidate and diff retained | Succeeded, exit 0, including warnings |

Operational failures remain Failed/exit 3, not successful checks. `show` inspects
the latest saved candidate; following a pre-candidate refusal that can still be
an earlier result. The refusal says so rather than reporting that earlier result
as freshly checked. Checking does not mark a workspace Ready or move HEAD.

Shared options and human/JSON result conventions must behave consistently across
groups. Commands support scripting without mandatory interactive prompts;
results go to stdout, progress/errors to stderr, with meaningful exit codes.
Human output explains the operation and next action, not internal interpreter or
compiler stages. Add commands for demonstrated user tasks, not merely because
another kernel function exists.

For the first CLI, selection uses the checkout's HEAD, with the current local
branch passed explicitly to acceptance. There is no branch override.
Detached HEAD is a branch-selection refusal (`git.detached-head`) for these
operations: there is no local branch to pass to publication. This is not a
`CheckoutMismatch` with an invented branch. The kernel still checks for a branch
change between selection and publication.
Snapshot reads and creation receive a resolved commit ID; `evolution new --before`
may select an explicit full commit ID. `root show` checks the selected root before
returning its structural value; `root check` returns the check report without the
browsing payload. Creation emits a stable evolution ID, workspace path and selected
Before revision in both human and JSON output, not a name-based selector.
The generated ID follows [ADR 0010](0010-evolutions.md), for example
`000001-add-review-status`; subsequent commands take that complete ID.
Ready/Draft operations do not implicitly evaluate or check.

The CLI adapter renders domain values into one JSON envelope:

```json
{"outcome":"Succeeded","result":{"evolutions":[]},"diagnostics":[]}
```

Root browsing and query commands add a top-level `context` with `revision` and
`evolution` (null for the accepted root), as the HTTP envelope does. It is
present for every result shape, including scalar and list query results. Record
results also keep the `context` field inside `result` that earlier versions wrote.

`--json` emits this structured command result on stdout, including diagnostic
objects for refusals/failures. Human mode writes results to stdout and diagnostics
to stderr. Parser help/usage retains optparse-applicative's standard presentation.
Diagnostics preserve severity, code, message and structured location. Exit codes
are 0 for success, 1 for domain refusal, 2 for invalid CLI usage, 3 for operational
failure, 4 for a successful acceptance requiring checkout repair, and 130 for user
interruption. An already-Accepted local manifest is a domain refusal (exit 1).
Code 4 must retain the
accepting revision; it is not an invitation to reapply the evolution. These exits
render [ADR 0019](0019-failures.md)'s outcomes rather than adding domain states.

The host composition root obtains `user.name` and `user.email` through Git
plumbing in the selected repository. Git resolves local, global and included
configuration; the host supplies its HOME/XDG configuration locations explicitly.
Both author and committer use that configured identity, with the host's current
clock time in explicit commit metadata. There is no CLI or author/committer
environment override path. Missing/blank identity is an actionable refusal before
compilation or mutation; local readiness diagnosis precedes identity lookup.
Malformed configuration is an operational failure. The plumbing operation is:

```haskell
data GitUser = GitUser String String -- configured name and email

readUserIdentity
  :: Git :> es => Repository -> Eff es (Either [Diagnostic] GitUser)
```

HOME/XDG forwarding applies to every Git plumbing call, so global configuration
is visible beyond identity lookup. Existing explicit options still govern the
kernel's operations: `commit.gpgsign=false` for commit construction,
`--no-ext-diff`, `--no-textconv` and `--no-renames` for comparisons,
`--no-filters` when writing blobs, and `-z` for path records. Checkout restoration
follows the user's conversion settings. Configured hooks, including a global
`core.hooksPath`, remain enabled and receive the same explicit process environment
(empty PATH); their failures follow the Git publication/checkout outcomes.

The composition root resolves the installed host assets, Git and Nix executables
explicitly. Compiler, preprocessor and dependency paths belong to the KB flake's
build, not host-installed compiler state. KB-scoped guest discovery describes the
selected build; outside a KB it reads only the reference catalogue. Evolution
listing, state changes, archived inspection and plugin source installation do not
require compiling a guest. Host configuration/path resolution and interpretation live in
`kyyn`; parsing and pure rendering live in `kyyn-surfaces`. Shared application
workflows live in porcelain capabilities, reusable by CLI, MCP and Web.
Surfaces do not compose root opening, validation or evolution execution themselves.

### KB-owned domain views

Web serves two kinds of page. Host-owned inspection pages show the model, facts,
queries and evolutions of any KB.
KB-owned domain views present results to readers who never author a KB. A domain
view is ordinary HTML and JavaScript, not a host-defined widget vocabulary, a
guest HTML renderer or an extension to the inspection pages.
[ADR 0023](0023-interaction.md) owns the inspection pages;
[ADR 0008](0008-authoring.md) owns view declarations.

`kyyn-v2 web serve [--port PORT] [--evolution ID]` serves one selected KB until
stopped. Bind to `127.0.0.1`, default port 8080; `--port 0` asks the OS for an
available port. Report the actual address after binding. A busy requested port is
a diagnostic, not a silent move to another port. No global daemon, automatic
browser launch, public binding or authentication service is required. Use Warp
and WAI with an explicit router over WAI's decoded `pathInfo`; no Servant API or
second application engine sits between HTTP and porcelain operations.

The domain-view routes are:

| Method and address | Meaning |
| --- | --- |
| `GET /kb/` | Host-generated index of declared view names, descriptions and links; identifies accepted or draft context |
| `GET /kb/views/<name>/` | The declared entry page |
| `GET /kb/views/<name>/<asset-path>` | A view file relative to that entry page's directory |
| `POST /kb/queries/<name>` | Invoke a named query with its JSON argument in the request body |
| `GET /kb/kyyn.js` | The explicitly included browser helper script |

Redirect a declared view's URL without its trailing slash to the slash form so
relative asset links resolve consistently. Unknown routes, views and assets are
404 diagnostics, not a fallback index page. Unsupported methods are 405 with the
allowed methods. Page directories are not listed. Resolve accepted pages and assets only within the captured source tree; resolve
draft pages and assets only within the selected target/views tree. In both modes,
restrict reads to the declared view's directory;
reject absolute paths, traversal components and symlinks. Never expose a general checkout,
`.kyyn/`, stored facts or recipe state as a filesystem tree. The declaration's
source-relative page path must be beneath its dedicated `views/<directory>/`
subtree and selects the asset directory, not arbitrary host paths. The `views/`
subtree is retained as KB/evolution source but excluded from guest build capture
and source identity; changing HTML or CSS does not rebuild executable guests.
Serve HTML, JavaScript, CSS, JSON, common images and fonts with their corresponding
media types; unknown file extensions use `application/octet-stream`. Host-generated
index text is HTML-escaped. URL components are encoded independently.

#### Accepted snapshots and live draft pages

Normal requests resolve the accepted revision afresh. Each request selects its
root once and uses that root's captured source, declarations, query contracts and
data throughout. Acceptance therefore appears on the next refresh; uncommitted
working-directory edits do not. Queries have no result cache. Existing immutable
guest build reuse remains valid and is not query-result caching. Static files and
query responses use `Cache-Control: no-store` so browser caching does not hide a
newly accepted source or result.

`--evolution ID` serves the draft's declared pages and assets directly from
`target/views/`. Resolve the view declarations from the draft's `target/kb.dhall`
without compiling or checking its Haskell/evolution. The index, page files and
`kyyn.js` catalogue remain available before any successful evolution check and
when a check fails. They require a readable view declaration and an existing,
confined file; malformed declarations or missing files still return diagnostics.
Edit HTML/CSS/JavaScript, refresh the browser, and see the edit without a check.
Domain-view editing has no automatic browser refresh or file-watcher requirement.
Recipe run pages poll the local recording as specified in [ADR 0023](0023-interaction.md).

Draft queries separately use the latest saved successfully checked candidate.
Before invoking a query, compare its captured evaluation inputs with the current
workspace, excluding only `target/views/` files. All other captured inputs,
including the base, evolution metadata, change helpers, Haskell, configuration
and `kb.dhall`, must still match. A missing, invalid or stale query candidate
returns 409 with `kyyn-v2 evolution check ID` as the next step. This affects query
requests, not the ability to view a draft page. Never substitute accepted facts
or a failed candidate's result, and never silently rerun the evolution.
Successful rechecking makes that candidate available on the next query request.

Live page files can be newer than the queried candidate. This is a labelled
authoring preview, not a claim that page and data were checked together. No
view/query compatibility check detects type-compatible semantic disagreements.
The index and response context identify the draft; static responses carry the
evolution ID and base revision in `X-Kyyn-Evolution` and `X-Kyyn-Revision` headers
without injecting page markup.
An accepted evolution is no longer a draft selection: restart without
`--evolution` to browse the accepted root.

This preview-only freshness comparison does not change ADR 0010 capture or
acceptance. Pages/assets remain part of the complete checked candidate and
accepted source. Acceptance still requires all captured inputs to match,
including `target/views/`: after page edits, check again before accepting.

Accepted browsing has request-level consistency, not a browser-session snapshot. A page loaded
before acceptance may make its next query after acceptance; that request uses the
new accepted root. Separate requests may therefore have different contexts.
For domain queries, no implicit revision pin, snapshot session, live-update channel or result cache is
introduced. A query composing several calculations still uses one selected root
throughout its execution, as ADR 0017 requires.

#### Query transport and browser API

Only named queries supply KB data to a domain view. No raw assertion,
connector, tool, recipe-run, secret, sink or mutation endpoints are exposed by
this server. Handlers reuse root selection/checking, query lookup, argument
checking and `RootExecution.queryRoot` through shared porcelain operations. They
do not invoke CLI subprocesses or reimplement domain checks. An unknown query
retains the ordinary `query.unknown` diagnostic; malformed or ill-typed arguments
retain structural diagnostics from the existing checker. A checked argument is
constructed only after matching the selected query's input contract.

The POST body is the argument value itself, encoded as `application/json`, not
Dhall text or a wrapper containing executable source. Unit arguments use `{}`.
Use the same structural JSON value conventions as query invocation/results,
including tagged alternatives and exact scalar representations. JavaScript does
not infer Haskell constructors or coerce URL strings into numbers, dates or unions.

HTTP returns the normal `outcome`, `result` and `diagnostics` response envelope,
with a separate top-level `context` describing the selected accepted revision or
draft evolution and its base revision. This context contains `revision` and
`evolution` (null for accepted browsing); it does not mint a browser-session or
snapshot token. `result` is the query's value without
adding fields to authored records. Preserve the shared diagnostic codes/messages
and locations. Successful queries use 200; malformed JSON, unsupported argument
values and checked application refusals use 400; unknown query/view/asset uses
404; an unavailable or stale draft query candidate uses 409; operational failures use 500.
Unsupported request media types use 415. Failure returns diagnostics rather than
an empty successful value. Static-file successes contain file bytes; HTTP errors
use the same JSON diagnostic envelope.

The host serves a plain script at `/kb/kyyn.js`. Pages opt in with a normal script
tag; the host never injects it or rewrites the authored page. It provides exactly
these author-facing functions (private helper representation is unspecified):

```javascript
// Resolves to the query value; rejects an Error carrying outcome, diagnostics,
// HTTP status and selected context on an unsuccessful response.
await kyyn.query(name, args)

// Returns a URL for a declared view, encoding its URL parameters.
// Throws for an undeclared name; uses declarations from the script's context.
kyyn.viewUrl(name, params)

// Returns URLSearchParams for the current page URL.
kyyn.params()
```

The script contains the selected view-name catalogue needed by `viewUrl`; it
contains no query results or raw root. `query` sends JSON to the named endpoint
and checks both HTTP status and response outcome. Transport/JSON failures reject
explicitly. `viewUrl` accepts a `URLSearchParams` or a record of string parameter
values; it does not declare, validate or type those parameters. `params()` permits
ordinary `.get`, `.getAll` and iteration semantics. The page decides which
parameters to pass to a query; the host checks types only at that query boundary.
No default-view declaration or view-to-query dependency registry is introduced.

#### Boundary and verification

Domain views are trusted KB-authored pages. The local read-only server does not
promise browser network confinement or isolation between authored pages. It
hosts no mutation endpoints. Static publishing is a separate decision, not a
hidden prerequisite for this surface. Do not enable permissive cross-origin access to the local query endpoint;
loopback binding is not a claim of hosted or multi-tenant security. Before serving
any route, require exactly one valid `Host` authority matching `127.0.0.1` or
`localhost` and the actual bound port (the HTTP default port may be implicit only
when it equals that port). Reject missing, malformed, duplicate or different
host/port authorities with 400. Do not trust forwarded-host headers. This prevents
DNS rebinding from presenting another hostname as the local query origin.

An installed journey must start from the guide and CLI discovery: declare a view
in an evolution, serve its page and `kyyn.js` before checking, and confirm queries
report that no checked candidate exists. Check it, call a named query, and receive
ordinary diagnostics for wrong arguments and an unknown query. Edit HTML/CSS and
see the changes on refresh without checking; queries still use the checked data.
Break guest/evolution source: pages remain available while queries request a new
check. Verify that page edits still require checking before acceptance. Accept and verify the accepted data/page; change accepted head while the
server runs and verify refresh observes it. Verify that accepted serving ignores working-tree
edits and asset traversal cannot read outside the selected view directory in
either captured or live-draft mode. Reject page declarations outside dedicated
`views/` subdirectories and prove a view-only edit reuses the guest build. Test
Host-header rejection, including a foreign hostname resolving to loopback and a
wrong port. Exercise the helper's query errors, encoded
view links, undeclared-name failure and URL-parameter behavior. These checks do
not require the workbench, static publishing or a view/query type-link checker.

### Interactive flow operations

The `kyyn-v2 flow` command group and matching MCP operations expose interactive
instance start, inspection, fulfilment, awaiting outcomes, cancellation and
external-harness completion. [ADR 0030](0030-interactive-agentic-workflows.md#interactive-flows-have-a-durable-lifetime)
owns their typed contracts, authority, parent/child behaviour and persistence.
`kyyn-v2 flow worker` runs the selected KB's foreground worker; it does not start
Web or accept evolutions. These operations follow the ordinary KB-selection and
checked-input conventions above. Manual fulfilment records its actual CLI/MCP
origin. Web only observes instance state and execution attempts.

### MCP and inspection pages

The CLI's `plugin connector method list/show` resolves registered readers and
inspects their Haskell contracts without invoking a reader. Both allow
`--evolution ID` for inspecting target configuration. `execute` accepts only an
accepted instance, with `--input DHALL` decoded hermetically against its inspected
input contract. A type mismatch retains the normal Dhall diagnostic. Results are
rendered as Dhall by default and structural JSON with `--json`. Unknown methods
and unfetched or malformed evidence remain explicit errors (ADR 0015); the command
neither acquires evidence nor edits the root.

`root tool list/show` discovers registered KB helpers, including a draft target
with `--evolution ID` for operators or ungoverned local use. Governed
principals see only [permitted accepted tools](#personal-tool-invocation).
`root tool execute NAME --input DHALL` invokes only the
accepted declaration. Input and output follow the same Dhall/JSON conventions
as connector methods. Listing and showing compile/check declarations but do not
run the helper or read evidence. Guest discovery exposes the generated authoring facades independently of this
registered input/result discovery.

Tool diagnostics use `tool.unknown` for a missing registered name,
`tool.preparation` for invalid source assembly, and `tool.failed` for the helper's
own top-level `FetchError`. A helper can catch a plugin method's typed failure
instead of returning it. An impossible instance/type/method request from a guest
is a protocol failure, not another user-facing tool state.

Limit the private personal child to [session reads](#private-mcp-sessions)
and explicitly selected [KB tools](#personal-tool-invocation) or
[personal assertion operations](#personal-assertion-changes).
For broader authoring surfaces, MCP exports relevant named typed methods
and selective discovery, using generated
JSON Schema and structured results. Expose exact source contracts as resources
or files for agent adoption too. The MCP tool specification supports input and
output schemas; do not reduce everything to one untyped command-string tool.
Expose snapshot queries, registered KB investigation tools, plugin methods and
operations on prepared evolution workspaces under ADR 0008; validation is also
an entry point, ordinarily invoked by Kyyn.
Output discovery/preparation and explicit sink invocation follow ADR 0017.
No separate generic KB-tool lifecycle
or proposal-submission effect is needed. Plugin acquisition methods may be exposed
directly without implying a change to accepted knowledge.

For evidence investigation expose configured instances, current evidence enumeration,
payload inspection/export and plugin-specific methods. Registered KB helpers have
the same typed discovery/invocation experience. Agents need not read the Kyyn
repository or write MCP adapters to compose them.

Recipe inspection shows instructions or flow plus typed state. Evolution review
shows the selected recipe and actual fact/state changes, including state-only
proposals. Reading evidence changes nothing in the accepted root and an empty
capture does not declare a task complete. [ADR 0014](0014-evidence.md) owns this
boundary. The [user guide](../../docs/guide.md) describes the authoring workflows.
[MCP tools](https://modelcontextprotocol.io/specification/2025-11-25/server/tools)

MCP and CLI provide discovery, authoring, checking and acceptance. Web's
inspection pages show the same state through the same operations; they are
read-only and defined in [ADR 0023](0023-interaction.md).

Recipe runs use ADR 0028's RecipeRunStore through shared CLI/MCP reads:
`run list [--recipe NAME]`, `run show ID` and `run clear ID`.
These KB-local recording commands do not open or validate the current root.
`show` prints the captured header, derived activity/outcome and draft link when
present. Event paging is the Web viewer's read operation.
Starting a run retains `root recipe run NAME`; it reports the run ID and browser
path as soon as recording starts, and reports the resulting draft on completion.
Web routes and live/playback presentation belong to ADR 0023.

Record browsing uses host-side checked structural values and snapshot
store operations. Titles, timelines and badges consume the checked role metadata
from `CheckedContract` under ADR 0005, not a separate reading or re-inspection of
authored source. Structural filtering/sorting does not require a fresh guest
invocation for every table interaction. Domain interpretation, policy comparisons
and business calculations are explicit named guest queries; do not duplicate
them in a host query language or browser code. An explicit query evaluates the
selected snapshot; no query-result cache is required. Displaying an already
prepared artifact is a separate operation, not an implicit cached query result.

Record/query browsing is independent of output sinks. Output controls select a
declared renderer/sink binding, prepare its typed input, and explicitly invoke it
when the caller wants to update an external output. Refreshing a view or inspecting
a query result never invokes a sink. Renderers may compose multiple queries; the
generated registration and preparation contract is owned by ADR 0017, not a
browser-side query graph or a separate UI renderer registry.

Output inspection exposes the query argument/result contracts and the sink's
options/default/result contracts. CLI `root output preview` uses `--input` for
query arguments and performs no writes. `root output publish` accepts the same
query arguments plus separate `--options` for the sink; both are Dhall checked
against their own contracts. Omitted query input is allowed for a unit argument;
omitted sink options select the plugin-declared default. MCP and Web expose the
same separation rather than a single merged parameter object. The host has no
generic `--path` flag for publishing: destination overrides belong to the selected
sink's options. ADR 0017 owns execution and path resolution.

## Alternatives and consequences

Reject CLI-only as a workaround for an internal codec problem, and reject MCP-only
as the core application API. User confirmation belongs to explicit
operation intent/configuration, not assumptions that one transport is human and
another cannot be. Initially local single-owner use; do not imply multi-tenant web
security. Bind locally.

## Verification

The same request via CLI or MCP produces the same domain result and transition,
and Web shows the same state. Interface coverage follows user journeys, not
mechanically identical commands and pages.
Listing evolutions does not build or start guests or plugins. A fresh agent can discover
one relevant tool without receiving the entire installed catalog. A human can
follow a report change from the pages an agent links, without reading protocol
envelopes.
