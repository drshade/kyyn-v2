---
id: 0008
title: 'Domain authors write typed functions, not adapters'
---
# Domain authors write typed functions, not adapters

## Context

A cleaner wire is insufficient if every helper imports a parser, constructs
request envelopes, repeats schema declarations and writes an IO entry point.
The training-session helper should talk about sessions and people.

## Decision

The KB owns `flake.nix` and Nix's `flake.lock`, including its compiler, Kyyn SDK
and author-selected libraries. Dependencies are authored inputs to ordinary
code/configuration evolutions; a second Kyyn dependency lock is not introduced.
The guest build helper derives descriptions and generated bindings from checked
exports before compiling their consumers (ADRs 0002 and 0005). Authors do not
implement describe framing or maintain schema JSON. Private library types may be
arbitrarily rich; only types crossing Kyyn's boundary must lower to its supported
contract algebra. Trusted authors are responsible for the declared purity/effect
roles; they are not a promise of runtime I/O confinement.


The authored surface consists of ordinary Haskell schema/code modules, generated
bindings, pure functions, and explicit host-capability operations. Under the
selected Haskell schema authority in ADR 0005, bindings refer to authored
domain types; generated declarations are only genuinely derived adapters or
projections, never a replacement authoritative set of domain types.
Kyyn generates entry adapters, codecs, transport calls and typed registration
wrappers. No authored `main :: IO ()`, manual JSON/Dhall decoding, response IDs,
paths to runtime artifacts or printer callbacks for ordinary KB tools.

Group the installed author API by concept:

- `Kyyn.Schema`: the `Root` alias, attribute declarations, entity keys, cardinality and schema metadata/roles.
- `Kyyn.Validation`: diagnostics, locations, severities and validation reports.
- `Kyyn.Query`: abstract queries, the projection and
  attribute reads of [ADR 0031](0031-typed-assertions.md).
- `Kyyn.Evolution`: evolution composition, the guest KnowledgeBase/recipe vocabulary,
  rationale and evidence, reexporting editing vocabulary.
- `Kyyn.Edit` and `Kyyn.Optics`: focused editing and optics sub-vocabularies.
- `Kyyn.Plugin`: abstract Program and evidence-snapshot handles, evidence changes and typed acquisition failures.
- `Kyyn.Plugin.Host`: typed acquisition, captured-read and login capabilities.
- `Kyyn.Recipe`: recipe inputs and declarative assertion-edit proposals.

These are facades over the existing definitions, not new nominal types. Keep the
shared `Kyyn.Types.*` wire profile available to host/runtime code but outside the
author catalogue. Execution adapters, Program interpretation, CheckResult and
checkReport, query read instructions/local handlers, the handle constructor,
EvolutionOutput and evaluateEvolution are implementation APIs, not facade exports.
Existing internal modules and the shared profile remain their home; do not add
duplicate wrapper types merely to hide them from discovery.

Schema sources import Kyyn.Schema, validators import Kyyn.Validation, and queries
import Kyyn.Query. Authors import Kyyn.Schema separately when constructing facts.
Generated Kyyn.Workspace.Evolution reexports only Kyyn.Evolution alongside its own
workspace-specific combinators, not a mixed collection of schema/runtime modules.
The installed catalogue derives its module inventory only from kyyn-sdk's public
facade list; shared-profile package exports are not a second author inventory.

Plugins import `Kyyn.Plugin` for registration/data vocabulary and
`Kyyn.Plugin.Host` for payload-parameterized capabilities and helpers.
The compiler derives contracts from ordinary authored signatures; no generated
payload-specific module is needed to typecheck a plugin. Authors use ordinary
`do` notation and explicit typed snapshot arguments. SDK helpers inject requests
into the selected row; private generated adapters supply codecs and transport,
not another author-facing API. [ADR 0009](0009-capabilities.md) owns the algebras
and [ADR 0015](0015-plugins.md) owns signature-derived registration.

KB-authored code has these entry-point kinds:

| Entry point | Result and boundary |
| --- | --- |
| Query | Answer or view over the selected snapshot, without proposing a change |
| Evolution | Produce a candidate through the [pure transformation contract](0010-evolutions.md#pure-evolution-execution), never implicitly accept it |
| Validation | Pure checks of supplied root/config values, returning diagnostics |
| KB tool | Compose captured-evidence reads and [model judgements](0027-judgement.md), without evidence acquisition, sink calls or root mutation |

A report is a query result. Agent-facing operations expose queries, KB tools,
plugin methods and evolution workspaces. A KB tool is an authored function, not a
second proposal-authoring workflow. Plugin methods remain integration operations;
acquisition need not propose knowledge. ADR 0010 defines evolution composition.
An output declaration binds a registered query name to a typed plugin sink,
as defined in [outputs](0017-outputs.md). Renderer is the role of that query,
not a second export registry or an effectful KB tool. It can compose
multiple queries. Generated output adapters prepare values; a separate host
operation invokes the sink. Queries remain independently discoverable/callable.
Each evolution workspace has a single `evolution` binding; reusable helper
selection and arguments are expressed in that source, such as
`evolution = importSales September`. Evaluating a workspace does not require a
separate named-entry/arguments manifest. Query and plugin method arguments remain
ordinary typed request data; this convention concerns evolution authoring.

Authors also export the pure `SchemaMetadata` value defined in
[ADR 0005](0005-contracts.md), alongside their schema. It attaches KB-defined
roles to actual fields across the selected attributes.
The host uses those roles for titles, timelines and badges without knowing the
domain model. This is checked interpretation metadata, not a second copy of field
types. The initial name-based field references are validated against extracted
declarations; moving them into Haskell does not by itself make them typed lenses.
Kyyn generates the metadata entry/transport; authors supply no IO entry point.

Registration binds one name and description to an implementation with a checked
request/result contract and declared capability requirements. Fixed plugin functions
(description, health, configuration checks) coexist with explicitly registered domain methods. “Dynamic”
means discovered from the installed program rather than compiled into the
kernel; it need not mean mutable registrations during an invocation.
Related connector methods and account-setup declarations live in one authored
plugin package under ADR 0015. Authors do not split authentication, mail and
meetings into separately distributed plugins merely because their effects differ.
They distribute source; Kyyn's installed toolchain generates and builds the adapters.
Connector methods are advertised under a plugin-defined connector type. Generated
caller bindings select a named instance under that plugin; the host verifies its
type and supplies that instance's typed configuration, as specified in ADR 0015.
Two configured instances of the same type share code, not configuration or identity.

In the **guest authoring API**, a generated method handle fixes its input, output
and request algebra. Registration cannot attach an unrelated function to it:

```haskell
data Method requests input output  -- generated handle; constructor private

registerMethod
  :: Method requests input output
  -> (input -> Program requests output)
  -> RegisteredMethod requests
```

`RegisteredMethod` hides the individual input/output types only after this check.
The selected `Program` representation is explained in
[capabilities](0009-capabilities.md). Generated handles contain the matching
adapter/codec information; they are not unchecked user-authored phantom casts.
Pure calculations can be lifted into a method without acquiring host capabilities.

The **host** cannot use those native Haskell input/output types. Discovery carries
a structural counterpart, generated from the same contract authority:

```haskell
data MethodDescriptor = MethodDescriptor
  { identity       :: MethodIdentity
  , inputContract  :: CheckedContract
  , outputContract :: CheckedContract
  , capabilities   :: [CapabilityId]
  }

data QueryDescriptor = QueryDescriptor
  { name           :: QueryName
  , inputContract  :: CheckedContract
  , outputContract :: CheckedContract
  }
```

`MethodIdentity` locates an entry in a particular code/package context, not just
a globally meaningful string. `QueryDescriptor` is instead a **root-local name
and contract** description, with construction restricted to snapshot queries.
It permits only pure computation/selected-snapshot reads. Its input and output
contracts serve [human-authored examples](0011-validation.md) as well as invocation.
Resolve that name in the explicitly selected root's code on execution and compare
contracts/capabilities. Persisted examples can therefore test a revised calculation
with unchanged types. They do not pin an old implementation, contain a future
commit hash, or silently authorize a same-named incompatible function.

For example, the reporting KB—not the kernel—might define this reusable query:

```haskell
-- Guest reporting module
monthlySummary :: Caller -> ReportingPolicy -> Query MonthlySummary
```

The generated adapter supplies the leading
[Caller](0032-principals-and-mandates.md#supply-the-caller-at-execution)
for every registered query and KB tool. Use `_` when unused. Pass it
explicitly when composing caller-dependent functions. Private helpers
can retain narrower signatures. Discovery checks the entry type without
calling it. The caller has no manifest field, input metadata or user
codec. Rebuild guests and update registered exports together. An old
signature fails compilation at its binding without a compatibility shim.

The generated query adapter interprets its typed reads against the explicitly
selected Root, using the representation owned by ADRs 0009 and 0017. The externally
visible argument is `ReportingPolicy`, and the host sees its checked contract,
not an import of that Haskell declaration. This is why guest static typing and
host structural checking are complementary, not interchangeable representations.

The initial query registration is a `queries` list in `kb.dhall`. Each declaration
supplies `name`, `description`, `implementation`, `inputType`, `inputMetadata`,
`resultType`, and `resultMetadata`. The latter five are qualified Haskell export
names, not repeated structural type definitions. Input/result metadata are explicit
named exports of SchemaMetadata, checked against their respective types; the
kernel does not copy the root's attribute declarations into arbitrary query
contracts. An empty metadata value can be shared where appropriate. Type aliases
can give scalar/list/optional contracts an exported name.

The generated `Kyyn.Root` module exports the KB-specific `Query a` alias
and the typed attribute bindings below. The schema must not import its own
derived bindings: a schema-only prepass generates them for query modules. This
does not require other authored types to be separated from their consumers. Source collisions with generated adapter modules are diagnostics,
not silent overwrites. Discovery inspects contracts without executing queries;
the final guest build type-checks the chosen implementation before publishing its
description or invoking it.

RootExecution takes structurally checked Root values so it can evaluate candidate
examples. ADR 0011's checkRoot now produces Validated Root after code, semantic and
example checks; query execution alone cannot mint that wrapper. The eventual
CLI/Web/MCP browsing operations use that validated boundary, not the raw checking
operation directly.

KB helpers call generated bindings for registered plugin methods. Provider interpretation belongs inside the
plugin or its generated provider client, not in the KB. Generated plugin proxies expose concrete input/output types
while routing calls through the host and the plugin's own capability context.

### Attribute bindings

Authors select independent declarations under
[ADR 0005](0005-contracts.md#attribute-declarations). Generated query
and editing modules re-export the same checked handles, named after
the authored bindings. Qualify imports to distinguish declarations
from handles. The guest `Root` alias denotes opaque `Knowledge`.

The query bindings specialise `Query`, `Projection` and the local runner
to the selected root. The assertion edit bindings specialise `assert` and
`withdraw` to that same root. Derive these operations from the same
declaration as the preparation handles. No second registration, lens
into a root record or writable projection is needed.

### Registering a mandate policy

The optional singleton `mandates` in `kb.dhall` selects the qualified
`Policy` export specified in [ADR 0032](0032-principals-and-mandates.md).
Check its signature and registration even when no principal is selected.
Use typed handles for predicates over existing and proposed values. Policy
derivation can consult accepted knowledge without requiring that the caller
can read every relationship used to establish a grant.

### Registering a projection

The optional `projections` list in `kb.dhall` selects named exports, for
example `[{ name = "supplierPayment", implementation = "Payments.supplierPayment" }]`.
Absence means an empty catalogue. Names follow query naming rules and
must be unique within projections. The selected export has type
`EntityProjection a` from [ADR 0031](0031-typed-assertions.md#inspectable-products-on-read).
At registration the generated adapter requires `Contract a`. Derive the
result description and codec from that same export, using
[ADR 0005](0005-contracts.md) with empty role metadata. Keep the two-field
manifest entry. No extra result type, field list or query registration
is needed. The generated query facade exposes the subject-relative `Projection` combinators.
The author can use the export in queries and validators directly.

During source inspection the guest derives a description for each
registration from the exported value using the generated handles. Return
the name, export, structural description and result contract across the
checked guest boundary. Check the result contract even for empty populations.
A registration that cannot expose its result must identify the offending
name and export at build or inspection time. The host checks identifiers against the selected vocabulary,
input cardinalities and equality literals against the element contracts.
Reject malformed descriptions and duplicate or unresolved registrations
with diagnostics identifying the binding. These are check failures in
`evolution check` and block acceptance. Derive descriptions once in the
source inspection pass for the check and retain them with the checked
candidate. For accepted or live source discovery reuse the same result
when the complete inspection inputs match, deriving it on a cache miss.
Never build a guest per subject or per projection. Discovery needs no
assertion data and never evaluates a result or a computed input. Descriptions belong to the selected source. They are never
recovered from stored data or persisted as business assertions.

Only registration adds this constraint. Keep `Projection a`, `select`,
`atEntity` and direct query use unrestricted. To migrate a registered
multi-element tuple, give the result a named record deriving `Contract`
and use its constructor in the projection. Unregistered intermediate
tuples remain ordinary Haskell. Rebuild guests against the new protocol.
A prepared flow bundle with an old nonempty projection catalogue lacks
result contracts and fails decoding. Prepare a new run from current
source. An empty catalogue has no changed entries and stays decodable.

### Composed KB investigation tools

The initial registry is a `tools` list alongside `queries` in `kb.dhall`:

```dhall
tools =
  [ { name = "bulkContent"
    , description = "Read captured documents"
    , implementation = "Helpers.bulkContent"
    , inputType = "Helpers.DocumentIds"
    , resultType = "Helpers.Contents"
    }
  ]
```

Types and implementations are qualified Haskell exports, not inline structural
schemas. Tool names reuse the connector-binding identifier rule and must be
unique among tools; queries have a separate namespace. A KB without tools declares
`tools = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text }`.
Whole-root checking compiles registered tools without invoking them. Discovery
uses the same checked declarations; invocation accepts typed arguments and returns
the inspected result type. No second registration file or historical manifest
decoder is needed.

For [governed tools](0032-principals-and-mandates.md#grant-invocation-of-a-registered-kb-tool),
describe the information returned, captured sources used and any external
model disclosure in the public description without naming secrets or local
paths. The description helps a person review the tool. It cannot grant
access or constrain the broker. Keep the operation narrow enough to trust
with arbitrary well-typed input from the intended audience. Free text
forwarded to a model can instruct it to disclose other context or invoke
a nested helper. Treat the entire prompt and every reachable helper as
exposed to that input. Never rely on a prompt to enforce a permission.

For the initial captured-read implementation, an authored helper can be:

```haskell
import Kyyn.Plugin (FetchError)
import Kyyn.Connectors (Tool)
import qualified Kyyn.Connectors as Connectors
import qualified Kyyn.Plugins.P_local_file.Folder as Files

type DocumentIds = [Text]
type Contents = [Text]

bulkContent :: Caller -> DocumentIds -> Tool (Either FetchError Contents)
bulkContent _ ids = sequence <$> mapM (Files.content Connectors.documents) ids
```

Generated bindings import the plugin's real contract-bearing Haskell modules.
They do not generate structurally identical replacement data types. The caller
source closure includes every installed plugin's `src/` tree; conflicting module
paths are reported, not silently renamed. Plugin implementation adapters are
generated in their own execution context, not imported by the caller. A plugin's
contract-bearing type modules must not import its generated acquisition bindings:
those bindings exist only when compiling the plugin entry, not its callers.

For investigation, a KB author can compose plugin methods as ordinary functions:

```haskell
import qualified Kyyn.Connectors as Connectors
import qualified Microsoft.Mail as Mail
import qualified Microsoft.Calendar as Calendar

emailWithAttachments mailbox emailId = do
  email <- Mail.viewEmail mailbox emailId
  attachments <- Mail.getAttachments mailbox emailId
  pure (EmailWithAttachments email attachments)

getActivity _ day = do
  emails <- Mail.emailsOn Connectors.salesMail day
  meetings <- Calendar.meetingsOn Connectors.teamCalendar day
  pure (Activity emails meetings)
```

These are illustrative authored modules and result types, not installed SDK exports.
[ADR 0016](0016-connections.md) owns generated instance values; [ADR 0014](0014-evidence.md)
owns selection of their captured evidence. The same composition can cross plugin
packages. Register `getActivity` as a KB tool to expose its checked input/result
contracts and documentation to agents; unregistered helpers remain ordinary private
functions. The initial manifest registry generates a typed entry signature with
the capabilities in ADR 0009, not another registry of structural
schemas or an author-written MCP wrapper. Discovery checks exports and contracts
without invoking the tool. A KB tool is not a snapshot `Query`: adding this entry
point must not give queries, validators or renderers access to plugin calls.

Plugin calls from these tools read captured evidence only. Fresh acquisition is a separate
explicit operation, and external writes use the sink path in ADR 0017. The agent
can investigate, then write literal assertion edits with rationale in an evolution;
that evolution follows [ADR 0010](0010-evolutions.md#pure-evolution-execution).
[ADR 0027](0027-judgement.md) defines model-assisted investigation through the
same tool entry point.

### Recipe-guided authoring

[ADR 0014](0014-evidence.md) owns recipes and their typed state. An agent uses
existing tools to investigate and then prepares a recipe-based evolution with
assertion edits and the next state. Generated bindings expose the selected recipe's
state without Dhall or protocol plumbing. Recipe discovery does not launch an
agent or prescribe its steps. ADR 0028 owns explicit closed-flow execution.

### Migration authoring

ADR 0010 owns `Evolution root`: pure snapshot preparation followed by typed target
edits. The target keeps stable live module names. Only authored input helpers and
target source compile; the old application is not imported. `evolution new
--input-types` optionally emits editable input carriers from stored assertion and recipe values
under `change/Input/`, with precise omissions/errors for absent or unsupported
shapes. It never copies old flows, validators or plugin implementations and is
not a prerequisite for ordinary evolution creation or checking.

### Domain-view authoring

A KB may declare ordinary HTML/JavaScript domain views in `kb.dhall`. This is
source registration, not a guest function or a structural UI schema:

```haskell
-- Host representation; paths are relative to the selected root source.
data ViewDefinition = ViewDefinition
  { name :: String, description :: String, path :: RelativePath }
```

```dhall
views =
  [ { name = "training_register"
    , description = "Explore the training register"
    , path = "views/training-register/index.html"
    }
  ]
```

A KB with no views declares
`views = [] : List { name : Text, description : Text, path : Text }`.
Names use the existing connector-binding identifier rule and are unique among
views, independently of query/tool names. Check declaration shape, names, relative
paths and existence of the entry page in captured source. Every page must live
under a dedicated subdirectory of the root's top-level `views/` directory, for
example `views/training-register/index.html`. The page's directory contains its
assets; declaring a page at the source root is invalid. Exclude the entire
`views/` subtree from guest build inputs and their source identity, while retaining
it in evolution capture, review and acceptance. A page or asset edit must not
force a guest rebuild. Reject traversal and symlinks; do not parse HTML/JavaScript,
infer dependencies or require a query declaration to be mentioned by any page.
A page may include `/kb/kyyn.js` explicitly and use its named-query, navigation
and URL-parameter functions as defined in [ADR 0018](0018-surfaces.md#kb-owned-domain-views).

Authors edit pages, assets and registrations in an evolution's target. Draft
preview serves its declared pages/assets directly, independently of successful
checking; queries use a checked candidate under ADR 0018's freshness rules.
Checking still captures every page and asset with the source, and acceptance
requires those captured files to match. Accepted serving uses captured files. Queries own domain calculations and checked input/result types.
Views own presentation, can use ordinary browser libraries, and carry no typed
parameter declarations or query-usage list. A change to a query does not trigger
a separate view compatibility check. The host's generic inspection pages
remain distinct from these open authored pages.

### Shared authoring vocabulary

Pure calculations are reusable from validation, queries and output renderers.
Domain views access those calculations through registered queries. Provide a
small SDK for attribute declarations, diagnostics, selected existing exact-value library
types/adapters and evolution composition. Do not create a Kyyn arithmetic library
in place of evaluating existing Haskell implementations. Use the maintained `lens` library for optics and `generic-lens` for
record-field lenses; `Kyyn.Optics` is a convenience re-export, not an independent
optics implementation. Keep generated `Target` handle imports qualified in evolution scaffolds.

## Alternatives and consequences

Use GHC's Generic derivation and ordinary class instances for contracts in their
defining modules. Template Haskell and DerivingVia are available when a library's
API calls for them; these are guest implementation choices, not host protocol
requirements. Reject hand-maintained registries that duplicate structural schema
and a single stringly `invoke` API as the author surface. Generated Root bindings
and private entry adapters remain deliberate build outputs; authors maintain one
type definition plus implementation, not an encoder and a schema in parallel.
Diagnostics should identify authored sources rather than generated boilerplate.
Keep source positions when supplied by the compiler/inspector; when only compiler
message text exists, display it with no structured location under ADR 0019. Do not
invent a span or parse compiler prose merely to make it clickable.

## Verification

First prove the reporting tool and schema-changing evolution in ADR 0021, including
optional migration-local input types and target-generated bindings, several host requests and no codec/transport
imports in authored code. Then implement the synthetic training tool. Its
request includes structured people and sessions, not `record_json`/`record_dhall`
strings. Break a result type and see a compile error. Change an imported plugin
contract and see a binding error. The kernel must remain unchanged in both cases.
