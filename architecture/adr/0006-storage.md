---
id: 0006
title: 'Assertion storage and runtime data loading'
---
# Assertion storage and runtime data loading

## Context

The prototype's generated fact literals couple data volume to compilation.
That is not required by pure validation or typed transformations. Normal reads
also must not execute the history of every past mutation.

## Decision

Persist the current [knowledge set](0031-typed-assertions.md) independently
of history. Use one canonical file at `root/assertions.jsonl`. This is the
first interpreter's representation. A different store must preserve set
equality, validated snapshot reads, deterministic enumeration, portable
export and the changes observed by evolutions. No physical ordering,
offsets, indexes or database operations enter authored programs.

Keep data-only Dhall for manifests, configuration, examples, recipe
material and evolution documents. Guest code receives decoded inputs
through [ADR 0007](0007-wire.md). The host handles both formats.
DhallHandling is shape-directed: its decode operation takes a `Shape` and text,
returning a structurally checked value; its encode operation takes a `Shape` and
runtime wire value, returning self-contained Dhall text. The library adapter lives
in `kyyn-plumbing-interpreters`; its API exposes no Dhall types or dependency.
It performs no file reads or import resolution. Local, environment and remote
imports in Dhall inputs are rejected before normalization. Exact integers become
canonical decimal strings on the wire; optionals and unions use tagged values.
Encoding uses the library AST and pretty-printer, not concatenated source.
Semantic values round-trip; authored formatting and comments do not.

Malformed inputs return diagnostics. Unexpected conversion failure after successful
type checking is `dhall.internal-conversion`; an ill-typed generated expression is
`dhall.internal-encoding`. These indicate kernel defects, not invalid authored
data. RootStore supplies shapes from checked contracts or fixed SDK formats.

RootStore owns checking runtime values, materialization into
immutable file trees, and reopening those trees. It tags a checked value with the
whole contract identity and compares that identity before materialization. A
role-only contract change therefore rejects an old checked value. Materialization
does not confer semantic validation, execute guest code or write files. Its
porcelain interpreter uses pure assertion codecs and DhallHandling, with
no IOE. Keep the assertion path and recipe material out of code captures.

### Materialising attributes

Reserve the assertion path for data and reject a residual `facts/` tree
so a partial conversion cannot silently hide knowledge.

Check the complete vocabulary on typed loading. Reject undeclared IDs and
more than one value per entity for a single-valued attribute. A multi-valued
attribute has one triple per distinct value. No assertion means absence.

Each line is one JSON array `[entity,attribute,value]`. For example:

```json
["acme","name","Acme"]
["acme","role",["case","Customer"]]
["acme","role",["case","Supplier"]]
["alice","manager",["ref","bob"]]
```

Use a closed structural encoding so preparation and retained reports can
distinguish a reference, a number and text even without an old application.
IDs and labels are exact strings. Apply these cases recursively:

| Value | Stored form |
| --- | --- |
| Text, boolean | JSON string or boolean |
| Entity reference | `["ref",id]` |
| Other scalar | `["scalar",codec,parameters,spelling]` with the SDK scalar kind name, ordered list of canonical string parameters and ADR 0007 exact string spelling |
| Record | `["record",[[field,value],…]]` in ascending UTF-8 field name order, unique names |
| List | `["list",[value,…]]` preserving order and duplicates |
| Optional | `["none"]` or `["some",value]` |
| Union | `["case",name]` or `["case",name,value]` |
| Blob reference | `["blob",record]` using ADR 0029's checked fields in the record encoding |

Scalar tags and parameters identify the selected codec including resolution,
never a display name. Use empty parameter lists for unparameterised kinds.
Reject unknown tags or codecs, wrong arity, invalid IDs, malformed scalar
spellings and malformed recursive values. No full schema, unused alternatives
or authored type names are stored per assertion. Empty lists and absent
optionals carry no inferred element type. On ordinary reads check every value
against its declared attribute, including the complete nested contract.

Encode compact UTF-8 without BOM or whitespace outside strings. Escape quote
and backslash with a backslash and U+0000 through U+001F as lowercase
four-digit Unicode escapes. Leave other Unicode scalar values unchanged.
Terminate every row with LF. Sort ascending by the tuple of decoded entity
and attribute UTF-8 bytes then canonical **value bytes**, without relying
on the escaped line order. Require strictly increasing keys. The empty
set has a present zero-byte file. Missing files, blank lines, noncanonical
bytes, out-of-order rows and duplicates are diagnostics with file and line
where available. Check before constructing a set. No silent repair.
For decodable but noncanonical input, show the canonical row and its
one-based destination line in the sorted output. Identify both original
lines of a duplicate and reject it. For example, if two valid rows are
reversed, the diagnostic gives both corrected lines and positions.
Print corrections for the selected file without rewriting it. For a
malformed value show the location and expected grammar instead of
inventing a value. The owner or agent can correct the file directly. Neither a Git ancestor
nor a historical report supplies missing data.

Use one canonical comparison everywhere. Order entities and attributes
by their exact UTF-8 bytes and values by the canonical encoded bytes
above. Use this same tuple order for enumeration, preparation, reports
within each direction, wire transfer and file export. The file implements
that order. A different store may arrange its own bytes arbitrarily but
must return the same sequence. Renaming a Haskell binding or reordering
record declarations cannot reorder the result. List element order is
significant. This comparison carries no business or numeric meaning.

The generated handle carries the checked codec. Both peers compare the
canonical keys for equality and ordering, independent of authored `Eq`
or `Ord`. The public operations need no such constraints.

The store makes snapshot selection explicit. These host operations use
[Root and its wrappers](0004-knowledge-base.md), not the guest's domain types:

```haskell
data RootStore :: Effect where
  ReadRootDefinition
    :: FileTree -> RootStore m (Either [Diagnostic] RootDefinition)
  ReadRootRecipes
    :: [(TypeRef, CheckedContract)] -> FileTree
    -> RootStore m (Either [Diagnostic] [StoredRecipe])
  CheckRootValue
    :: CheckedVocabulary -> [Assertion] -> RootStore m (Either [Diagnostic] CheckedKnowledge)
  LoadRootValueForChecking
    :: Root -> RootStore m (Either [Diagnostic] CheckedKnowledge)
  ReadAttribute
    :: VisibleRoot -> AttributeId
    -> RootStore m (Either [Diagnostic] [(EntityId, Value)])
  ReadEntity
    :: VisibleRoot -> EntityId
    -> RootStore m (Either [Diagnostic] [(AttributeId, Value)])
  ReadExamples
    :: Root -> [QueryDescriptor] -> RootStore m (Either [Diagnostic] [Example])
  EncodeExample
    :: Example -> RootStore m (Either [Diagnostic] FileTree)
  ExportRootFiles
    :: Validated Root -> RootStore m (Either [Diagnostic] FileTree)
  MaterializeRoot
    :: CheckedVocabulary -> FileTree -> KnowledgeBase CheckedKnowledge
    -> RootStore m (Either [Diagnostic] Root)

runRootStore
  :: DhallHandling :> es
  => Eff (RootStore : es) a -> Eff es a
```

ExportRootFiles combines the validated root's domain facts, recipe definitions/state and code,
including examples, configuration and supporting files, without reading disk or
re-encoding content. FileTree rejects overlapping paths rather than choosing one
silently. The exported paths remain root-relative; publication places this complete
replacement at the selected KB's root location. RootStore does not acquire a Git
dependency or choose a branch/parent, and export does not itself accept an evolution.

RootOpening has a separate row because locating source and inspecting a schema
requires capabilities that snapshot-only materialization and publication do not:

```haskell
data SourceRoot = SourceRoot
  { schema :: CheckedVocabulary
  , code :: FileTree
  , definition :: RootDefinition
  , loadedSources :: [RelativePath]
  }

data RootOpening :: Effect where
  OpenCapturedSource :: FileTree -> RootOpening m (Either [Diagnostic] SourceRoot)
  LoadSourceAt :: Repository -> GitRevision -> TreePath
               -> RootOpening m (Either [Diagnostic] SourceRoot)
  OpenCapturedRoot :: FileTree -> RootOpening m (Either [Diagnostic] Root)
  LoadRootAt :: Repository -> GitRevision -> TreePath
             -> RootOpening m (Either [Diagnostic] Root)
  LoadRootMaterialAt :: Repository -> GitRevision -> TreePath -> SourceRoot
                 -> RootOpening m (Either [Diagnostic] Root)

runRootOpening
  :: (Git :> es, SchemaInspection :> es, RootStore :> es)
  => GuestSources -- captured source and locked build environment
  -> Eff (RootOpening : es) a -> Eff es a
```

`LoadRootMaterialAt` adds the selected revision's undecoded assertion file and decoded
recipe material to an already prepared `SourceRoot`, without inspecting its
schema again. Require the assertion file and every declared recipe's
state. Absence of all recipes is an empty recipe set.
Evolution capture uses it after preparing both source endpoints. This operation
does not claim structural or semantic validation of the facts. Ordinary
`LoadRootAt` also checks structural fact decoding.

The manifest is `kb.dhall` inside the selected root subtree. Its fields include
`attributes`, `schemaMetadata`, `validator`, the `queries` and `tools` registration
lists defined in [authoring](0008-authoring.md), and the named `outputs`
registrations defined in [outputs](0017-outputs.md). Recipes are separate typed root
material in `recipes.dhall` and per-recipe state files, as defined in [ADR 0014](0014-evidence.md), not manifest fields. The first three select qualified exports
such as `[ "Schema.roles" ]`, `Schema.schemaMetadata` and `Validate.validate`.
It selects declarations, not a second schema. Authored modules are under `src/`;
RootStore's `ReadRootDefinition` decodes the manifest and strips that prefix,
returning the selected exports and authored source tree. RootOpening and
RootExecution share this operation, so neither interprets Dhall or duplicates the
layout. The selected root's `flake.nix` and `flake.lock` supply the SDK and
dependencies to the guest build; callers do not append an installed host SDK tree.
The locked SDK participates in compilation identity under ADR 0002. Duplicate
compiler paths fail. ADR 0005 owns schema capture and inspection.
`kb.dhall`, `flake.nix`, `flake.lock`, `src/`, `assertions.jsonl`, `examples/` and `plugins/`
are distinct reserved layout locations; the manifest
is retained verbatim in the supporting-code snapshot alongside source and other
supporting files. FileTree rejects overlapping file/directory paths.

Drafts can use FileSystem.ReadTree followed by OpenCapturedRoot, without atomicity
under concurrent editing. Accepted roots open only from a fixed Git revision.
Source-only opening follows the same manifest and schema-inspection path but
returns the contract, non-fact code snapshot and parsed definition without
decoding facts. `LoadSourceAt` excludes the facts location before loading bytes;
excluded entries are not inspected. Missing, corrupt or unreadable facts therefore
do not prevent source inspection. All non-fact root material is retained, including
examples and auxiliary files used to seed evolution workspaces. This supports
evolution scaffolding without running root validation.
LoadRootAt captures the selected tree then follows the same manifest path; it does
not resolve a newer head. Missing/malformed manifests, rejected schemas and bad fact
files return diagnostics. Compiler/Git infrastructure failures remain Failure.
The result is Root, not Validated Root. A validator declaration is required;
there is no implicit successful validation when it is absent. The opener does not
execute it; RootExecution owns that operation (ADR 0011). Query names must be
nonempty and unique; their contracts are inspected on discovery/invocation, not
by the opener. Plugin packages/configuration have their own declarations under
`plugins/`; the opener preserves those files without validating them.

Examples occupy `examples/<encoded-name>/`. Pass nonempty names made of
lowercase ASCII letters, digits, hyphens and underscores through unchanged
except `index` and Windows device names. Otherwise prefix the lowercase hex
of the complete UTF-8 bytes with `~`. Each contains exactly `example.dhall`,
`arguments.dhall` and
`expected.dhall`. Metadata retains the original name and it must match the directory;
stray/missing files and name/path mismatches reject loading. Record the
example's fixed caller in `example.dhall`, separate from `arguments.dhall`.
Authoring defaults to explicit `Anonymous`. Reject missing or malformed
caller data on load. `EncodeExample`
returns those files as a FileTree, not a disk mutation or a changed/validated Root.
They become supporting code-snapshot material when the caller captures/materializes
the proposed root; ordinary source files do not occupy the examples subtree.

`ReadExamples` loads the selected root's saved assertions using query descriptors
discovered from that same root. It compares recorded whole-contract fingerprints
before decoding arguments/expectations. It does not run them or silently rebind them to new query contracts;
[checking](0011-validation.md) reports incompatibility. Its raw-root input permits
checking a candidate before it earns validation. `ExportRootFiles` supplies
publication with a complete, fixed file tree, including facts, code, configuration
and examples. It is not a callback or a path to an editable directory:

```haskell
type FileTree = [(RelativePath, Bytes)]

data SubtreeReplacement = SubtreeReplacement
  { prefix :: RelativePath  -- relative to the KB directory
  , files  :: FileTree      -- paths relative to that prefix
  }
```

Use plain immutable file trees for assertions, source code and captured
workspace material. Their owning store defines the path base and partitions;
they contain bytes, not live paths or callbacks. `FileTree` is a representation,
not a CAS service. Duplicate paths and file/directory collisions are errors.
The assertion snapshot contains exactly the assertion file.

These pure host values, including repository/path primitives, live in
`kyyn-domain`; plumbing may import the pure value modules the import checker names,
including schema shapes/bindings and diagnostics as well as path/byte primitives,
not KB workflow modules. ADR 0003's module import checks enforce that restriction within the
package dependency; a Cabal dependency alone does not enforce it. They need no
guest-side counterpart or new package. RootStore owns its
layout and encoding and exports prefix `root`; EvolutionStore exports its own
archive prefix. Publication composes each prefix with `KnowledgeBase.prefix`.
Git consumes repository-relative paths and bytes, without knowing either layout.
Each export replaces its complete subtree: missing paths mean deletion.

`LoadRootAt` structurally decodes a commit; it cannot confer semantic validation
without the [checker](0011-validation.md). `MaterializeRoot` verifies that the
value matches the target root contract, produces an in-memory file tree and never
advances the accepted ref. Its signature requires no guest evaluation. Its inputs
contain no implicit current schema or code. DhallHandling owns plugin-config
decoding. RootStore owns assertion decoding. SchemaInspection
derives the contract from the selected authored schema under ADR 0005; that is
separate from parsing assertions. `MaterializeRoot` does not write a second
temporary root: `SaveCandidate` owns persistence of that returned value, context
and report. Loading a saved candidate reconstructs these same value representations.
Preparation for a validated root includes its plugin configuration. Raw opening
carries configuration files as bytes, including for scaffolding and Before
comparisons. `PrepareRoot` uses `PluginPreparation` to decode every instance
against its inspected connector config contract and compile the declared methods.
A malformed or structurally incompatible config fails the whole preparation
(ADR 0016); no partial usable root or silently disabled connector is returned.
Pure config validation subsequently participates in the whole-root semantic check.

Git's `ResolveRevision` reads the selected branch once and returns a revision for callers
to pass explicitly to loading, creation or rebasing. Source reads do not substitute
an ambient latest root. Publication still compares the live ref atomically; the
earlier resolution is not a reservation or a substitute for that comparison.

`DiscoverRepository DirectoryScope` resolves the explicitly selected KB directory
to `Either [Diagnostic] (Repository, TreePath)` through Git's
`rev-parse --path-format=absolute --show-toplevel`. The caller supplies an absolute,
canonical directory. The result is `WholeTree` at the repository root and a
repository-relative `Subtree` otherwise. Every nonzero process exit is
`git.no-working-tree`, explaining that a Git working tree cannot be selected at
that path and carrying Git's stderr explanation without parsing it or asserting
that the directory is necessarily outside a repository. A bare repository is
also unsuitable. Process launch failures remain operational failures, not this
selection diagnostic. Discovery needs no commit, compiler or SDK. KB manifest
recognition is above Git plumbing; Git does not know KB layouts.

Snapshot reading uses `ResolveRevision Repository String` and
`ReadTreeAt Repository GitRevision TreePath`. `WholeTree` selects the repository
tree itself; `Subtree RelativePath` selects a directory beneath it. Both operations
return Either [Diagnostic] for content conditions. Resolution returns a full commit
object ID; subtree capture reads that fixed revision, not the working tree. Its
interpreter lowers through ProcessExecution using an explicitly supplied Git
executable, with no IOE of its own. NUL-delimited tree entries preserve whitespace
in file names; blob contents remain bytes. Symlinks, submodules and unsupported
paths are explicit diagnostics. Regular and executable blobs are captured as byte
files; FileTree does not retain mode bits. Missing selectors/subtrees are diagnostics,
not empty snapshots. Nonzero infrastructure outcomes remain GitUnavailable; the
interpreter does not classify errors by parsing human-readable stderr. Commit
construction and publication are described in [ADR 0012](0012-acceptance.md).

These two reads take [the authorised view](0032-principals-and-mandates.md)
of a validated snapshot. They cannot reopen the full assertion file to
answer a miss. With no restrictions the view contains every assertion.

`ReadAttribute` enumerates checked entity/value pairs in canonical
order, returning an empty list for a declared attribute with no values.
`ReadEntity` returns every attribute/value pair for an exact entity in
the same order, empty when there is no such entity.
An unknown attribute is a diagnostic. The read remains an effect even
when answered from an already loaded snapshot.
`LoadRootValueForChecking` is the explicit diagnostic/execution path for a
structurally readable but not yet semantically validated root. It is not used to
silently weaken the validation requirement on ordinary fact browsing.
Ad hoc evolution input instead uses the structurally checked stored snapshot
specified in ADR 0010, without compiling or validating an old application.
Domain-invalid but structurally readable data may become a valid target. Ordinary
root browsing still requires the current application's normal validation.

Use one complete `root/` subtree for accepted executable knowledge:

```text
root/
  kb.dhall                 selected schema and declaration exports
  flake.nix                guest build and declared dependencies
  flake.lock               locked compiler, SDK and external inputs
  src/                     current authored Haskell modules
  assertions.jsonl         current business knowledge
  examples/                persistent executable assertions
  plugins/                 vendored source, origins and non-secret configuration
evolutions/<evolution>/     editable workspaces and retained accepted archives
taps.dhall                 tracked discovery configuration, outside root publication
.kyyn/                     ignored checkout-local data and disposable caches
```

The [user guide](../../docs/guide.md#create-check-and-accept-an-evolution)
walks through creating and accepting a root.
The important distinction is one complete publication subtree versus evolution
archaeology and local runtime data. RootStore exports the whole subtree, so absence
from the new tree means deletion; acceptance does not guess which old files to keep.
KB-local tap declarations and disposable `.kyyn/taps/` downloads follow
[ADR 0015](0015-plugins.md#discover-packages-through-kb-local-taps); being Git-tracked
does not make discovery configuration part of the accepted root.
Secrets and machine-local configuration never become facts or committed defaults.
Non-secret connector configuration is different: RootStore persists named instances
beneath their plugin in `root/plugins/config/<plugin>.dhall`, checked against that
plugin's advertised connector types and Haskell configuration schemas under ADR 0016.
It is captured and materialized with a root's schema/code, not stored in a separate
plugin-instance service. EvolutionStore captures proposed configuration files;
normal validation and acceptance apply. Live secret values are not part of that
snapshot or its review artifacts.

Keep compilation separate from runtime fact inputs. The
[runtime boundary](0002-runtime.md) returns an immutable compiled value which
callers can use for multiple inputs and owns compiled-artifact caching.
Generated contract bindings, SDK and dependency source belong to its compilation
inputs. Use the whole contract, including roles, without special compatibility
rules for particular edits.

Schema inspection reuse belongs to [ADR 0005](0005-contracts.md); metadata
evaluation and complete validation remain part of loading/checking. Whole-root
evaluation is in memory; assertion reads do not promise lazy or incremental
guest evaluation. Multiple processes may duplicate preparation work;
no duplicate-work coordinator is needed. Draft and acceptance working-tree
responsibilities are specified in ADR 0012.

## Alternatives, consequences and verification

Run the same equality and ordering vectors through the host codec and
generated guest. Include integer 9 and 10, Unicode entity IDs, optionals,
nested lists and products, reordered record declarations, escaped text, and an authored type whose `Eq` equates
distinct encoded values and whose `Ord` reverses their order. Require
identical set membership, duplicate detection, selection, withdrawal and
canonical output. Compare the order in generated queries, migration
input views, exported rows, reports and wire snapshots. Check diagnostic
positions on an unsorted input containing escaped text. Compare the guest edits with independently computed
host differences, including rejection of a missing withdrawal.

A file per fact imposed paths, membership and ordering on every schema.
An event log needs a baseline or complete chain after pruning. A single
file makes small edits rewrite the file and concurrent line edits can
conflict. Accept that cost initially. Do not select an index, partitioner,
history engine or database without a demonstrated workload. Revisit this
interpreter if full validation or rewriting becomes impractical.

Verify byte-stable round trips, control characters, empty and missing files,
invalid order and duplicates, deletion of the last assertion and reopening
without caches, Git history or reports from captured files. Compare public
answers before and after export. Changes to data alone must not recompile
the guest. Measure decoding and validation separately from compilation.
