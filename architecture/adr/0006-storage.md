---
id: 0006
title: 'Materialized facts and runtime data loading'
---
# Materialized facts and runtime data loading

## Context

The prototype's generated fact literals couple data volume to compilation.
That is not required by pure validation or typed transformations. Normal reads
also must not execute the history of every past mutation.

## Decision

Keep one current materialized fact tree, readable without replay. Use
data-only Dhall files per identified fact, parsed and structurally checked by
the host's library. Encoding and normalizing fact files is host plumbing. Guest
functions receive decoded typed values through ADR 0007, never Dhall source.
Use Dhall consistently for persisted structured data, including workspace
manifests, candidate records and accepted reports. Disposable storage is not a
format exception. JSON remains the guest protocol representation where the guest
cannot practically handle Dhall; CLI/MCP JSON responses are interface projections,
not a second persistence format. DhallHandling supplies the real host
library for these files and ADR 0016's plugin configuration; it is not a guest
parser or another schema authority. The runtime wire remains a separate decision.

DhallHandling is shape-directed: its decode operation takes a `Shape` and text,
returning a structurally checked value; its encode operation takes a `Shape` and
runtime wire value, returning self-contained Dhall text. The library adapter lives
in `kyyn-plumbing-interpreters`; its API exposes no Dhall types or dependency.
It performs no file reads or import resolution. Local, environment and remote
imports in fact contents are rejected before normalization. Exact integers become
canonical decimal strings on the wire; optionals and unions use tagged values.
Encoding uses the library AST and pretty-printer, not concatenated source.
Semantic values round-trip; authored formatting and comments do not.

Malformed inputs return diagnostics. Unexpected conversion failure after successful
type checking is `dhall.internal-conversion`; an ill-typed generated expression is
`dhall.internal-encoding`. These indicate kernel defects, not invalid authored
data. The format adapter knows shapes, not collection layout or whole-contract
identity. RootStore supplies shapes from the selected contract and kernel-owned
storage structures such as the membership list.

RootStore owns checking runtime values, materialization into
immutable file trees, and reopening those trees. It tags a checked value with the
whole contract identity and compares that identity before materialization. A
role-only contract change therefore rejects an old checked value. Materialization
does not confer semantic validation, execute guest code or write files. Its
porcelain interpreter requires only DhallHandling, with no IOE. Code and supporting
files are preserved verbatim in a separate tree; code paths cannot overlap `facts/`
or the recipe definitions and typed state in [ADR 0014](0014-evidence.md).

Fact-tree paths are relative to `root/`. Reserved file `facts/root.dhall` retains
non-collection root fields (an empty record when there are none). Each collection
uses `facts/<collection>/index.dhall` plus `<id>.dhall` files. Nonempty names made
only of lowercase ASCII letters, digits, hyphens and underscores pass through,
except `index` and Windows device names. Every other name is encoded as `~` followed
by its complete lowercase UTF-8 hex. The escape prefix cannot occur in a pass-through
name, and uppercase is escaped to avoid case-folding collisions. This keeps common
paths such as `facts/todos/todo-001.dhall` readable without interpreting arbitrary
IDs as paths. Original IDs remain in the envelopes and membership files. Membership
preserves the guest list order. Attribute collections have the canonical
guest order defined below.
RootStore rejects duplicate IDs, missing/unlisted files, malformed UTF-8 and
path/envelope mismatches. File trees reject duplicate paths and file/directory
collisions, and canonicalize entry order. RootOpening handles manifest-driven
schema inspection from a captured tree or Git revision. Supporting configuration
validation belongs to preparation; publication belongs to ADR 0012.

Dhall's structural checks do not establish domain validity: exact decimal,
date and money conventions still need their semantic checks. Storage contracts
are generated from the checked Haskell declarations under ADR 0005.
Dhall is the chosen implementation path, not a conditional default requiring
parallel JSON support. Revisit it only if concrete authoring, compatibility or
performance evidence makes a case against it. Measure parsing/normalization costs
in the existing representative tests; hypothetical concerns do not keep the
decision permanently open or justify a storage-backend abstraction in advance.

Collection routing belongs to the root contract/store, not business names in
the kernel. Stable `FactId`s address values, not list positions or display names.
An ordered collection preserves order explicitly if meaningful; an unordered
collection has deterministic ID order. Generated routing detects ID/path
collisions. Paths are not parsed to infer arbitrary domain meaning.

### Materialising attributes

Every collection index records its classification alongside its member
IDs, even for an empty collection. The stored boundary is:

```haskell
data CollectionKind = OrdinaryCollection | AttributeCollection Cardinality
data Membership = Membership CollectionKind [FactId]
```

Derive the tag from the checked root declaration on export. Check it
against that declaration on typed loading. Before migration, validate
the stored tag and member structure without loading an old application.
A `Many` member must be a nonempty list. A `One` member can itself
contain a list. A bare member list cannot establish its own kind.
Missing or invalid tags are structural errors. This small piece of
storage metadata preserves classification through removal without
copying a historical Haskell contract.

Use the [checked collection declaration](0005-contracts.md#attribute-declarations)
for routing. An attribute has one envelope per subject with a current
value. Absence means no member. A `Many` member must contain at least one
value and no duplicates. Reject an empty member, duplicate subject,
duplicate value or malformed reference during structural checking.
Removing the final value removes that member. No separate entity file,
inverse edge or product copy is required.

For these collections, expose subjects in ascending order of the exact
UTF-8 bytes of the ID. Expose set elements in ascending order of the
canonical structural value. Compare scalar leaves by the UTF-8 bytes of
their canonical wire spelling, lists lexicographically, records by fields
in contract order, optionals absent first and unions by constructor name
then payload. Use exact encoded strings before JSON escaping, with
`false` before `true`. Compare entity IDs as text. Apply this recursively
within a single value contract. Thus integer `10` precedes `9` in a
set. This order has no numeric or business significance.

The checked codec supplies the comparison key. Host and generated guest
must compare those keys for equality and ordering, independent of any
authored `Eq` or `Ord` instance. The generated handle carries the codec,
so the public operations require no such constraints. Keep order inside
list values. Both
generated edits and target decoding return this deterministic order.
Canonicalisation during target projection remains observable under
[ADR 0010](0010-evolutions.md). Never silently discard duplicates.

The per-collection layout implements the logical contract without making
human-readable files a condition of [ADR 0031](0031-typed-assertions.md).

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
    :: RootContract -> Value -> RootStore m (Either [Diagnostic] CheckedValue)
  LoadRootValueForChecking
    :: Root -> RootStore m (Either [Diagnostic] CheckedValue)
  ReadCollection
    :: Validated Root -> String
    -> RootStore m (Either [Diagnostic] [Fact Value])
  ReadExamples
    :: Root -> [QueryDescriptor] -> RootStore m (Either [Diagnostic] [Example])
  EncodeExample
    :: Example -> RootStore m (Either [Diagnostic] FileTree)
  ExportRootFiles
    :: Validated Root -> RootStore m (Either [Diagnostic] FileTree)
  MaterializeRoot
    :: RootContract -> CodeSnapshot -> KnowledgeBase CheckedValue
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
  { schema :: RootContract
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

`LoadRootMaterialAt` adds the selected revision's undecoded fact files and decoded
recipe material to an already prepared `SourceRoot`, without inspecting its
schema again. Its file reads are scoped to those host-material locations; an absent
facts directory yields an empty fact tree. A declared recipe with missing state
is invalid; absence of all recipes is an empty recipe set.
Evolution capture uses it after preparing both source endpoints. This operation
does not claim structural or semantic validation of the facts. Ordinary
`LoadRootAt` also checks structural fact decoding.

The manifest is `kb.dhall` inside the selected root subtree. Its fields are
`schemaType`, `schemaMetadata`, `validator`, the `queries` and `tools` registration
lists defined in [authoring](0008-authoring.md), and the named `outputs`
registrations defined in [outputs](0017-outputs.md). Recipes are separate typed root
material in `recipes.dhall` and per-recipe state files, as defined in [ADR 0014](0014-evidence.md), not manifest fields. The first three select qualified exports
such as `Schema.Root`, `Schema.schemaMetadata` and `Validate.validate`.
It selects declarations, not a second schema. Authored modules are under `src/`;
RootStore's `ReadRootDefinition` decodes the manifest and strips that prefix,
returning the selected exports and authored source tree. RootOpening and
RootExecution share this operation, so neither interprets Dhall or duplicates the
layout. The selected root's `flake.nix` and `flake.lock` supply the SDK and
dependencies to the guest build; callers do not append an installed host SDK tree.
The locked SDK participates in compilation identity under ADR 0002. Duplicate
compiler paths fail. ADR 0005 owns schema capture and inspection.
`kb.dhall`, `flake.nix`, `flake.lock`, `src/`, `facts/`, `examples/` and `plugins/`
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

Examples occupy `examples/<encoded-name>/`, using the same readable-name/UTF-8
escape as facts. Each contains exactly `example.dhall`, `arguments.dhall` and
`expected.dhall`. Metadata retains the original name and it must match the directory;
stray/missing files and name/path mismatches reject loading. `EncodeExample`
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

Use plain immutable file trees for `FactSnapshot`, `CodeSnapshot` and captured
workspace material. Their owning store defines the path base and partitions;
they contain bytes, not live paths or callbacks. `FileTree` is a representation,
not a CAS service. Duplicate paths and file/directory collisions are errors.
An empty collection retains an index with its kind and an empty ID list.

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
and fact decoding; neither leaks into the domain API. SchemaInspection
derives the contract from the selected authored schema under ADR 0005; that is
separate from parsing fact files. `MaterializeRoot` does not write a second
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

ReadCollection takes the logical collection name and returns its complete identified
values from the explicit validated snapshot. Unknown collections, corrupt data and
inaccessible storage return diagnostics or operational failures, not empty results.
Listing IDs/titles and selecting an ID are projections of that result; a missing
requested ID receives a not-found diagnostic. Reads remain effects even when the
interpreter answers from an already loaded snapshot.
`LoadRootValueForChecking` is the explicit diagnostic/execution path for a
structurally readable but not yet semantically validated root. It is not used to
silently weaken the validation requirement on ordinary fact browsing.
Ad hoc evolution input instead uses the structurally checked stored snapshot
specified in ADR 0010, without compiling or validating an old application.
Domain-invalid but structurally readable data may become a valid target. Ordinary
root browsing still requires the current application's normal validation.

On the guest side, identity remains outside the typed payload so migration can
change payload shape without accidentally replacing record identity:

```haskell
newtype FactId = FactId Text
data Fact a = Fact FactId a

-- SnapshotRead's two-parameter binding is owned by ADR 0009; not redefined here.
```

The generated binding is consumed by [SnapshotRead](0009-capabilities.md).
The positional SDK constructor avoids introducing a selector named `id` into
author imports. Its generated data representation is still the `id`/`value`
record envelope. The recognised SDK `FactId` projects and encodes as plain text,
not a tagged constructor; unrelated authored newtypes retain their normal encoding.
No native host function imports the payload type `a`; its corresponding data is
checked structurally through the collection contract.

Use one complete `root/` subtree for accepted executable knowledge:

```text
root/
  kb.dhall                 selected schema and declaration exports
  flake.nix                guest build and declared dependencies
  flake.lock               locked compiler, SDK and external inputs
  src/                     current authored Haskell modules
  facts/<collection>/      identified Dhall fact files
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
The schema and collection declarations distinguish an empty collection from missing
data; use an explicit ordered ID list per collection to record membership/order,
including the empty list. A listed fact must exist; duplicate IDs and unlisted fact
files are errors. For unordered collections the list is sorted by ID.

Each fact file encodes the full `Fact` envelope, not only its payload.
The path is derived from its collection and ID, using an unambiguous filename
encoding; a path/envelope mismatch is an error. The payload's title is never an ID.
The collection's membership list is storage structure, not another authored schema.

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
evaluation is in memory; collection reads do not promise lazy or incremental
guest evaluation. Multiple processes may duplicate preparation work;
no duplicate-work coordinator is needed. Draft and acceptance working-tree
responsibilities are specified in ADR 0012.

## Alternatives, consequences and verification

Run the same equality and ordering vectors through the host codec and
generated guest. Include integer 9 and 10, Unicode entity IDs, optionals,
nested lists and products, and an authored type whose `Eq` equates
distinct encoded values and whose `Ord` reverses their order. Require
identical set membership, duplicate detection, selection, retraction and
canonical output. Compare the guest edits with independently computed
host differences, including rejection of a missing retraction.

Reject event replay on reads and compilation of records as Haskell literals.
Do not introduce a database until measured needs justify an interpreter change.
Deleting caches must not delete accepted knowledge. Reopen tests must preserve
record deletions and distinguish an empty collection from a missing/corrupt file.
Changing one fact must not rebuild unchanged guest code. Measure runtime memory
and validation time separately from compilation on representative synthetic sizes.
Include many-small-file Dhall parsing/normalization in that measurement rather
than attributing all loading cost to guest execution. ADR 0021 places this proof
before the first product slice relies on whole-root performance. If representative
interactive work is impractical, revisit the execution/storage choice then.
Whole-collection reads are not a claim that whole-root computation scales; do not add
storage-streaming or incremental-validation APIs in anticipation.
