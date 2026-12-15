---
id: 0004
title: 'Distinguish the KB, its root and its evolutions'
---
# Distinguish the KB, its root and its evolutions

## Context

A KB is not a list of facts or a single evolution workspace. Confusing these
objects hides context, permits reads against the wrong revision, and makes
validation markers meaningless.

## Decision

`KnowledgeBase` identifies a repository-scoped workspace aggregate. It has one
accepted root and a set of evolution workspaces. Do not eagerly load all
workspaces to open the KB. `Root` on the host is an opaque snapshot descriptor:
its schema, executable meaning, dependency identities, assertion snapshot
and recipe material. Business data is exactly the [set of assertions](0031-typed-assertions.md).
There is no authored root product, residual field bag or parallel collection store.
In guest signatures `Root` is an SDK alias for opaque `Knowledge`, the selected
assertions checked against the selected vocabulary. Generated bindings can
re-export that alias. It grants no access to the host descriptor or files.

On the **host**, we can describe the contents without importing the KB's `Todo`,
`Forecast` or any other guest type:

```haskell
data KnowledgeBase = KnowledgeBase
  { repository :: Repository
  , prefix     :: TreePath  -- WholeTree or Subtree RelativePath
  }

data Root = Root
  { schema :: CheckedVocabulary
  , assertionFiles :: FileTree
  , code   :: FileTree
  , recipes :: [NamedRecipe StoredRecipe]
  }
```

`CheckedVocabulary` is the checked attribute vocabulary
owned by [contracts](0005-contracts.md). A `NamedRecipe a` pairs a `RecipeId` with its payload.
Recipe names select definitions and state independently of the entities
described by assertions. The assertions and source code
are separate immutable file trees as defined in
[storage](0006-storage.md), including vendored dependency source, executable
examples, `flake.nix`, `flake.lock` and supporting non-secret config files
alongside code. Loading reads
the bytes into the value; subsequent reads do not resolve editable paths or
require a store-specific handle service. The guest receives decoded domain values.
Recipe definitions and their independently typed state follow
[ADR 0014](0014-evidence.md). Both are authored knowledge in the accepted root.
The generated guest bindings expose typed values, not this host snapshot
descriptor or repository locator.
The explicit repository and KB-relative prefix let publication address the selected
KB without guessing its location. `WholeTree` denotes the repository root;
`Subtree` supplies a nonempty relative directory. Stores derive `root/` and
`evolutions/<id>/` beneath that KB prefix rather than accepting a second,
independently selected root or workspace path.
Under the [storage layout](0006-storage.md), the host root's selected
source/config files include `root/plugins/config/*.dhall` and `root/examples/`.
They belong to the accepted snapshot, not to the guest's assertion set;
ADR 0016 defines their typed runtime loading. The code snapshot here includes
supporting files, not just compiler input modules; config values remain runtime data.
The authored functions and query/output registrations in ADR 0017 belong to that code snapshot,
not function-valued fields serialized in the guest Root. The host Root therefore
selects both the current assertions and the definitions that interpret or render them.

`EvolutionWorkspace` is an editable proposal whose `Before` contains a Git
revision and the schema from that commit. Its `After` specifies the target
schema, without a future commit revision (ADR 0010). Its evaluated after snapshot
is `Candidate Root`; successful checking
produces `Candidate (Validated Root)`. An archive can retain metadata without
loading either typed root. Only explicit compatible loading invokes the runtime.

`Candidate a` supports mapping while preserving base/provenance context and the
fixed evolution report produced during evaluation (ADR 0010).
`fmap f` maps its payload, not that context or report; it does not map through `Validated`.
`Validated a` does not provide `Functor`. No mapping operation may carry an old
validation result onto changed content. `CheckedEvolution` groups the `Before`
specification with the evaluated, validated after result and workspace material
to commit. It is an ordinary checked value, not a sealed-candidate registry or
approval token. Editing/rebasing the workspace requires new evaluation and checks.

The wrappers express different operations. A candidate has one captured
[evolution context](0010-evolutions.md); validation marks a particular value:

```haskell
data Candidate a = Candidate
  { context :: EvolutionContext
  , report  :: EvolutionReport
  , value   :: a
  }

instance Functor Candidate where
  fmap f (Candidate context report value) = Candidate context report (f value)

newtype Validated a = Validated a  -- constructor private to checking code
```

This ADR owns the wrapper convention, not a requirement to define both wrappers
in the domain package. `Validated` belongs in a non-public, validation-owned
module inside `kyyn-porcelain`, alongside the checking implementation that constructs
it. The dependency-free public `Kyyn.Porcelain.Validated` module exports only the
abstract type and `validatedValue` accessor for store APIs and other consumers.
It imports neither checking functions nor the constructor. Keep its type-definition module separate from effectful checking
dependencies so capability modules can refer to it without an import cycle. No
public unchecked constructor is needed to bridge a package boundary; domain values
such as `Root` do not import porcelain. Package/import checks govern construction
within the owning package, allowing the public facade only its abstract import.
`Candidate` remains ordinary host data with its stated
Functor convention, not a sealed constructor or validation certificate.

There is no `Functor Validated`. Mapping `Root -> Root` over a candidate produces
another unchecked candidate; it cannot map through `Validated Root`. These are
ordinary data conventions, not evidence that a reviewer approved the contents.
The report describes the evaluated transformation, not arbitrary subsequent
applications of `fmap`. Mapping a payload for inspection does not establish new
provenance. Changing the proposed root requires a new evolution evaluation and
report; the publication path checks the evaluated root, rather than replacing
its assertions by an unrecorded mapping. The report is output attached after evaluation,
not a claim that pre-evaluation captured inputs already contained the result.
`CheckedEvolution` is only the [acceptance](0012-acceptance.md) name for the final
composition, not another object duplicating its base or captured material.

## Boundaries and consequences

Ordinary assertion reads require an explicit `Validated Root`; they remain effects
even if an interpreter currently answers from memory. Invalid raw data may be
inspected through diagnostic operations, not cast into a validated root.
Evolution evaluation also admits a structurally readable `Root` so it can repair
semantic errors; only its checked result can earn `Validated` for acceptance.
Loading an accepted root for validated operations checks it. An accepted Git
revision or an earlier saved report does not itself confer the marker; reading
an arbitrary edited directory never earns it automatically.

Use ordinary identity newtypes without `unThing` selectors. Prefer `coerce`
where representation conversion is intended; keep constructors private where
validation identity matters. Do not rely on wrapper names alone as enforcement.

`checkRoot` in ADR 0011 is the constructor-owning path for
Validated Root. `validatedValue :: Validated a -> a` exposes the checked payload
without granting a constructor or mapping operation. Saved reports do not bypass
checking. Candidate is ordinary Functor data in the domain package;
`checkCandidate` preserves its context and report while checking its Root payload.

## Alternatives and verification

Reject a universal mutable `Kb` holding disk paths, IO callbacks and current
values. Test two explicit snapshot values in one operation, draft listing
without compilation, and fresh checking when loading a root for validated use.
