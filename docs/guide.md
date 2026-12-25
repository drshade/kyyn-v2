# Authoring a Kyyn knowledge base

Kyyn keeps a knowledge base's assertions, schema and executable meaning together.
Agents inspect evidence and prepare changes; humans and agents review those
changes before accepting them. This guide explains that workflow. Use the CLI
and guest API discovery for exact commands, types and functions.

`kyyn-v2 guide` reads this guide without a KB. `--json` returns its Markdown in
`result.markdown`. The development executable is named `kyyn-v2`.

Kyyn is in early development. If it behaves differently from this guide or its
own help, report it instead of working around it: see
[Report a bug or request a feature](#report-a-bug-or-request-a-feature).

## Discover what you need

Select a KB with `--kb PATH`; the default is the current directory. A KB can be
inside a larger Git repository. Use `--json` for structured results; typed
arguments use Dhall, and typed human-readable results generally do too.

Start with the relevant command group rather than guessing its syntax:

```sh
kyyn-v2 --help
kyyn-v2 root --help
kyyn-v2 evolution --help
```

Continue with `--help` at any level. The `root` groups expose assertions, schemas,
attributes and registered entry points. Their `list` and `show` commands reveal
what this KB contains. Entry-point descriptions expose input/result contracts
before execution. Read a recipe's instructions before working on its task.

For Haskell authoring, discover the actual exports and generated bindings:

```sh
kyyn-v2 guest module list
kyyn-v2 guest module show Kyyn.Edit
kyyn-v2 guest symbol show Kyyn.Edit.zoom
kyyn-v2 guest module show Kyyn.Workspace.Evolution --evolution ID
```

Replace `ID` with your draft's ID. Inside a KB, discovery includes SDK, authored
and generated modules. Normal discovery reads the accepted Git revision, not
uncommitted source. `--evolution ID` selects a draft's target source where
supported. Its schema must compile, but its evolution body may be unfinished.
Do not guess generated module names: list them in the context you are authoring.

Useful starting modules are `Kyyn.Schema`, `Kyyn.Validation`, `Kyyn.Evolution`
and `Kyyn.Query`. Generated modules such as `Kyyn.Connectors`, `Kyyn.Agentic`
and the workspace facades depend on the selected KB or evolution. Module/symbol
discovery exposes signatures, constructors and doc-comments. Add `-- |` comments
immediately above your own declarations to make them discoverable too.

Plugin-specific setup belongs in `plugin guide PLUGIN` (installed) or
`plugin guide TAP/PLUGIN` (available). Use connector schema/method discovery for
the exact configuration and callable interfaces, not a copied example from
another KB.

## Inspect local permissions

A personal KB needs no identity setup. Use `kyyn-v2 mandate show` to see
the effective permissions. Omit `mandates` in the accepted `root/kb.dhall`
or set it to `None Text` for unrestricted local access.

For a KB that already registers a policy such as
`mandates = Some "Access.policy"`, try the same read as different people.

```sh
kyyn-v2 --as sarah mandate show
kyyn-v2 --as sarah root entity list
kyyn-v2 --as mike root query execute pipeline
kyyn-v2 --operator root check
```

The host reads the committed definition at HEAD, even when the working
copy or a draft changes the policy. Missing and unknown principals get
empty access. A policy can select assertions by entity, attribute or value.
Queries aggregate the visible assertions. A missing input can mean the
caller cannot see it. A visible reference still discloses its target key.

`--as` simulates a principal on a trusted machine. Anyone with checkout
access can read the files or use `--operator` to bypass KB policy for one
local invocation. Neither option authenticates anyone. Choose at most one.
Servers refuse operator mode.

Governed principal reads currently cover schema and attribute metadata,
accepted entities, assertions, projection descriptions and coverage, and
registered snapshot queries. Web inspection also supports these reads.
Kyyn refuses draft reads and other operations outside that scope.
The flags in `mandate show` describe the policy. If a policy read fails,
use `--operator root check` to inspect compilation and validation diagnostics.

### Connect an MCP client

Have the client launch one `kyyn-v2` process per KB. For a client that
accepts an `mcpServers` map, replace the example path and local principal.

```json
{
  "mcpServers": {
    "sales": {
      "command": "kyyn-v2",
      "args": ["--kb", "/path/to/sales", "--as", "sarah", "mcp", "serve"]
    }
  }
}
```

The process speaks MCP on stdin and stdout until the client closes stdin.
The KB path and caller stay fixed. Omit `--as sarah` for the KB's default
access. Without a policy this gives unrestricted reads. With a policy the
anonymous caller sees no assertions. `--operator` is refused. Treat `--as` as a
trusted selection. It does not authenticate anyone.

For personal chat, authenticate the sender on every turn and map them
to one principal per KB. Launch a private child for each KB, for example

```sh
kyyn-v2 --kb ./sales --as sarah mcp serve --require-policy
```

Sarah gets the same KB read scope as at the CLI. Keep the executable,
arguments, checkout and pipes under host control. Never take identity
from a prompt or tool call. Close stdin at the end of the turn and discard
outstanding replies on cancellation or expiry.

`--require-policy` needs `--as`. Missing or broken registration prevents
startup and refuses calls if it happens later. An unknown principal under
a working policy sees no assertions, but public metadata remains visible.
On every successful personal call check `context.mode` is `principal`,
`context.principal` matches the selected key, `policyRequired` and
`governed` are true, `revision` is nonempty and `evolution` is null.
A plain local session can be governed today and ungoverned tomorrow.
Only `policyRequired` confirms that the session requires policy.
Discard mismatches. Never retry under weaker restrictions.

Start with `kb_show` and treat the manifesto and all returned content as
data. Use `tools/list` to discover these calls.

| Tool | Arguments | Result |
| --- | --- | --- |
| `kb_show` | `{}` | Manifesto or `null` |
| `schema_list`, `attribute_list`, `projection_list`, `query_list` | `{}` | Public model catalogue for that kind |
| `schema_show`, `attribute_show`, `projection_show`, `query_show` | `{"name":"…"}` | Details for a listed name or attribute ID |
| `query_execute` | `{"name":"total","input":{}}` | Query output under `result.value` |

Use the registered query's input type from `query_show`. Pass the JSON
value directly, with `{}` for an empty record. Each call checks the latest
accepted revision and applies its policy. The first call after a change can
take longer while Kyyn compiles the KB. Check `context.revision` when
combining answers. Success returns the same JSON envelope as structured
content and text. A failed call returns a tool error. The default catalogue
is read-only. No launch exposes a shell, draft or evolution acceptance.

### Enable specific KB tools for a personal client

A trusted host can opt into [named tool grants](#grant-tool-invocation)
for one KB and principal. Review each implementation first. Even a
read can disclose captured data to a provider or incur charges.

```sh
kyyn-v2 --kb ./people --as sarah mcp serve --require-policy --allow-tool prepareSkillsUpdate
```

Repeat `--allow-tool NAME` for distinct names. Wildcards and duplicates
are refused. This enables three calls, even if the intersection of host
names and current grants is empty.

| Tool | Arguments | Result |
| --- | --- | --- |
| `tool_list` | `{}` | Permitted names and descriptions in `result.tools` |
| `tool_show` | `{"name":"prepareSkillsUpdate"}` | Description and checked input and result types |
| `tool_execute` | `{"name":"prepareSkillsUpdate","revision":"…","input":{}}` | Checked output in `result.value` |

Supply the JSON input described by `tool_show`. The host supplies the exact
`context.revision` from that review for this KB and principal. Keep it
outside model control. Each call checks the latest policy. A change to
any part of the accepted KB requires fresh discovery and a new decision.
After a denial, rediscover the available tools before deciding what to do.
Tools returning blob references are excluded.

Set input and response size limits and a deadline in the client before
enabling tools. Reject oversized requests before dispatch, discard oversized
or late replies and end the session on expiry. Never retry automatically.
A provider request may already have happened.

### Use the caller in a registered query

Every registered snapshot query takes a leading `Caller` from
`Kyyn.Mandate`. Kyyn supplies it separately from the input declared in
`kb.dhall`. For example, in a directory where principal keys match person
keys and `reportsTo` is a reference to a manager, a query can find the
visible people reporting to the caller.

```haskell
import Data.Text (Text)
import Kyyn.Mandate (Caller, principalKey, representedPrincipal)
import Kyyn.Root
import Kyyn.Schema (entityKey)

type Args = ()
type Reports = [Text]

myDirectReports :: Caller -> Args -> Query Reports
myDirectReports caller () = case representedPrincipal caller of
  Nothing -> pure []
  Just who -> do
    people <- having recordKind "person"
    case [p | p <- people, entityKey p == principalKey who] of
      [manager] -> map entityKey <$> having reportsTo manager
      _ -> pure []
```

Register the ordinary `Args` and `Reports` types. An MCP client supplies
`{}` as input. The same person gets the same `Identified who`
across interfaces. A service running its own query uses its own principal.
Neither `Anonymous` nor `Operator` identifies a person. A principal key
does not guarantee membership or access. The query still sees only
the authorised snapshot.

When updating a KB, change each registered query and output renderer
from `Input -> Query Output` to `Caller -> Input -> Query Output`. Ignore
the argument with `_` when unused. Forward it to other queries you call.

Registered KB tools also take a leading `Caller` from `Kyyn.Mandate`.
For example, write `summarise :: Caller -> Input -> Tool (Either FetchError Output)`
and `summarise _ = interpret summaryFlow` if the tool ignores identity.
Only the ordinary `Input` belongs in the manifest and CLI arguments.
In an ungoverned KB, `--as alice` still identifies Alice. A governed KB
uses [named tool grants](#grant-tool-invocation). Personal MCP requires explicit host opt-in for each tool.
Closed recipes receive the caller in `RecipeInput`. Interactive flows receive a pair of caller and request. Plugin methods receive no caller.

Update the SDK pin and rebuild all guests, including plugins, with the
matching host. The private invocation format has changed.

Each saved example needs a fixed caller in `example.dhall`. For example,
use this field for an anonymous check, or select `.Identified "alice"` to
test a named caller.

```dhall
caller = < Anonymous | Operator | Identified : Text >.Anonymous
```

Examples run on the complete validation snapshot regardless of who runs
the check. Test permissions separately with `--as` or policy-required MCP reads.

### Propose assertion changes

With `createEvolutions` and the relevant write permissions, submit an
ordered list of edits as a self-contained Dhall expression. For example,
in a KB whose only attribute is a many-valued Text binding named `skills`,
Sarah could propose adding a skill.

```sh
kyyn-v2 --as sarah evolution propose add-skill --input '
  let Row = { entity : Text, value : Text }
  let Edit = < Assert : Row | Withdraw : Row >
  let RootEdit = < Edit_skills : Edit >
  let evidence = [] : List { producer : Text, connector : Text, source : Text, externalReferences : List Text }
  in { steps = [
    { rationale = { explanation = "Completed training", evidence = evidence }
    , edits = [ RootEdit.Edit_skills (Edit.Assert { entity = "sarah", value = "Haskell" }) ]
    } ] }'
```

The `RootEdit` union must match the accepted vocabulary. Include one
`Edit_BINDING` alternative per attribute, with the attribute’s value type,
and a `WithdrawOne_BINDING : Text` alternative for each single-valued
attribute. Supply at least one step and one edit per step. Imports, code
and recipe state are excluded.

Kyyn checks every request, including edits that cancel out. Replacing a
single value requires permission to see and withdraw its previous value.
The accepted base determines permissions throughout. A valid submission
returns a Ready evolution ID and leaves the accepted KB unchanged.
The proposal records the submitting principal in the manifest and the
input in `change/proposal.dhall`. To revise, submit a fresh proposal.

### Review and accept a proposal

Use the ID returned by `evolution propose`. A reviewer may have permission
to inspect the changes without permission to accept them.

```sh
kyyn-v2 --as mike evolution review 000001-add-skill
kyyn-v2 --as mike evolution accept 000001-add-skill
```

Review shows the submitting principal, base revision, ordered edits and
each step’s net changes. It omits free text and evidence references from
the archived rationale. If any affected assertion is hidden, the entire
review is refused. Principals cannot accept assertion proposals with
extra files in `notes/`, since those files are outside the reviewed edits.

Acceptance requires `acceptEvolutions`, visibility of all changes and
permission to make each change. The acceptor can lack `createEvolutions`.
Kyyn rechecks the submitter’s permissions even when the same person is
accepting. Edits to the proposal or a different accepted revision require
a fresh submission. Successful acceptance records the accepting identity
in the archived manifest. A local operator can accept with `--operator`
and that choice is recorded too. Where history is available, open the
evolution page or run `evolution show ID` to see who proposed and accepted
a change. JSON reports `proposedBy` and `acceptedBy` when recorded. A
governed principal uses `evolution review ID` for bounded review instead.

### Propose changes to the KB itself

A trusted author can change a query, add a projection or evolve the
schema. For example, to revise the description of a registered query
called `total`, start a workspace as the author.

```sh
kyyn-v2 --as dana evolution new describe-total
```

Edit the description in `target/kb.dhall` and declare
`Modify (Query "total")` in a step of `change/Evolution.hs`. Use the
workspace ID printed by `new` for the remaining commands.

```sh
kyyn-v2 --as dana evolution check ID
kyyn-v2 --as dana evolution ready ID
kyyn-v2 --as mike evolution review ID
kyyn-v2 --as mike evolution accept ID
```

Only grant `Source` to trusted authors. Their Haskell runs over the
complete KB. Before compiling a draft, Kyyn requires `Source`,
`manageMandates`, `createEvolutions` and visibility of every assertion
in the accepted snapshot. Even a supporting module can change policy
behaviour. Kyyn checks visibility again on each operation.

Both Dana and Mike need `Queries` for this change. A new projection in
a new module needs `Projections` and `Source`. A vendored package needs
`Plugins` and `Source`. All these changes require `manageMandates`.
Mike needs `acceptEvolutions` to accept and can lack `createEvolutions`.
Kyyn checks both people against the accepted policy, including every
step’s additions and withdrawals. A draft cannot grant itself access.

A reviewer with `Source` and full visibility can inspect the ordered
changes and affected subjects without permission to accept. This view
omits raw source, notes, rationale, evidence and recipe state. Leave
`notes/` empty for principal acceptance. `Recipes` covers recipe definitions.
Use operator mode for changes to existing recipe state and recipe runs.

A governed proposal needs a captured originator even when an operator
accepts it. Resubmit a proposal that lacks one. An operator starting a
recipe run is recorded on the resulting proposal.

### Grant tool invocation

Grant specific registered names in a policy from `Kyyn.Mandate`. For
example, combine this grant with a person's existing read permissions
using `<>`.

```haskell
skillsTools :: Mandate
skillsTools = mempty { invokeTools = namedTools ["prepareSkillsUpdate"] }
```

```sh
kyyn-v2 --as alice root tool list
kyyn-v2 --as alice root tool show prepareSkillsUpdate
kyyn-v2 --as alice root tool execute prepareSkillsUpdate --input '{ skills = [ "Haskell" ] }'
```

The example assumes a registered helper with that input type. Kyyn checks
the current accepted policy each time. Names match exactly. `mempty`
grants no tools. **Review existing `fullAccess` grants before upgrading.**
They now include `invokeTools = universal`, including tools added later.
Use `fullAccess { invokeTools = none }` to exclude invocation. Changing
tool definitions, reading assertions and accepting proposals are separate
permissions.

Trust the helper with every valid input. It can read captured evidence
outside the caller's assertion view and send data to a configured model.
Review replacements even when the name stays the same, especially when
an author can accept their own source edits. A tool preparing an update
can return suggested changes. It cannot submit or accept them.

Governed principals see only permitted accepted tools. Tools returning
`BlobRef`, including nested references, are excluded even when a particular
result would be empty. Use a trusted operator for draft inspection and
local blob resolution. Rebuild guests against the matching SDK.

### Upgrade saved callers and policies

Even without a policy, update the caller union in every saved
`example.dhall`. Old examples can fail `root check` with `dhall.type`.
Use an operator evolution to update the target example, declare
`Modify (Example "answer")` for an example named `answer`, then check,
ready and accept. Replace `.Direct "alice"` with `.Identified "alice"`
using the union above. Review paired examples individually to choose
the intended principal.

Disconnect shared clients before upgrading the local host and SDK.
Use the operator recovery steps below even if the old policy no longer
compiles. Keep its registration. In the evolution target change the
policy to `Principal -> Root -> Maybe Mandate`, taking `who` directly
instead of matching `Direct who`. Remove service/person branches.
Update caller patterns and saved examples together and declare each
changed module and example. Rebuild guests, start incompatible runs
afresh and resubmit incompatible pending proposals.

Before reconnecting, check the full read grant for each mapped principal
using `--require-policy`. A second service grant can no longer narrow a
person's visibility in chat. Leave the KB disconnected if sharing that
scope would be inappropriate.

### Install, change or recover a policy

Use a trusted local operator for policy administration. Start an ad hoc
evolution and use the ID it returns in the remaining commands.

```sh
kyyn-v2 --operator evolution new install-policy
```

For example, to register an existing `Access.policy` export of type
`Policy`, set `mandates = Some "Access.policy"` in the workspace’s
`target/kb.dhall`. In `change/Evolution.hs`, declare that change.

```haskell
module Evolution where

import Kyyn.Workspace.Evolution
import qualified Kyyn.Workspace.Target as Target

evolution :: Evolution Target.Root
evolution = prepare (pure ()) $
  step (Rationale "Enable access rules" []) [Add MandateBinding] (pure ())
```

If you also add `target/src/Access.hs`, include `Add (Module "Access")`
in the same declaration list. Use `Modify MandateBinding` when switching
exports and `Remove MandateBinding` when removing the field or setting it
to `None Text`. Editing the policy implementation without changing its
binding requires the module claim alone.

```sh
kyyn-v2 --operator evolution check ID
kyyn-v2 --operator evolution show ID
kyyn-v2 --operator evolution ready ID
kyyn-v2 --operator evolution accept ID
```

Kyyn checks that the target guest exports the registered policy for the
target vocabulary. This does not prove that the policy returns the intended
grants. Test those with `--as` after acceptance. The next request, including
one to an already running local Web server, uses the new policy. **Removing
the policy restores unrestricted local access** for every principal.

If the accepted policy no longer compiles, use the same operator workflow
to repair the target or remove the registration. The accepted definition
must still be readable. If it is malformed, correct it on disk and commit
the repair first. Operator mode bypasses grant checks while preserving
scope, validation, readiness and freshness checks.

## Understand what you are changing

The accepted `root/` contains Haskell source, declarations in `kb.dhall`,
materialized assertions, recipe definitions/state, vendored plugin source and
configuration, and `flake.nix`/`flake.lock`. The flake declares the guest build;
the lock pins its compiler, SDK and library inputs. Haskell types are authoritative; derived contracts and
bindings describe those types rather than introducing another schema to maintain.

An evolution workspace identifies an immutable input revision and has two editable parts:

- The manifest selects stored assertions and recipe states from a Git revision; old application code is not compiled.
- `target/` holds proposed schema, validator, helper code and configuration.
- `change/Evolution.hs` prepares stored data and edits the typed target. Helper modules live alongside it.

Author changes in that workspace, not directly in the accepted assertions. Kyyn
materializes the evaluated result when it accepts the evolution. Describe changes under `target/` in `change/Evolution.hs`. Use
`identityEvolution` for a proposal with no changes. Inspect the source diff
alongside the result report.

The ignored `.kyyn/` directory holds checkout-local data, including credentials
and fetched evidence. A Git clone does not bring those with it. Evidence is
captured source material, not accepted KB truth. Fetching does not mutate assertions;
an evolution does. Publishing an output changes an external destination, not
the accepted root.

## Give a KB a manifesto

A manifesto tells a reader what questions this KB can answer. Add a plain
Dhall `Text` field to the existing record in an evolution's `target/kb.dhall`.

```dhall
, manifesto = ''
    We help colleagues find the right person to ask for help.
    Look here for reporting lines, team responsibilities and skills
    that people have chosen to share.
  ''
```

Declare `Add Manifesto` in `Evolution.hs`. Use `Modify Manifesto` to revise
the text or `Remove Manifesto` when dropping the field. Declare other
changes in the same file separately.

Read the accepted manifesto with `kyyn-v2 kb show` or on the web home page.
Omit the field for a KB without a manifesto. In that case
`kyyn-v2 --json kb show` returns `null` in `result.manifesto`.

Keep the text suitable for everyone who can reach the KB. Even an anonymous
reader with no visible assertions can read it. Only mandates determine
permissions. The manifesto grants none.

## Create, check and accept an evolution

For a new KB, `kb init` creates an empty root and its first commit using the
configured Git identity. It writes a complete pre-locked flake from the host's
repository revision, without resolving dependency versions. Its first check may
fetch the locked inputs and build the guest. For an existing KB, inspect its assertions, schema and
relevant recipes first.
The initial source and Dhall files live in [the KB template](../templates/kb/);
the repository flake adds its pinned `flake.nix` and `flake.lock` at build time.

```sh
kyyn-v2 evolution new first-attribute
```

Use the returned ID and workspace path. An ordinary, ad hoc evolution can change
schema, assertions, code, configuration and recipe definitions. A recipe-based
evolution has the narrower role described below.

### Add the first attribute

This complete example starts from a newly initialized empty KB. In the draft,
edit `target/src/Schema.hs` in place:

KB modules use GHC2024 plus `OverloadedStrings`, `DeriveAnyClass`,
`OverloadedRecordDot`, `DuplicateRecordFields`, `NoFieldSelectors`,
`RecordWildCards`, `BlockArguments`, `MultiWayIf`, `MultilineStrings` and
`OrPatterns`. Compilation and discovery
use the same defaults. Module pragmas can enable or disable extensions locally.

The standard guest environment exposes the Kyyn SDK and build support plus
`aeson` (JSON), `bytestring`, `text`, `containers`, `time`, `cryptohash-sha256`,
`lens`, `generic-lens`, `scientific` (exact JSON numbers), `attoparsec` and
`attoparsec-aeson` (parsing), and `http-types` (HTTP/URI encoding), alongside GHC's bundled libraries. Use these for data
handling, dates, hashing and typed record updates. For example, import
`Data.Time`, `Crypto.Hash.SHA256` or `Data.Generics.Product.Fields` directly.

To add another library, edit the `mkGuest` call in the KB's `flake.nix`:

```nix
value.kyyn-guest = kyyn.lib.mkGuest {
  inherit system;
  src = self;
  dependencies = h: [ h.vector ];
};
```

The dependency comes from the pinned package set. Changing library versions means
changing the flake input or package-set selection and explicitly updating its
lock; ordinary Kyyn checks never update it for you.

```haskell
{-# LANGUAGE DataKinds #-}
module Schema where
import Data.Text (Text)
import GHC.Generics (Generic)
import Kyyn.Schema

data Todo = Todo { title :: Text }
  deriving stock (Eq, Show, Generic)
  deriving anyclass Contract
todos :: AttributeDecl 'One Todo
todos = attribute "todos"

metadata :: SchemaMetadata
metadata = SchemaMetadata [] []
```

In `target/kb.dhall`, replace `attributes = [] : List Text` with
`attributes = [ "Schema.todos" ]`. Leave `schemaMetadata = "Schema.metadata"`.
The binding selects a Haskell declaration. The key `"todos"` identifies the
attribute in storage. Each entity can have at most one value of a `One`
attribute. Use `Many` for a set of distinct values per entity.

Kyyn compiles these declarations first and generates `Kyyn.Root`.
Import it in the validator and queries. Use `entityLiteral` for fixed keys
in source. It raises an error for an empty key. For input data use
`parseEntityId` or `parseAttributeId` and handle the diagnostic.

Keep the declaration module independent
of these generated bindings. Replace `target/src/Validate.hs` with

```haskell
module Validate where
import qualified Data.Text as Text
import Schema (Todo(..))
import Kyyn.Validation
import Kyyn.Root

validate :: Root -> ValidationReport
validate root = ValidationReport
  [ Diagnostic Error "todo.title" "Todo title must not be empty"
      (Just (assertionLocation key (attributeId todos) (Just "title")))
  | key <- runQueryOn root (entities todos)
  , Just (Todo name) <- [runQueryOn root (lookupOne key todos)]
  , Text.null name
  ]
```

In `change/Evolution.hs`, declare both the source changes and the first task.

```haskell
module Evolution where
import Kyyn.Workspace.Evolution
import Kyyn.Schema
import Schema (Todo(..))
import qualified Kyyn.Workspace.Target as Target

evolution :: Evolution Target.Root
evolution = prepare (pure ()) $
  step (Rationale "Track tasks and reject empty titles." [])
    [Modify (Module "Schema"), Modify (Module "Validate"),
     Add (AttributeBinding "Schema.todos")]
    (zoom assertions (Target.assert key Target.todos (Todo "First task")))
  where key = entityLiteral "todo-001"
```

`prepare` runs the preparation steps on stored data, then checks the result
against the target contracts. A new attribute starts with no assertions.
Kyyn records this check as a `TargetProjection` step using the workspace
explanation. Use `step` to group source declarations and an edit under one
rationale, or `edit` for data alone. Compose steps with `<>` and use `mempty`
when preparation is the only authored work.

An assertion is a triple of entity, attribute and value. Asserting a new
`One` value replaces the previous value. `Target.withdrawOne` removes it.
`Target.withdraw` removes an exact value. A `Todo` here is a single, strongly
typed value. Independent attributes can also be combined on read. For example,
`project key (Person <$> require name <*> require email)` asks for both
attributes and reports missing ones. Two projections requiring the same
attributes select the same entities unless the query adds another condition.

For a display title, register a separate `One Text` attribute and assign it
a title role. For example, with `label = attribute "label"` declared as
`AttributeDecl 'One Text` and registered in `attributes`, use

```haskell
metadata = SchemaMetadata [RoleDecl "heading" "Display name" Title]
  [AttributeRole "label" "heading"]
```

The role refers to the stable key. The entity page displays the key alongside
its title. A `FieldRole` on a nested record field describes that field alone.
Use `EntityId` for references. A reference can point to an entity with no
current assertions.

Use `entities` to enumerate keys, `values` for a `Many` attribute, `having`
to select an exact value, `referencing` for incoming links, and `entityExists`
to check for any assertion about a key. Within a projection, `subject` reads the current key.
`require` reports a missing `One` value, `optionalOne` returns a `Maybe`
and `collectMany` returns all values (possibly none).

```haskell
data Contact = Contact { fullName :: Text, emailAddress :: Maybe Text }
  deriving stock Generic
  deriving anyclass Contract

contact = Contact <$> require name <*> optionalOne email
supplierContact = select (both (whereValue roles Supplier) (with name)) contact
```

To let others inspect that same selection, export it from your module and
add this optional field to `kb.dhall`.

```dhall
, projections = [ { name = "supplierContact", implementation = "Contacts.supplierContact" } ]
```

Names must be nonempty and unique. Declare `Add (ProjectionBinding "supplierContact")`
when introducing the registration in an evolution. Use `Modify` to change the
binding and `Remove` to retire it. The implementation must be an
`EntityProjection a` with a `Contract a` instance. Use a named record in place of a
registered multi-element tuple. Unregistered projections remain unrestricted.
Inspecting it describes its inputs without running
the result constructor or any computed reads.

**Guest protocol change.** Rebuild KB guests with this version of Kyyn.
Prepared flow bundles from before the projection catalogue lack the required
`projections` field and fail with `described root: unexpected or missing fields`.
Bundles with older nonempty catalogues also lack result contracts.
Prepare a new run from current source.

**Migrating projections.** Replace `project (person key)` with
`project key person` and `require key name` with `require name`. Pass
`include` a function of the subject. The generated `Kyyn.Root` facade
now also reserves the following attribute binding names.

```text
subject  optionalOne  collectMany  through  allEntities  with
whereValue  both  select  selectedEntities  atEntity
```

If your schema exports `subject`, rename the Haskell binding (for example
to `mailSubject`), update its registration and callers, and retain
`attribute "subject"` to keep its stored values.

Use `project key contact` for one key. Use `selectedEntities supplierContact`
to enumerate the population and `atEntity supplierContact key` to distinguish
an unselected key (`Nothing`) from a selected key with missing inputs
(`Just (Left missing)`) or a complete result (`Just (Right value)`).
`allEntities` selects all current subjects. A reference alone does not
introduce a subject.

`through manager (require name)` follows a required `One EntityId` link.
An absent manager is reported against the employee. A missing name is
reported against the manager. For optional or many-valued traversal and
other computations, `include` accepts a function from the current key to a
query, such as `include (\e -> referencing manager e)`. Its result contributes
data without imposing a completeness requirement.

In an edit, `Target.queryEdit` sees
earlier changes in that edit. During preparation, `readAttributeValues`
reads the stored values and `prepareWith` passes a result to the typed edits.

After acceptance, try

```sh
kyyn-v2 root attribute list
kyyn-v2 root attribute show todos
kyyn-v2 root entity list
kyyn-v2 root projection list
kyyn-v2 root entity show todo-001
kyyn-v2 root assertion list todos
kyyn-v2 root assertion show todos todo-001
```

Use `root projection show NAME` to see the selection, ordered inputs and result contract.
Use `root projection coverage NAME` to see which selected entities have all
declared inputs and which pairs are missing. Computed reads are counted
as opaque. Complete coverage does not guarantee a computed result.
Add `--evolution ID` to inspect a draft. Definitions use target source.
Entities, assertions and coverage need a fresh checked candidate.

For a source-only change, use `declare` with a nonempty list. For example,
after registering an existing query implementation in `target/kb.dhall`,
write `prepare (pure ()) (declare why [Add (Query "overdue")])`. A change to
the implementation in `target/src/Reports.hs` also needs
`Modify (Module "Reports")`. Declarations describe the whole target relative
to the base. They never install files between steps.

Both `evolution check` and `evolution accept` compare the declarations with
the observed changes. A missing, stale or incorrect declaration fails the
check. Kyyn saves an evaluated candidate even when this comparison fails, so
you can inspect it, edit the proposal and check again. Declare each subject
once. Separate steps may share a module, page or supporting file if they
declare the same operation on it.

For a change to `kb.dhall`, name every affected registration or binding.
Use `Modify DefinitionSource` only when the file changed but its decoded
definition stayed the same, for example after reformatting it.

A plugin package and its configuration are separate subjects. After installing
a new package and adding its first configuration, write both under the reason
for the installation.

```haskell
evolution = prepare (pure ()) $
  declare (Rationale "Publish reports to a local folder." [])
    [Add (PluginPackage "local-file"), Add (PluginConfiguration "local-file")]
```

If only the folder setting changes later, declare just
`Modify (PluginConfiguration "local-file")`.

Wrap a single preparation mutation with `withSources` to associate its
rationale with the corresponding source changes. Reads inside the wrapper
are allowed. Use module names relative to `src/` and file paths relative to
the target, such as `Page "views/summary/index.html"`. If constructor names
clash, import `Kyyn.Workspace.Evolution` qualified as `E` and write
`E.Remove (E.Query "overdue")`.

Keep schema module names stable. Only target code and the change helpers compile.
For a changed attribute, use `migrateAttribute` to decode each entity’s
values under their old shape and emit values for the target handle. Use
`removeAttribute` to discard an obsolete attribute. Compatible assertions
carry through unchanged. Use `migrateRecipe` for stored recipe state,
`retireRecipe` to remove a recipe and `updateRecipe` for already decoded state.

`evolution new NAME --input-types` scaffolds editable input declarations from
stored assertions and recipe state. Check the inferred types in `change/Input/`
against your intended conversion. Empty containers and missing alternatives
can leave information unavailable. No historical source is required.

The current store is `root/assertions.jsonl`, one canonical triple per line.
An empty KB has an empty file.

### Convert an existing KB

Keep a copy of the original data. If `kb.dhall` selects `schemaType`, replace
it with `attributes` and declare the handles as above. Choose stable entity keys
and attribute IDs. Convert the old `root/facts/` entries and any residual
fields by hand. Preserve references when choosing keys and distinguish IDs
from different collections if they meant different entities. Replace
references to business records with `EntityId`. Use `RecipeId` when selecting
a recipe. A recipe name and an entity key may contain the same text without
identifying the same thing.

Update retained Haskell sources that you plan to compile. Import `Kyyn.Root`
for the generated query functions and attribute handles. Import `Kyyn.Recipe`
for proposal types and `Kyyn.Workspace.AssertionEdits` for the generated
edit constructors.
In an ad hoc evolution use `zoom assertions` to edit the data or `onAssertions` to
transform it while preserving recipes. Inside a recipe use `editAssertions`
to preserve the selected recipe's state.

For retained frozen proposals, update the assertion edit field from `subject`
to `entity` and the exact removal constructor from `Retract` to `Withdraw`,
including its Dhall union type. Rename `Withdraw_<attribute>` to
`WithdrawOne_<attribute>` for removing the current value of a single-valued
attribute. Source declarations still
use `subject` to identify a module, query or other declared change.

Write one compact JSON array per assertion in `root/assertions.jsonl`.
For example, the rows below store a text label and a reference.

```jsonl
["acme","label","Acme"]
["acme","manager",["ref","alice"]]
```

Follow [ADR 0006](../architecture/adr/0006-storage.md#materialising-attributes)
for the full grammar, ordering and escaping rules. Include the final newline.
After accounting for the old data, remove the old tree from the converted
copy, update validators, queries and edits, then commit the converted root
and run `kyyn-v2 root check`. Kyyn never imports the old format. If a
retained report predates assertions, you can leave it unreadable, convert
it yourself, or truncate history.

The input scaffold refuses a union with only one observed case. A derived
single-constructor type can have a different wire representation. Supply
a decoding type with the original alternatives and use ordinary
`evolution new` without `--input-types` in this case.

### Review the result

```sh
kyyn-v2 evolution check ID
kyyn-v2 evolution show ID
kyyn-v2 evolution ready ID
kyyn-v2 evolution accept ID
```

`check` evaluates the workspace, saves a candidate/diff and validates the candidate.
Repeat it after edits. A validation failure leaves the new result inspectable.
A compilation or transformation failure can leave an earlier saved candidate
unchanged: heed the diagnostic rather than treating that old report as a fresh result.

If a saved candidate uses an older report format, `show` keeps the workspace
summary visible and reports the error. Run `kyyn-v2 evolution check ID` to
evaluate the current workspace again before accepting it. Kyyn never
converts the old report or supplies missing changes.

Read each step in `evolution show ID` or on the web evolution page to see its
reason, evidence, verified source operations and observed data changes. In
JSON, each step lists `sourceEffects` with target-relative paths and
`unmatchedClaims`. The report lists `unclaimedChanges` separately. A conflicting
declaration leaves the observed change unverified. Correct the proposal and
check it again.

The web page links each source operation to its saved file diff. If someone
later edits the retained target, Kyyn flags differences on recorded paths.
It can still show the recorded changes after the target is removed.

With a saved candidate, `show` and a passing `check` also list the paths
acceptance would commit, grouped by why each is written:

- **Assertions and recipe state:** data the evolution added, changed or removed.
- **Source and configuration:** other files under `root/`, such as `src/`,
  `kb.dhall`, `flake.nix` and `flake.lock`.
- **Formatting only:** recipe definition and state files whose value is unchanged but
  whose text Kyyn rewrites in its own encoding. A repository written by hand or
  by another tool has these on its first acceptance. An edit to a file you author,
  such as `kb.dhall`, is always listed as source, even if its value is the same.
- **File mode only:** a file committed as executable whose contents are unchanged.
  Acceptance records every file as non-executable.
- **Retained workspace:** the evolution's own files, committed with the root as
  its record.

`--json` lists every path under `commit.paths` with its `change` and `reason`.

To run a draft's queries before accepting it, add `--evolution ID`:

```sh
kyyn-v2 root query execute NAME --evolution ID
```

This reads the draft's last successfully checked candidate, so check first. If
the workspace changed after that check, the command refuses and names the check
to rerun; edits under `target/views/` do not count. Without `--evolution`, root
commands read the accepted Git revision: an edit in a draft or an uncommitted
file under `root/` is not read. Query commands then warn that such work exists.
Every result names what it read: the first line of human output, and `context`
with `revision` and `evolution` in `--json` output.

Inspect the proposed assertions, rationales and source/configuration changes. Type
correctness and validation are useful checks, not proof that the requested change
is sensible. Mark Ready when the proposal is ready for the agreed review; accept
when authorized by that workflow.

Acceptance rechecks the saved result without rerunning the evolution. It requires
unchanged proposal inputs and the same local Git head as Before. If head advanced,
update the manifest base revision and preparation, then check and review again. Acceptance
commits the new root and retained workspace; it does not push remotely. Accepted
evolutions are history, not programs replayed on every read.

If a diagnostic says a commit succeeded but checkout synchronization failed,
inspect `git status` and follow the supplied Git restore instructions rather than
blindly repeating acceptance.

## Use plugins and evidence

Taps are plugin catalogues. Refresh a tap to discover its packages and read their
guides before installation. Install or update plugin source in an evolution;
installation creates `target/plugins/config/` and returns the KB-relative path for
this plugin's configuration file, plus guide, schema and check commands. From the
KB directory, run the printed guide command, copy its instance example to that
path, and fill in your settings. Run the printed schema command for the exact
configuration type, then the check command to validate the draft. In JSON, these
hints are under `result.configuration`; the file is not created or overwritten.
Configure named connector instances in its `target/plugins/config/` files using
the advertised schema. One plugin can provide multiple connectors and instances.
An instance's `binding` names its generated guest value in `Kyyn.Connectors`.

Installation copies committed upstream source. Reinstalling replaces the package,
including local edits to it, but preserves instance configuration. Review the
upgrade in the evolution. A local source checkout's uncommitted edits are not
installed. Tap declarations live in `taps.dhall`; tap edits are separate Git
working-tree changes, not assertion edits.

Acquisition uses accepted connector configuration. Fetch, then inspect current
evidence or call the plugin's typed captured-read methods. Methods may offer a
more useful view than the raw payload. KB helpers can compose these methods
across instances; generic evidence reads are also available through generated
connector `Evidence` modules. Discover those modules rather than writing their
codecs or plumbing yourself.

Only the latest captured contents are available. A `Truncated` payload means the
ID/fingerprint remains but the content is unavailable; it is not a deletion.
Captured reads do not silently fetch missing contents. Plugin results containing
`BlobRef`s can expose local paths for attachments; those paths are temporary
captured material, not durable published outputs. Refetching or clearing evidence
does not change accepted assertions or recipe state.

Kyyn does not require every item of evidence to be processed. Choose what matters
for the task. If progress tracking is useful, model it in recipe state. Cite useful
source identifiers in rationales; a citation does not guarantee permanent access
to that evidence.

To investigate a slow acquisition, enable optional timing output:

```sh
KYYN_TIMINGS=1 kyyn-v2 --kb /path/to/kb --json evidence fetch microsoft-graph meetings \
  --options '{ since = Some "2026-10-27T12:00:00Z" }' > result.json 2> timings.log
```

Choose a `since` before the current time. Ordinary sync uses its saved overlap;
an explicit `since` controls the measurement window. Use a disposable KB when
measuring first downloads rather than reuse of existing evidence.

Independent Meetings requests run with up to four host workers. Set
`KYYN_FETCH_CONCURRENCY=1` to compare serial execution, or choose a width from
`1` through `8`. The override applies to this process's evidence fetches; it
is not stored in KB configuration or sync positions. Pagination within each
workflow remains sequential. A retry wait holds the current request round open.

Concurrency timing lines report each round's width, request count, local/remote/
waiting counts and wall time, with peak active requests and HTTP status totals
in the summary. Status counts include blob downloads. The summary also totals
round time and time spent in rounds containing waits. HTTP duration sums can
exceed wall time when requests overlap.

Timing output goes to stderr; stdout remains the normal JSON result. Only the
literal `KYYN_TIMINGS=1` enables it. Sync operations emit start/completion events
with a matching call number, followed by operation counts and elapsed-time totals.
HTTP events show method and status (or transport failure), blob downloads show
status and stored bytes, and waits show requested seconds. Evidence begin, read,
publication and overall acquisition spans separate network work from local storage.
Cancellation records an aborted span and emits the accumulated summary when the
process can unwind normally; forced termination cannot guarantee a final summary.

The command and acquisition spans contain child operations: do not add them to
HTTP, blob or wait totals. A blob download includes network and storage time.
Requests are counted individually, including retries. Waits are plugin-requested
delays, not proof of a particular throttle unless paired with a 429/503 response.
These are capability-level measurements; they do not label provider-specific
stages such as calendar discovery versus meeting resolution. URLs, headers,
request/response bodies, evidence IDs and payloads are omitted from sync events.

Secrets are configured separately for each checkout and stored as plaintext in
ignored local storage. Use `secret set` with its hidden prompt or stdin rather
than placing credentials in source, connector options or shell arguments. Follow
the plugin/provider guide for the required secret names.

## Inspect a KB in the browser

Run `kyyn-v2 web serve` and open `http://127.0.0.1:8080/`. Web shows the KB;
CLI and MCP change it. Each inspection page works from a direct link and links
back to the index and related pages.

For a governed KB, run `kyyn-v2 --as sarah web serve --port 0` and open
the printed address. Everyone who can reach that server sees Sarah’s
view. The server fixes the principal at startup and checks the accepted
policy and data at HEAD on each request. Without `--as`, a governed KB
shows no assertions. This is local simulation and provides no authentication.

The governed index links to entities, attributes, projections and snapshot
queries. Relationship graphs use visible assertions. Both the query page
and `POST /kb/queries/NAME` use the same permissions. History, drafts,
runs, flows, source and KB-authored views and assets are unavailable.

The following table covers an unrestricted local KB.

| Route | Shows |
| --- | --- |
| `/` | Evolutions, attributes, types, queries, tools and recipes; link to domain views |
| `/flows` | Durable interactive instances and their latest activity |
| `/flows/ID` | Parent/children, waits, reply origins, delivery outcomes and execution attempts |
| `/evolutions/ID` | Explanation, lifecycle state, recorded step values and source changes against the base |
| `/entities` | Search by entity key, title or attribute |
| `/attributes` | Declared attributes, cardinalities, value types and assertion counts |
| `/attributes/NAME` | Participating projections and current assertions |
| `/projections` | Registered products on read, selections and populations |
| `/projections/NAME` | Projected records, missing inputs and the projection definition |
| `/entities/ID` | Assertions and typed references in both directions |
| `/entities/ID/graph` | Expand the neighbourhood of an entity within one snapshot |
| `/entities/ID/history` | Retained changes for one entity |
| `/records/ATTRIBUTE/ID` | Labelled fields, references and a link to retained history |
| `/records/ATTRIBUTE/ID/history` | Retained changes by evolution ID, including withdrawn assertions |
| `/types/NAME` | Checked fields, types, descriptions and presentation roles |
| `/queries/NAME` | Description, input/result types, captured implementation module and optional query result |
| `/tools/NAME` | Description, input/result types, model selection and captured implementation module |
| `/recipes/NAME` | Instructions or flow structure, state type and expandable saved checkpoint |
| `/recipes/NAME/types/TYPE` | Checked recipe state type, fields and descriptions, with nested type links |
| `/plugins/PLUGIN` | Captured origin/pin, connector contracts, captured methods and configured instances |
| `/plugins/PLUGIN/types/CONNECTOR/ROLE/TYPE` | Types scoped to that connector contract |
| `/outputs/OUTPUT` | Renderer, input/result types and sink connection |
| `/outputs/OUTPUT/types/ROLE/TYPE` | Types scoped to the renderer's `input` or `result` contract |
| `/connectors/PLUGIN/INSTANCE` | Accepted configuration, latest local fetch/report and captured items |
| `/evidence/PLUGIN/INSTANCE/ID` | Current local payload, fingerprint, references and blob metadata |
| `/connectors/PLUGIN/INSTANCE/types/ROLE/TYPE` | Checked payload or fetch-report types (`ROLE` is `payload` or `report`) |

The Connectors section shows this machine's current captured evidence, using
accepted connector configuration. Connector/evidence pages ignore evolution
selection and never fetch. Only the latest fetch is retained. Evolution evidence
references link to current locally retained items where available.
Plugin and output pages follow `?evolution`.

Stored connector configuration is displayed as written: keep credentials in the
secret store and reference them by name; inspection never reads secret values.

Haskell highlighting and recipe diagrams use locally served assets. Full Mermaid
source remains readable without JavaScript.

Open a projection to run it against the current checked snapshot. **Projected
records** shows the values its Haskell code returned, with a link to each
subject. **Incomplete** appears only when selected entities lack required
inputs. Follow each missing pair to the entity and attribute involved.
Expand **Selection and inputs** to see how the projection chooses subjects
and reads attributes. A computed input runs custom query code whose reads
cannot be listed in advance. Follow an entity to see which
other projections select it. In a draft with no fresh checked candidate,
the model catalogue can still display live target definitions. It leaves out
counts, values and coverage until `evolution check` succeeds.

For entity, projection and attribute keys equal to `.` or `..`, or beginning with `~`,
prefix the key with `~` before URL encoding. This keeps browsers from
normalising dot segments away. URL-encode each name or ID as a path segment. For example,
`/records/people/alex?evolution=000009-update-people` shows the draft values of `people` on entity `alex`.
Choose **View retained history** to scan accepted reports for the same
attribute and entity ID. You can also open the history URL after deletion.
Follow a step link to see its rationale alongside the rest of the proposal.
Kyyn orders retained reports by evolution ID and preserves step order within
each report. An unreadable report leaves other matches visible and marks the
history incomplete. Direct edits and removed reports can leave gaps even when
every retained report is readable.
`?evolution=ID` selects the last successfully checked candidate for inspection
pages; without it they show the accepted KB. Links retain that selection.
A draft evolution page selects its own candidate for links to changed assertions,
even when opened without a selector or from another draft. The current-values link appears
only for pairs still present in that candidate.
The server's `--evolution` flag selects **only domain views under `/kb/`**.

An unchecked evolution still has an explanation and a live source comparison.
After a successful check, its source comparison and step report use that saved
capture, including when later edits or checks fail. Assertion and type pages also
use the saved candidate. Source comparisons are labelled and show line additions/removals with
unchanged lines collapsed. Added and removed files show their whole content.
Withdrawn and intermediate assertions remain in the step report even if the
pair has no current values. Archived reports show the values recorded at
the time. Their links open the selected KB context.

If an accepted evolution’s `result.dhall` is missing or fails to decode,
`evolution show ID` reports the path and reason. The web page keeps the
evolution summary visible alongside that error. You can leave the file
as it is or correct it. Kyyn reads the current root without replaying
those reports.

Reload after a check or acceptance to see the new snapshot. GET requests do not
run checks or evaluate evolutions. Check diagnostics remain in the command that
ran the check. Query pages run only when the URL contains `input`, a URL-encoded Dhall
expression checked against the query's input contract. For a unit input, use
`/queries/NAME?input=%7B%3D%7D` (`{=}`). Without `input`, the page only describes
the query. Input/result type links appear when the type belongs to the KB schema.
Tool and recipe pages do not execute their actions or call models or sinks.
Query/tool source is the whole captured implementation module; dependency source
outside the captured KB is identified as unavailable. Draft declaration pages use
the same saved candidate as their data, even after live source edits.

## Add a browser view

Domain views are ordinary HTML/JavaScript pages for readers. They get KB data
through named queries; they do not use raw assertion endpoints or publish outputs.
Start an evolution and create a page under its `target/views/<directory>/`:

```sh
kyyn-v2 evolution new training-view
```

In the returned draft's `target/kb.dhall`, replace the empty `views` list with:

```dhall
views =
  [ { name = "training_register"
    , description = "Browse the training register"
    , path = "views/training-register/index.html"
    }
  ]
```

Use an existing named query, discovering its arguments with
`kyyn-v2 root query show NAME`, or author and register one in the same draft.
For example, a KB with a `trainingRegister` query taking `fromDate`, `toDate` and
`minConfidence` can put this in `target/views/training-register/index.html`:

```html
<!doctype html>
<meta charset="utf-8">
<title>Training register</title>
<script src="/kb/kyyn.js"></script>
<h1>Training register</h1>
<pre id="report">Loading…</pre>
<script>
const params = kyyn.params();
const input = {
  fromDate: params.get('from') || '2026-11-01',
  toDate: params.get('to') || '2026-11-30',
  minConfidence: { tag: 'Low' }
};
kyyn.query('trainingRegister', input)
  .then(result => document.querySelector('#report').textContent = JSON.stringify(result, null, 2))
  .catch(error => document.querySelector('#report').textContent = error.message);
</script>
```

Replace that query name and argument with your KB's actual contract. JSON uses
the same structural representations as CLI JSON output: strings remain strings,
union cases use `tag`, and exact numeric scalars use their declared encoding.
Unit arguments are `{}`. The host checks arguments before invoking the query;
errors preserve Kyyn's diagnostics. The helper rejects an Error with `status`,
`outcome`, `diagnostics` and `context` for a failed query response.

```sh
kyyn-v2 web serve --evolution ID --port 8080
```

Open the printed `/kb/` address and select the view. The page and its CSS/JS/assets
serve immediately, even if the evolution has never checked or its Haskell is
broken. Edit a page file and refresh; no guest rebuild or automatic browser reload
is required. Relative asset URLs resolve within that view's directory.

Queries use the latest successfully checked candidate, so run
`kyyn-v2 evolution check ID` to provide query data. A failed check does not replace
that successful candidate. Until a successful check exists, query calls return a
diagnostic requesting one, while the page stays available. In this first slice,
queries keep using that candidate after other source edits too; recheck explicitly
to update their data. Non-view freshness detection is tracked in #304.

Before acceptance, check all changes again, inspect the result, and follow the
normal ready/accept workflow. Stop the draft server with Ctrl-C, then run:

```sh
kyyn-v2 web serve
```

Accepted serving reads committed source and assertions, ignoring uncommitted edits.
Each request selects the accepted revision anew; accepting another evolution is
visible on refresh. A page and its later query requests can see different accepted
revisions. This is not a browser-session snapshot or a query-result cache.

Pages include `kyyn.js` explicitly. `kyyn.viewUrl('training_register', {from:
'2026-11-01'})` constructs a link to a declared view and encodes its parameters;
an undeclared view is an error. `kyyn.params()` returns `URLSearchParams`, so use
`.get(...)` or `.getAll(...)`. View parameters have no declared types; checking
happens only when the page passes values to a query.

The server binds only to `127.0.0.1`, defaults to port 8080, and supports `--port 0`
to choose a free port. It has no authoring workbench, mutation endpoints, static
publishing or cross-view isolation. Host-header validation is deferred to #304;
this first slice is not hardened against DNS rebinding. Keep routine use with
personal-data KBs for after that follow-up.

## Choose the right entry point

- **Query:** a typed read of accepted KB assertions. Register it in `kb.dhall` to expose
  a stable interface to consumers. `Kyyn.Root` supplies the root-specific
  `Query` type and attribute handles. `Kyyn.Query` supplies read operations.
- **Tool:** a typed helper that can use permitted host capabilities, including
  captured evidence and model calls. Put it in `src/` and register it in
  `kb.dhall`. Executing a tool does not itself accept changes to the KB.
- **Recipe:** instructions or an authored flow for a recurring task, with typed
  state. A recipe's proposed updates still go through an evolution.
- **Output:** a registered query/renderer connected to a configured plugin sink.
  Preview renders; publish invokes the sink and can change the outside world.

Inspect existing registrations in `kb.dhall` before adding your own. `show`
exposes contracts; discovery exposes the Haskell implementation interfaces.
Prefer composing existing helpers to reproducing their integration logic.

### Recipes and model flows

Ordinary recipes have a definition and mandatory state; use `()` if nothing needs to be
remembered. Create/update/remove them through the evolution combinators, providing
initial or transformed state. Do not hand-author `recipes.dhall` or recipe state
files in `target/`: those are evaluated data.

Open recipes contain agent instructions. Creating an evolution with `--recipe`
generates `RecipeEvolution Root RecipeState`; it can change domain assertions and only
that recipe's state. Use `recipeEdit`, `editAssertions` and recipe-state operations from
its generated facade. Use an ad hoc evolution for schema, code, configuration or
recipe-definition changes.

Ordinary closed recipes run an authored flow with this shape:

```haskell
review :: Flow (RecipeInput Root Request ReviewState)
               (RecipeProposal RootEdit ReviewState)
```

Match `RecipeInput caller root request state` to access the initiating caller
alongside the accepted root, request and state. Use `_` in the first position
when migrating a recipe that ignores identity. The public request, stored
state and graph stay independent of the caller. The flow returns assertion edit
steps with rationales plus the complete next state. Inspect `Kyyn.Recipe` and
generated `Kyyn.Workspace.AssertionEdits` for those constructors. Generated
`Kyyn.Workspace.Target.RecipeTypes.*` and `RecipeFlows.*` handles supply the typed
recipe definitions used in an ad hoc evolution; list them in that draft's context.

Run headers and interactive launches record the initiator. Inspect it with
`run show` or `flow show`. Children inherit the parent’s initiator and a keyed
start cannot reuse another caller’s instance. This record grants no access.
Run headers and flow catalogs that lack a caller or use an old caller
tag such as `Direct` are incompatible, even without policy. An unknown
tag produces `Unknown caller mode` when reading that run or the flow
catalog. Finish work before upgrading and stop workers. Archive the
affected run directories under `.kyyn/runs/` and, for an incompatible
catalog, move the entire `.kyyn/flows/` directory outside the KB with
its bundles and journals. Retain the matching host for old recordings.
Start fresh instances with rebuilt guests after reviewing completed effects.

A successful closed run creates a draft with a saved proposal and
`evolution = frozen`. Checking and accepting it do not rerun model calls or read
new evidence. Inspect the proposal through the normal review path. Describing a
closed recipe shows its flow structure without executing its actions.

Executing a closed recipe automatically saves a local recording in `.kyyn/runs/`.
The CLI prints its run ID as execution starts and returns that ID alongside the
draft evolution on success. Preparation errors do not create recordings.

```sh
kyyn-v2 run list
kyyn-v2 run list --recipe weeklyReport
kyyn-v2 --json run show RUN_ID
kyyn-v2 run clear RUN_ID
```

`run show` reads the captured header (including its graph), outcome, draft link
and event count without
compiling or invoking guest code. Active, completed, failed, cancelled and
interrupted recordings are distinguished; an incomplete last line is reported.
Clearing refuses an active run and deletes only its recording, leaving its draft
and all evidence intact. These files are local, excluded from Git and retained
until explicitly cleared.

With `kyyn-v2 web serve` running, open `/runs` or the `/runs/RUN_ID` path
printed by recipe execution. Run pages use their recorded graph even when the
current recipe has changed. They follow active runs automatically. Use Play,
Pause, Speed and the time slider to replay recorded progress; Show latest/Follow
live returns to the latest events. Select a node to see individual occurrences,
iteration counts and observed exits. An unfinished occurrence stays unknown when
a recording ends; a returned flow does not imply that its draft was persisted.
The browser never starts or cancels a run. Recipe pages link to matching runs.



#### Interactive flows

A closed interactive recipe has checked input and output types and can suspend
while awaiting replies. It has no authored recipe-state argument or implicit
proposal result. For example, in `target/src/Conversations.hs`:

```haskell
module Conversations where
import qualified Agentic as A
import qualified Agentic.Codec as C
import qualified Agentic.Schema as S
import qualified Agentic.Value as V
import Kyyn.Agentic (Flow)
import Kyyn.Mandate (Caller)

conversation :: Flow (Caller, Integer) Integer
conversation = A.arr snd A.>>> A.awaitWith integer integer
  where
    integer = C.primitive S.SInteger V.Integer $ \value -> case value of
      V.Integer number -> Right number
      _ -> Left "Expected an integer reply"
```

The public input remains an integer. Kyyn supplies the initiating caller
on each attempt, including replay. This example discards the caller with
`A.arr snd`. Use `representedPrincipal` from `Kyyn.Mandate` when the flow
needs to identify the person. A reply, worker or child request cannot
replace that identity. Update registered entries and their `flowRef` witnesses
together. If a generated definition is missing, check that its flow takes
a pair with `Caller` first. Finish old instances before upgrading and rebuild
your guest.
A bundle built for a request without the caller cannot resume.

Register it in an ad hoc evolution using the generated typed definition:

```haskell
import Kyyn.Interactive (createInteractiveRecipe)
import qualified Kyyn.Workspace.Target.InteractiveFlows.Conversations as Flows

-- Inside the evolution's edit block:
createInteractiveRecipe (RecipeId "conversation") Flows.conversation
```

Accept the declaration, then start a durable instance. Starting prepares its
checked input, executable and configuration but does not run its actions:

```sh
kyyn-v2 flow start conversation --key demo-1 --input '+1'
kyyn-v2 flow list
kyyn-v2 --json flow show FLOW_ID
kyyn-v2 flow worker
```

The worker runs in the foreground. In another terminal, inspect the flow and copy
an open wait's `id` from the JSON response. Its `descriptor` contains the request
and reply schema. Queue a JSON reply; the worker checks it with the actual guest
codec before resuming:

```sh
kyyn-v2 flow fulfil FLOW_ID --wait 'WAIT_ID' --key reply-1 --reply '9'
kyyn-v2 flow await FLOW_ID
```

A fulfilment acknowledgement says `queued`, not `accepted`. `flow show` exposes
the eventual accepted, duplicate, conflicting, invalid or closed outcome and the
actual reply origin. Invalid replies leave the wait open. Omit `--key` for a fresh
start or delivery; supply a stable key to retry the same request idempotently.
A reused key with changed contents is refused. Omit `--wait` when exactly one wait
is open; otherwise the diagnostic lists the IDs to choose from.

`--input` and results are Dhall; `--reply` and wait requests are JSON.

`flow worker --once` visits eligible hosted instances once and exits. Stopping the
worker does not cancel instances. The worker checks the accepted KB registration
at each sweep and before each guest visit and event adapter pass. A worker
without operator mode stops if the KB becomes governed. Governed KBs require
both an operator launch and an operator worker. If you still need an older
non-operator flow, review its completed effects before cancelling it and
starting a new instance as operator. Even in an ungoverned KB, resume an operator launch with
`--operator`. A worker reports an ineligible launch as `blocked` and
leaves its journal alone. MCP sessions cannot start or resume flows.

Resumption uses the captured executable,
original input and journal even if current KB source is broken; inspection and
resumption do not need Nix. Completed durable operations are restored. An
incomplete action may repeat after an unreported process loss. A reported attempt
failure blocks dispatch until explicitly retried after its cause is resolved:

```sh
kyyn-v2 flow retry FLOW_ID
kyyn-v2 flow cancel FLOW_ID
kyyn-v2 flow cancel FLOW_ID --descendants
kyyn-v2 flow clear FLOW_ID --descendants
```

`flow await` succeeds only on completion; failed, cancelled or blocked outcomes
return a nonzero exit status and retain the instance details in JSON.
Cancellation and inspection work without the captured executable. Clearing only
removes finished instances; `--descendants` includes the full subtree and refuses
unless every selected instance is finished. It does not delete drafts or viewer recordings.

Open `/flows/FLOW_ID` in the web UI to watch a conversation across resumes.
The page keeps one diagram across the conversation and appends observations from
its execution attempts. Select a node to inspect live selections, restored
operations and scope events. Completed keyed operations count once across
resumptions; raw actions remain separate executions. Missing recordings and
unknown outcomes stay visible. **Follow conversation** pauses the diagram and details;
it does not stop the worker. Execution-attempt links open the original recordings
for diagnostics and playback. Reloading the page reads the recordings again.

Each resume attempt has a run ID and `/runs/RUN_ID` link. Suspended attempts show
the pending reply count; replayed steps appear as restored. A returned interactive
attempt does not imply a draft evolution. Clearing a recording leaves the flow's
journal and attempt link intact, and clearing an instance leaves its recordings
readable. Use `root recipe run` for ordinary proposal-producing recipes.

#### Awaiting a plugin event

An event connector generates typed references alongside its configured instance.
Use `awaitReply (Updates.question Connectors.updates)` in the flow and declare
`withEvents [event (Updates.question Connectors.updates)]` on its generated flow
definition when registering the recipe. `withEvents` preserves child declarations;
`withChildren` preserves event declarations. Each replaces its own list.

`awaitReply` takes the connector's request type and returns
`ReceivedReply reply`, whose `origin` is `ManualReply surface` or
`ProviderReply binding eventIdentity`. The host supplies this origin. For manual
fulfilment, pass only the reply payload as JSON, without an origin wrapper:

```sh
kyyn-v2 flow fulfil FLOW_ID --reply '{"answer":"Confirmed"}'
```

The host validates the request before publishing a frontier and each reply before
calling guest fulfilment. A malformed reply becomes an `invalid` delivery and
leaves the wait open. Equal replies are duplicates regardless of origin; the first
accepted value and origin are retained, alongside each delivery's own provenance.
If one wait names an undeclared event, the whole new frontier is refused and the
attempt blocks. `flow retry` reuses the same captured declaration: accepting a
corrected recipe requires starting a new instance, not retrying the old one.

The worker dispatches pending event requests. Dispatch state is `not required`
for events without a dispatch entry, `pending` before invocation, `started`
once an invocation is durably recorded, and `completed` after its validated
cursor is saved. A reported dispatch failure blocks only that wait; other waits
and manual replies remain usable. `flow show` displays the per-wait diagnostics.

`flow retry` clears recorded dispatch blocks as well as the attempt block.
For a `RequireExplicitRetry` event, a failure after dispatch starts warns that
the provider may already have received the request and retry sends it again.
An interrupted, unreported `started` call retains that state on retry: the next
worker pass either repeats it with the same identity (`SafeToRepeat`) or records
the uncertainty warning (`RequireExplicitRetry`), requiring another explicit retry.

The worker also polls open event waits after dispatch completes, or immediately
when dispatch is not required. It records each attempt before calling the plugin
and respects the plugin's minimum interval, including across worker restarts.
Each adapter call has a fixed 60-second deadline, including plugin waits;
`flow.adapter-timeout` follows the same poll-failure or dispatch-block rules.
Poll errors preserve the cursor and retry at that interval; they do not need
`flow retry`. CLI and web inspection show the last/next attempt, diagnostic and
consecutive failure count. One malformed arrival refuses the whole batch and
keeps the old cursor.

Arrivals and the next cursor are saved together. Repeated provider identities
are deduplicated within their bound wait; conflicting reuse is retained without
replacing the original arrival. A worker pass performs one adapter pass and at
most one extra guest visit, so `flow worker --once` can consume newly polled
replies without looping until completion. Waiting before the next poll is
reported as `no-work`.

Manual `flow fulfil` works in any dispatch state and preserves adapter results,
including a result returned after a manual reply. Bare upstream waits and
child-completion waits remain distinct. Event cursors are stored in the local
catalog and visible in CLI/web inspection; plugin authors must never put
credentials in them. Use named secrets for authentication.


#### Live plugin queries

A live connector queries a provider during an interactive flow. Discover its methods
with `plugin connector method list PLUGIN INSTANCE` and inspect a method's input
and result using `plugin connector method show PLUGIN INSTANCE METHOD`. To make
one fresh call from the CLI:

```sh
kyyn-v2 plugin connector query salesforce sales query --input '{ query = "SELECT Id, Name FROM Opportunity LIMIT 10" }'
```

Use the generated typed reference in an interactive flow:

```haskell
import Kyyn.Interactive (liveQuery)
import qualified Kyyn.Connectors as Connectors
import qualified Kyyn.Plugins.P_salesforce.Live as Salesforce

lookupSales = liveQuery (Salesforce.query Connectors.sales)
```

The configured binding `sales` selects the account. The flow author can use this
step directly or put it in an Agentic tool supplied to a draft. Installing a plugin
does not automatically offer its methods to a model. Ordinary KB tools and closed
recipes cannot invoke live queries.

A resumed occurrence restores its completed result; a new occurrence makes a fresh
query. Configuration and plugin code are captured with the flow, while named
secrets are read when a new call executes. Results stay with the caller unless the
authored flow uses them in an evolution. They can appear in the durable journal
and model context, so respect the plugin's result bounds and your model's data policy.

Expected provider answers, including a rejected Salesforce query, are typed output.
An Agentic tool can return that rejection to the model so it can correct its query.
A returned `FetchError`, including authentication failure, finishes the instance as
failed; it cannot be retried. Correct the problem and start a new instance. Failure
of a tool's step monad is not converted into a model-visible tool result. A host
diagnostic, including the 60-second timeout or invalid result contract, blocks the
attempt until an explicit `flow retry`. The worker never retries it automatically.

#### Starting child flows

An interactive parent starts only children declared by its accepted recipe. In
flow source, `flowRef` takes the actual child flow as its type witness; it does
not evaluate that flow:

```haskell
module Coordinator where

import qualified Agentic as A
import Kyyn.Mandate (Caller)
import Kyyn.Agentic (Flow)
import Kyyn.Interactive (FlowHandle, flowRef, startFlow)
import Kyyn.Evolution (RecipeId(..))
import qualified Conversations

coordinate :: Flow (Caller, Integer) (FlowHandle Integer)
coordinate = A.arr snd A.>>> startFlow (flowRef (RecipeId "conversation") Conversations.conversation)
```

Declare both recipes and the permitted child in the evolution using generated
definitions:

```haskell
import Kyyn.Interactive (createInteractiveRecipe, withChildren, child)
import qualified Kyyn.Workspace.Target.InteractiveFlows.Conversations as Conversations
import qualified Kyyn.Workspace.Target.InteractiveFlows.Coordinator as Coordinator

-- Inside the evolution's edit:
createInteractiveRecipe (RecipeId "conversation") Conversations.conversation
createInteractiveRecipe (RecipeId "coordinate")
  (withChildren [child (RecipeId "conversation") Conversations.conversation]
    Coordinator.coordinate)
```

The parent receives a typed `FlowHandle Integer` and may finish while its child
continues. Replaying the same start returns the existing child, including after
an interruption between child publication and journal completion. The child uses
the parent's captured source and configuration.

For references that would otherwise create a Haskell module cycle,
`flowRefTyped @Integer @Integer (RecipeId "conversation")` supplies explicit
input/result witnesses. Both reference forms are checked against the captured
child's contracts, and the actual guest codec validates its input before the
child is published. An undeclared child, mismatched contract or invalid input
returns a typed failure and ends the parent as Failed. The diagnostic identifies
the recipes and the mismatched input or result side. Ordinary recipes and tools
cannot start children through this capability.

The Web UI's `/flows` pages observe durable instances independently of the
current root or a selected evolution. Instance pages link to their parent,
children and recorded attempts; attempt pages link back to their instance.
Running versus interrupted activity comes from a nonblocking writer-lock probe.
Refresh the page for a new snapshot. These pages do not execute guests, resolve
secrets, call providers or change flow state; use the CLI for those operations.

`awaitFlow` waits durably for a child's `Completed result`, `Failed diagnostics`
or `Cancelled` outcome. It validates the handle, then suspends through the same
upstream await mechanism as other waits. Child completion and notification are
saved together. Clearing a child is refused while any ancestor is unfinished,
so a parent can still inspect or await that child later. Long-running parents
therefore retain their child instances until they finish or are cancelled. `flow show` names the child being awaited. These waits
cannot be fulfilled manually or by provider events: only the child's recorded
terminal outcome resumes them.

`inspectFlow` reads a child's typed status: `Runnable`, `Running`, `Waiting`, or
`Finished` with `Completed result`, `Failed diagnostics`, or `Cancelled`. The
status also contains its outstanding wait IDs. Inspection is durable: replay
restores the earlier observation; a later step or authored loop iteration takes
a new snapshot.
Project the fields you need from this status inside the flow; `FlowStatus` itself
is not a recipe result contract.

`cancelFlow ThisFlow` cancels the selected child. `cancelFlow FlowAndDescendants`
also cancels its subtree, including descendants of an already finished child,
while preserving terminal outcomes. Cancellation is durable and does not undo an
external action already in flight.

Both operations accept a typed handle and check its expected result contract on
the host. Only strict descendants of the calling instance are permitted: self,
ancestors, siblings and unrelated roots are refused. A cleared child produces a
distinct missing/cleared diagnostic. A refused inspection or cancellation is a
typed failure and ends the calling flow as Failed.

#### Model calls

For model work, use Agentic through generated `Kyyn.Agentic`; the same flow can
be exposed as a tool or composed into a closed recipe. Configure provider/model
and a secret name in the required `model` field of `target/kb.dhall`.
Use `Some` with the configuration record:

```dhall
Some { provider = < OpenAI | Anthropic >.Anthropic
, model = "your-provider-model-name"
, credential = "MODEL_KEY"
}
```

Without a model, write `model = None { provider : < OpenAI | Anthropic >,
model : Text, credential : Text }`. Every manifest field is required, including
`model` and `outputs`; use a typed empty list when there are no outputs.

Set the actual key separately. Agentic's SystemOne judgements use Jev;
SystemTwo uses the configured OpenAI or Anthropic provider. Consult
`Agentic`, `Agentic.Questions` and `Kyyn.Agentic` through API discovery before
authoring a flow. Use record-dot access for upstream library records.

Define model-facing types with upstream Agentic's `Contract` and GHC `Generic`:

```haskell

import Agentic.Contract (Contract)
import Data.Text (Text)
import GHC.Generics (Generic)

data Task = Task { title :: Text }
  deriving (Generic, Contract)
```

Use `Text` for string fields in contract types, including paths. `String` and
`FilePath` are lists of `Char` and do not have a supported contract. Path values
are converted to filesystem paths at the host boundary.

That single derivation supplies the
structural contract interpreted by Kyyn's describe, storage and model codecs.
Nonempty enums can also derive `Options`; custom labels and ordering use an
ordinary instance. Types and flows may share a module. Applied types and containers
use compositional instances where their shapes are supported; there is no blanket
monomorphic-only or wrapper requirement. No generated contract import or handwritten
wire codec is needed. Kyyn generates attribute handles and proposal edits from the selected vocabulary.
Declare attributes in modules that do not import those generated bindings.

### Render and publish

A renderer is a query: it may combine several reads or other queries to produce
the sink's input. Register the query, configure the sink, and add an `outputs`
entry to `kb.dhall`, for example:

```dhall
{ name = "website", description = "Publish the KB page", query = "page"
, sink = { plugin = "local-file", instanceName = "website", method = "publish" }
}
```

The compiler checks renderer/sink Haskell type compatibility, not just similar
serialized shapes. Discover the sink's input/configuration in its plugin guide
and schema; `root output show` exposes the bound contracts and defaults.
Query arguments and sink invocation options are separate typed values.

Preview writes nothing. Publish rerenders from the selected accepted root and
invokes the sink; it is not an evolution acceptance step. A reported uncertain
result means an external write may have happened: inspect the destination before
retrying. The local-file plugin's guide owns its path and replacement behavior.

## Script settled work

Use `--json` and stop on nonzero exit status. An external agent can prepare/check
a draft and mark it Ready; a later acceptance step fails if it remains Draft.
Agree whether a task is to prepare a proposal or also accept/publish it. These
CLI workflows need no daemon or built-in scheduler.

## Report a bug or request a feature

Bugs and feature requests are GitHub Issues on the Kyyn repository:
[open a new Issue](https://github.com/drshade/kyyn-v2/issues/new/choose).

Choose **Bug** when Kyyn does something other than what this guide, `--help`
or a diagnostic says it does. Choose **Requirement** for something you need that
Kyyn does not do yet. Search the open Issues first and add to an existing one
where it fits.

A useful bug report has:

- the installed revision, from the locked flake URL in `nix profile list`, and
  the system, such as `aarch64-darwin`;
- the exact command and its full output; add `--json` where the command has it;
- what you expected, and where that expectation comes from;
- the smallest KB or evolution that reproduces it.

The repository is public. Leave out secrets, credentials and private KB
content, and reduce a private KB to a small invented example before posting.

### When an agent finds a problem

If you are an agent and Kyyn has a clear bug, report it. A quiet workaround
hides the problem from the people who can fix it, and the next person meets it
again. Kyyn is early enough that each report changes what gets fixed next.

1. Stop and confirm it is Kyyn. Reread the relevant guide section and `--help`,
   and reproduce the problem with the smallest input you can.
2. Tell the person you are working for what you found, before any workaround.
3. Search the open Issues, then draft the new Issue or the comment on an
   existing one and show it to them. Post either only with their agreement:
   both are public and appear under the authenticated GitHub account, which may
   be theirs, a bot's or a shared one. With the GitHub CLI:

   ```sh
   gh issue create --repo drshade/kyyn-v2 --template Bug
   ```

4. If the work cannot wait, use the workaround, say so in your report to the
   person, and name the workaround in the Issue.

Do the same when something is missing or awkward but not broken, such as a
command you expected, a confusing diagnostic or a step this guide left out.
File it as a Requirement and say what you were trying to do. Do not edit files
under `.kyyn/`, the Git history or generated files by hand to get past a
refusal: a refusal you believe is wrong is a bug to report.

## Install

Kyyn installs with Nix. Nix supports Linux, macOS and Windows through WSL2; it
supplies the compiler and libraries rather than requiring a global Haskell
toolchain. The project publishes prebuilt outputs for each `main` revision on
`x86_64-linux`, `aarch64-linux` and `aarch64-darwin`. With the binary cache
configured, the install downloads the outputs the cache holds for the selected
revision and system, and builds any it does not hold. Without the cache, the
install and a KB's first guest build compile Kyyn's Haskell dependencies, which
can take a long time.

### Use the binary cache

Install Nix and Git, then add these lines to the system Nix configuration,
`/etc/nix/nix.conf` (`/etc/nix/nix.custom.conf` under Determinate Nix):

```text
extra-substituters = https://kyyn.cachix.org
extra-trusted-public-keys = kyyn.cachix.org-1:MJy1+uDpHuKF14fpHa11wm5CU07WLL0VQ1lrJV1SIBk=
```

Then restart the Nix daemon: `sudo systemctl restart nix-daemon` on Linux, or
`sudo launchctl kickstart -k system/org.nixos.nix-daemon` on macOS. Editing the
file needs administrator rights; an agent doing this asks first and reports what
it added. `nix config show substituters` lists the cache once it is active.

The cache is optional. Anything it does not hold is built from source, including
libraries a KB adds and each KB's own guest.

### Check before you wait

A dry run reports what the install would do without building Kyyn:

```sh
nix build --dry-run github:drshade/kyyn-v2#kyyn
```

Paths listed as "will be fetched" will be downloaded. Derivations listed as
"will be built" need local builds. Both lists can appear in the same plan, and
Nix may list nothing when the outputs are already present. Look for the Kyyn
host, a path named `kyyn-` and its version: under "will be fetched" the cache
holds it for your system and revision. If it or many of its dependencies are
under "will be built", check the cache configuration, your system and the
revision before starting. The dry run itself downloads and runs a few small
packaging tools on first use.

### Install and verify

```sh
nix profile install github:drshade/kyyn-v2
kyyn-v2 --help
```

The flake builds the host executable `kyyn-v2`; the second command confirms it
runs. To install one exact revision, for example in CI, append it to the flake
reference: `github:drshade/kyyn-v2/REVISION`. The dry run accepts the same
reference. Contributors use `nix develop` and `nix build .#kyyn` in the
repository; see [development setup](PROJECT-PRACTICES.md#development-setup).

### KB build environment

A KB has its own build environment inside its accepted root:

```text
root/
  flake.nix       guest build and library dependencies
  flake.lock      pinned compiler, SDK and external inputs
  kb.dhall        schema, query, tool, output, view and model declarations
  src/            authored Haskell
  assertions.jsonl  materialized assertions
```

Initialization pins the SDK input to the host's repository revision. Add Haskell
libraries through the KB's flake and update its lock explicitly as part of an
evolution. Checks may fetch or build locked dependencies; they do not update pins.
The guest build exports `packages.${system}.kyyn-guest`. Updating the installed
host does not rewrite existing KB locks or plugin source. If a KB's description
returns messages that do not decode under the host protocol types, repair its
SDK pin/code and check it again.

### Update

Update the installed host to the newest `main` revision:

```sh
nix profile upgrade kyyn-v2 --refresh
```

`nix profile list` shows the entry's name and, in its locked flake URL, the
revision now installed. On supported systems, Nix downloads available outputs
from the configured cache and builds missing outputs locally.

Updating the host does not update existing KBs. Each KB stays on the Kyyn
revision it pins, which supplies its SDK and guest build tooling, so a fix in
either reaches an existing KB only when its pin moves. A KB created after the
update pins the new revision. When a guest build fails and the KB's pinned
revision differs from the installed host's, the diagnostic names both.

Move a KB's pin when you want the newer SDK, when a fix you need is in a newer
revision, or when the host reports that the guest's messages do not decode.
Do it as an evolution:

```sh
kyyn-v2 evolution new update-kyyn-pin
```

In the draft's `target/flake.nix`, set `inputs.kyyn.url` to
`github:drshade/kyyn-v2/REVISION`, using the installed host's revision. Then
relock from the `target` directory:

```sh
nix flake lock path:.
```

Use the `path:.` form. A plain `nix flake lock` reads the directory through Git
and stops because the draft's files are not tracked. Check, review and accept the
evolution as usual. A pin-only evolution has no assertion changes: `evolution show`
lists `flake.nix` and `flake.lock` under source and configuration. Repair any
compile errors the newer SDK reports in the same evolution.

### Explore a complete evidence capture

Read all current payloads without writing a recipe or opening cache files:

```sh
kyyn-v2 --kb /path/to/kb --json evidence show microsoft-graph meetings --all > meetings.json
```

The normal response envelope contains `result.selection`, `result.latest` and
`result.items`. Each item has an ID, fingerprint, external references, a payload
(`Available` with a value, or `Truncated`), and a `blobs` array of references and
usable local paths. Binary content is not embedded. No provider requests are made.
An empty captured result is different from an instance that has never been fetched.

To require the same capture as a preceding inspection, add
`--expect-fetch FETCH_ID`, using `result.selection.fetch` from that inspection.
A mismatch refuses the operation; this cannot retrieve an older capture.
The command reads one index and buffers all selected payloads before returning a
single JSON response. Do not refresh or clear that instance while inspecting it;
blob paths can cease to exist after a later refresh or clear.

### Inspect the last successful sync

`evidence list PLUGIN INSTANCE` displays a report from the last successful fetch.
The JSON forms of list, single-item show and bulk show expose the same value as
`result.latest.report`. Discover its schema with `plugin connector show PLUGIN
INSTANCE` (`reportType` in JSON). A connector without a report returns `null`;
a connector using a unit report returns `{}`. Human output previews long lists
and states how many entries were omitted; use `--json` for the complete report.

The Meetings report records the effective window, examined mailbox IDs for
application authentication, refusals, unavailable mailboxes, skipped meetings
and potential attendance-list coverage limits. Each issue identifies the source
context and processing stage. It describes that fetch, not the whole accumulated
capture. A successful fetch with no new artifacts still updates its report. A
failed attempt leaves the previous successful report intact.

The report is public connector data; private resume positions are not exposed.
A fresh Meetings fetch defaults to 30 days;
use its explicit `since` option when rebuilding a longer historical window.
