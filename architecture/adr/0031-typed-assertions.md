---
id: 0031
title: 'Typed assertions on write, typed products on read'
---
# Typed assertions on write, typed products on read

## Context

Commercial knows that Acme is a customer. Procurement learns that Acme
also supplies equipment. Finance needs payment terms before paying an
invoice. Making one department's record the definition of Acme forces
the others to supply information they may lack, duplicate the organisation,
or change a shared record every time a new role appears.

Separate three questions. What can we say about Acme? Which combinations
of statements may the KB accept? What information does a particular
operation require?

## Decision

```haskell
data Assertion = Assertion EntityId AttributeId Value
type Knowledge = Set Assertion
```

This is the logical model. `Value` is the closed, exact structural
algebra of [ADR 0005](0005-contracts.md). Equality includes structural
tags, scalar codec parameters and exact content. A reference to Alice
differs from text spelling her key. Record field order and the Haskell
module, unused union alternatives and documentation do not identify
assertions. List order and multiplicity do. Only the SDK and host handle
this representation. Authored code uses abstract knowledge, typed
attribute handles, queries and edits. It cannot construct arbitrary
triples or depend on a particular set implementation.

The logical unit of independently editable business knowledge is an
assertion about an entity. Its identity is the entity, attribute and typed
value together. A snapshot fixes the currently asserted set. A product is a
typed answer assembled from that set. Many products can describe the same
entity, and a product can include computed values and related entities.

This decision concerns domain knowledge. It leaves code, configuration,
recipe definitions and execution state under their own contracts.
[ADR 0004](0004-knowledge-base.md) owns snapshot selection.
[ADR 0006](0006-storage.md) owns the physical representation. There is
one set for all business data. A projected record has no independently writable copy.

For [mandated reads](0032-principals-and-mandates.md), the assertion set
seen by all readers below is the visible subset. References carry their
stored key without granting additional access. Validation and evolution
continue to operate on the complete authoritative knowledge.

### Entities and business roles

Use the parsers for external input. The convenience function `entityLiteral`
is for constant keys in authored code and raises an error on an empty key.

An entity exists when at least one current assertion uses its key. The KB author
chooses a stable nonempty text key, for example `"acme"`. Construction
checks syntax only. The first assertion introduces the entity. Removing
the last leaves no current entity, though references and retained history
can still mention it. An incoming reference alone creates no entity.
Authors must keep a key for the same entity across roles and time. Kyyn
cannot establish that two uses really mean the same organisation, especially
after pruning. It never merges identities on the strength of matching names.

```haskell
data EntityId
parseEntityId :: Text -> Either Diagnostic EntityId
entityLiteral :: HasCallStack => Text -> EntityId
entityKey :: EntityId -> Text

data AttributeId
data Cardinality = One | Many
data Attribute (c :: Cardinality) a
attributeId :: Attribute c a -> AttributeId
parseAttributeId :: Text -> Either Diagnostic AttributeId
attributeKey :: AttributeId -> Text
```

These are guest types. `Attribute` has nominal roles for both parameters
and private constructors. The KB-specific handles below come from the
[checked declarations](0005-contracts.md#attribute-declarations).

A business role is a KB-defined predicate. When membership itself is
knowledge, assert it explicitly. Here `BusinessRole` is a KB enum with
`Customer`, `Supplier` and `ApprovedPayee` cases. These are independent
memberships. An organisation can have several. A KB that needs to
distinguish a known refusal from an unknown status must model the refusal
as a value. Removing a membership merely withdraws that assertion.

```haskell
roles            :: Attribute 'Many BusinessRole
organisationName :: Attribute 'One Text
paymentTerms     :: Attribute 'One PaymentTerms
accountManager   :: Attribute 'One EntityId
dependsOn        :: Attribute 'Many EntityId
```

A reference carries no guarantee about the target's role or existence.
An address can be a single product value if it changes as a unit. Give a
separately maintained address its own identity when organisations share it.
The choice determines what can be changed and explained independently.

### Products on write and on read

Assert together what must be known together. Project together what is
useful together. The same type supports both choices.

```haskell
data Address = Address { street :: Text, city :: Text, country :: Text }

-- One stored value. The entire address changes together.
homeAddress :: Attribute 'One Address

-- Alternatively, compose three independently asserted text attributes.
addressFor :: Projection Address
addressFor = Address <$> require Fields.street
                     <*> require Fields.city
                     <*> require Fields.country
```

The first requires all three fields when asserting an address. The second
reports missing inputs when a consumer asks for a complete address.
Both produce an ordinary Haskell product. A projection may itself require
a stored product. Neither approach automatically maintains a second copy.
Give a shared address an entity ID if it has an independent life.

### Write through evolutions

A generated guest edit changes only the proposal's assertion set. It grants
no external effects or publication authority. [ADR 0010](0010-evolutions.md#typed-target-editing)
owns the enclosing step, migration and observation rules.

```haskell
queryEdit :: Query a -> Edit Root a
withdrawOne :: EntityId -> Attribute 'One a -> Edit Root ()
assert  :: EntityId -> Attribute c a -> a -> Edit Root ()
withdraw :: EntityId -> Attribute c a -> a -> Edit Root ()
```

For `One`, asserting a different value replaces the current assertion.
For `Many`, it adds a distinct value to a set. Reasserting the same
value leaves the set unchanged. The generated operations use the
[contract comparison](0006-storage.md#materialising-attributes) for
assertion, selection and withdrawal, regardless of authored equality
or ordering instances. Keep meaningful order inside a list
value or express it in the domain.

`queryEdit` runs a pure query on the working set, including earlier
operations in this edit. For example, to change one part of a stored
product with a known replacement available when the address is absent:

```haskell
relocate e fallback = do
  old <- queryEdit (lookupOne e homeAddress)
  let current = maybe fallback id old
  assert e homeAddress (current { city = "Cape Town" })
```

`withdrawOne` removes the current value and refuses absence. Use it
when the intent is to clear the slot regardless of its contents.
Use `withdraw` to require a particular value or withdraw one member
of a multi-valued attribute. The report retains the actual value in
both cases. There is deliberately no blanket entity deletion. Ending
a role must never erase independently acquired knowledge. Withdraw
each intended assertion explicitly. The last withdrawal ends the
current entity.

Withdrawal requires the exact assertion to be present. Otherwise refuse
the edit with the entity and attribute.
An instruction to remove Alice must not silently succeed if Bob has taken
over. Withdrawal never cascades into another attribute or entity.

### Construct a product on one snapshot

A generated `Query` reads one immutable root. The same program can run
on the root passed to a pure validator under
[ADR 0009](0009-capabilities.md). A projection composes required inputs
applicatively. Missing information is a typed result, distinct from a
structural decoding error.

```haskell
data Missing = Missing EntityId AttributeId
data Projection a                         -- abstract, Applicative
project     :: EntityId -> Projection a -> Query (Either (NonEmpty Missing) a)
subject     :: Projection EntityId
require     :: Attribute 'One a -> Projection a
optionalOne :: Attribute 'One a -> Projection (Maybe a)
collectMany :: Attribute 'Many a -> Projection [a]
through     :: Attribute 'One EntityId -> Projection a -> Projection a
include     :: (EntityId -> Query a) -> Projection a
entityExists :: EntityId -> Query Bool
lookupOne   :: EntityId -> Attribute 'One a -> Query (Maybe a)
values      :: EntityId -> Attribute 'Many a -> Query [a]
entities    :: Attribute c a -> Query [EntityId]
having      :: Attribute c a -> a -> Query [EntityId]
referencing :: Attribute c EntityId -> EntityId -> Query [EntityId]
referencing = having
```

`project e` supplies the subject to one applicative product. Evaluate
inputs left to right and accumulate all missing pairs in order, preserving
duplicates. `subject` reads the current key. `require` reports a missing
pair on absence. `optionalOne` and `collectMany` use `lookupOne` and
`values`. `include` runs a query at the current key and contributes its
result as data. It cannot change selection or contribute missing pairs.
`entityExists` tests whether any attribute has a member for that entity.
An incoming reference with the same key is insufficient. For an absent attribute,
`lookupOne` returns `Nothing` and `values` returns `[]`. `entities` lists entities
with a value, and `having` selects entities asserting that exact value.
For `Many` this tests membership. Inverse lookup covers direct references
only. A query must explicitly traverse references nested inside a product
or list value. [ADR 0006](0006-storage.md) defines deterministic ordering.

```haskell
data CustomerAccount = CustomerAccount Text EntityId
data Payee = Payee Text PaymentTerms

customerAccount :: Projection CustomerAccount
customerAccount =
  CustomerAccount <$> require organisationName <*> require accountManager

payee :: Projection Payee
payee = Payee <$> require organisationName <*> require paymentTerms

approvedPayees :: Query [EntityId]
approvedPayees = having roles ApprovedPayee
```

A successful `project acme payee` establishes completeness of these two
inputs only. A caller asking whether Acme is a supplier looks for
`Supplier` in `values acme roles` independently. This distinguishes a known
supplier with missing terms from an organisation with no supplier assertion.
Payment approval is a separate decision. A KB can require complete inputs
for every approved payee by running the same projection in
[validation](0011-validation.md). A computed product has no general inverse
back to edits.

### Inspectable products on read

**Entities, attributes and projections** answer different questions. Which
identity is this? What can we assert about it? What do we need to see it
as a particular business concept? A named projection makes that last
question discoverable. Its name identifies a consumer's definition in the
selected code snapshot. It confers no role, writes no membership and
does not restrict which attributes an entity may carry.

Separate *selection* from *completeness*. An organisation without a supplier
role is outside the supplier payment population. A supplier without terms
is in that population and incomplete. Neither result by itself rejects a KB.

```haskell
data Population
allEntities :: Population
with        :: Attribute c a -> Population
whereValue  :: Attribute c a -> a -> Population
both        :: Population -> Population -> Population

data EntityProjection a
select      :: Population -> Projection a -> EntityProjection a
atEntity    :: EntityProjection a -> EntityId -> Query (Maybe (Either (NonEmpty Missing) a))
selectedEntities :: EntityProjection a -> Query [EntityId]

supplierPayment :: EntityProjection Payee
supplierPayment = select (whereValue roles Supplier) payee

clusterNameForCustomer :: EntityProjection Text
clusterNameForCustomer = select (with customerName) $
  through psPortfolio (through reportsTo (require orgName))
```

This subject-relative `Projection` is the single product vocabulary, with
or without registration. Migrate explicit-key calls to `project key product`.
Use `through` for a related subject and `include` for arbitrary queries
such as fetching a fixed external key in the same snapshot. No second
explicit-key projection API survives.

`selectedEntities` lists distinct selected subjects in canonical order.
`allEntities` selects current subjects, `with` uses `entities`,
`whereValue` uses `having` (membership for `Many`) and `both` intersects
two populations. Express membership here. Further filtering by a caller
defines a separate query. `atEntity` returns `Nothing` outside the population
and `Just` of the ordinary `project` result inside.

`through` accepts only a required single reference. Use `include` for
optional or many-valued traversal. `through link inputs` requires the link on the current subject. If absent,
report only that missing pair for this branch. Otherwise interpret the
nested inputs at the referenced key, then resume siblings at the original
key. A reference does not assert target existence. A dangling portfolio
link therefore yields `Missing portfolio reportsTo` in the example, while
a subprojection of just `subject` returns the referenced key. Only the
finite declared path is traversed, even for cyclic data. A required stored
product is one input regardless of its internal fields.

Interpret the same applicative structure a second way for inspection.
Private constructors and compiler plumbing are omitted below.

```haskell
data Selection = AllSubjects | Present AttributeId | Equals AttributeId Value
               | Both Selection Selection
data Input = Subject | Required AttributeId | Optional AttributeId
           | ManyValues AttributeId | Through AttributeId [Input] | Computed
data ProjectionDescription = ProjectionDescription Selection [Input]
describe :: EntityProjection a -> Either Text ProjectionDescription

data Availability = Outside | Incomplete (NonEmpty Missing) | Complete
data Coverage = Coverage { availability :: Availability, opaqueInputs :: Natural }
coverage :: CheckedKnowledge -> ProjectionDescription -> EntityId -> Coverage
```

Describing a selection fails if an equality literal cannot be encoded by its attribute codec. A failed description is a diagnostic, never an empty population.

The host computes `coverage` over checked assertions using the checked description.
It tests selection and required attributes along the same paths.
Every result counts all syntactic `Computed` occurrences, including nested
ones on unavailable paths. Zero means no opaque reads. For the same
snapshot, description and subject, whenever guest evaluation returns,
the following equivalences hold in both directions.

| Host availability | Guest `atEntity` |
| --- | --- |
| `Outside` | `Nothing` |
| `Incomplete m` | `Just (Left m)`, identical pairs in identical order |
| `Complete` | `Just (Right value)` |

Structural coverage never executes a projection. When results are requested,
[the guest evaluates](0011-validation.md) the same registered product for
the complete subjects. The host cannot reconstruct the result from its inputs.
For example, the constructor can reorder fields or combine two inputs into one.
Complete means the declared inputs are available. It promises neither
successful computation nor business validity. Mark every computed input
opaque. Never infer additional requirements from an execution trace,
field names, output types, validation code or co-occurrence. Ordinary
`Projection` and `Query` remain available without registration.

Two projections selecting all subjects and requiring only a name match
exactly the same entities, even if their result types are Person and
Student. Selecting a student role changes that population explicitly.
A projection with no required inputs is complete for every selected entity.
Test these cases, multiple missing inputs, optional absence and a computed
input that would fail if evaluated during inspection. Compare completeness
with execution including nested missing pairs, a cycle, a repeated input,
a dangling reference and a supplier selected only when also active.
Reuse an input fragment across projections
and check that both report its requirements.

### Evolution and explanation

Adding an attribute does not populate it for existing entities. A binding
rename preserves the attribute ID. Changing value representation or
cardinality requires an explicit evolution accounting for existing values.
A new meaning gets a new ID. Never infer lineage from similar values.

[ADR 0010](0010-evolutions.md#observation-and-report-contract) records
the actual changes under each rationale. A computed answer alone creates
no stored change. The recorded step explains what changed, while the
effective date of an agreement is a business value. History may be
incomplete. Current knowledge stands on its own.

## Worked example and verification

Use the same Acme identity in every evolution.

| Reason | Asserted change | Observable result |
| --- | --- | --- |
| Register the account | Assert Customer, Acme's name and manager Alice. | The account reads successfully. No supplier membership is established. |
| Begin procurement | Add Supplier to the same entity. | Acme has both roles. The payee projection reports missing terms. Approval would fail validation. |
| Sign a supply agreement | Assert Net30 terms and ApprovedPayee, citing the agreement. | Both products read the same name. The approval rule passes. |
| Track delivery commitments | Assert that two commitments depend on release R. | Inverse lookup from R returns both identities. |
| Correct the agreement | Replace Net30 with Net60 and cite the amendment. | The payee sees Net60. The account is unchanged. The retained step explains both removal and addition. |
| End account management | Withdraw Customer and Alice as manager. | Supplier and ApprovedPayee remain. The account projection reports the missing manager. |

Check that a query within an edit sees earlier assertions. Exercise
withdrawal of a complete address, refusal on absence and exact withdrawal
against an intervening replacement. Check that an unrelated role survives.
Verify that a date supplied as payment terms fails to type-check. With
neither name nor terms, report both omissions. Reject withdrawing a
different manager. Check that removing one dependency preserves the other.
Rename the terms binding and retain its ID. Remove the amendment report
and confirm that Net60 is still visible without attributing it to the old
agreement.

## Alternatives and consequences

A mandatory outer product makes completeness easy to check at construction
but couples independently acquired facts to one shape. Separate records
per role permit different shapes but require an explicit way to share
identity and reconcile common fields. Typed assertions put that identity
at the centre and move completeness to projections and validation. The
cost is explicit attribute identity and fewer static guarantees about
which entities can carry a given attribute.

The cost of loose attributes is explicit validation across them. An
attribute can hold a whole typed product when those guarantees belong
at construction. Domain ordering must be explicit, for example a list
of references or a rank. Do not infer it from iteration or file order.

To adopt this model owners or agents convert existing business data
and authored code. For example, give each order a stable entity ID
and assert its complete payload under a single order attribute. Resolve
collection-local ID collisions and rewrite references deliberately.
A former singleton field can use a KB-chosen entity. Preserve significant
ordering explicitly. Remove old fact files. No compatibility reader,
dual writes or automatic conversion. Update retained reports only if
they need to be read. An unreadable report cannot prevent current reads.

Representation changes can be expensive. Adding even an optional
field to a stored address requires migrating each address to include
the field, possibly with `Nothing`. Changing a natural to an integer
changes its tag even if the digits stay the same. Adding an unused
case to an existing multi-case union leaves current assertions intact.
An entity reference exposes no expected business role in discovery.
Document the intended target and check that rule in validation.

Adoption is a direct conversion outside the evolution mechanism. The
new tool cannot open the old format to perform it. The conversion has
no automatic evolution report or rationale. Migrating fixtures, installed
journeys and any reports owners want to keep readable is part of the cost.

The model draws on [Datomic's assertions and retractions](https://docs.datomic.com/transactions/model.html)
and [Project:M36's typed values](https://github.com/agentm/project-m36/blob/master/docs/new_datatypes.markdown).
Neither a particular database engine nor a complete transaction history
is required by this contract.
