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

The logical unit of independently editable business knowledge is an
assertion about an entity. Its identity is the entity, attribute and typed
value together. A root denotes the currently asserted set. A product is a
typed answer assembled from that set. Many products can describe the same
entity, and a product can include computed values and related entities.

This decision concerns domain knowledge. It leaves code, configuration,
recipe definitions and execution state under their own contracts.
[ADR 0004](0004-knowledge-base.md) owns snapshot selection.
[ADR 0006](0006-storage.md) owns the physical representation. A record,
collection or file used to encode assertions does not define the business
roles of an entity. A projected record has no independently writable copy.

### Identity and schema

An entity has one stable KB-local identity across roles. An attribute has
one stable KB-local identity across entities. Neither identity depends on
a display label, Haskell field spelling, file path or Git revision. A
reference is an entity identity. Inverse lookup follows the same assertion
in the other direction. It does not maintain a second authored link.

The KB declares attributes in Haskell. Kyyn checks the declarations with
the root contract and exposes typed handles to the guest. The following
signatures describe the KB-specific guest boundary. Private constructors,
codec arguments and the generated module layout are omitted.

```haskell
data EntityId
data AttributeId
data Cardinality = One | Many
data Attribute (c :: Cardinality) a

attributeId :: Attribute c a -> AttributeId

organisationName :: Attribute 'One Text
paymentTerms     :: Attribute 'One PaymentTerms
accountManager   :: Attribute 'One EntityId
dependsOn        :: Attribute 'Many EntityId
```

Each declaration binds an explicit attribute ID to one cardinality and
one value contract. Reject duplicate IDs. Include these bindings in the
checked root contract identity so edits to the vocabulary invalidate
dependent bindings. A handle belongs to that vocabulary. The author
cannot coerce its cardinality or value type to bypass checking. Use the checked values and exact
codecs of [ADR 0005](0005-contracts.md). Distinguish an entity reference
from ordinary text and from a collection-local fact key. A reference carries
no implicit promise about the business role of its target. The KB owns
those requirements.

A value can itself be a product or sum. For example, an address can be
one value if it changes as a unit. Give a separately maintained address
its own identity and refer to it when several organisations share it.
The choice determines what can be changed and explained independently.

### Write through evolutions

The guest edits the selected proposal through the fact edit capability of
[ADR 0010](0010-evolutions.md). The generated workspace bindings specialise `Edit`
to the concrete target `Root` inside a fact edit. They grant no publication or external IO authority.

```haskell
assert  :: EntityId -> Attribute c a -> a -> Edit Root ()
retract :: EntityId -> Attribute c a -> a -> Edit Root ()
```

For `One`, asserting a different value replaces the previous assertion.
For `Many`, it adds a distinct value to an unordered set. Retracting
removes only the specified assertion. Reasserting a present value or
retracting an absent one leaves the set unchanged. Equality uses the
checked value, never the printed syntax. Preserve meaningful order inside
an ordered value or model it explicitly in the domain.

The compiler checks the supplied value type. The host checks persisted
values and cardinalities against the selected contract. An undeclared
attribute, malformed value or two distinct stored values for `One` is a
structural error. Missing information alone is permitted. Removing one
role does not delete the entity's other assertions or cascade through
references. Reusing an identity for a different subject is invalid.

### Read a product for a purpose

All reads in a query refer to the same immutable snapshot under
[ADR 0009](0009-capabilities.md). The KB-specific query interface is:

```haskell
optional    :: EntityId -> Attribute 'One a -> Query (Maybe a)
require     :: EntityId -> Attribute 'One a -> Query a
values      :: EntityId -> Attribute 'Many a -> Query [a]
referencing :: Attribute c EntityId -> EntityId -> Query [EntityId]
```

Absence yields `Nothing` or an empty result. A required read fails with
a diagnostic identifying the entity and attribute. Invalid stored values
never appear as absence. Multi-value and inverse reads return distinct
results without business ordering. An author must supply the ordering
when it matters.

```haskell
data CustomerAccount = CustomerAccount Text EntityId
data Payee = Payee Text PaymentTerms

customerAccount :: EntityId -> Query CustomerAccount
customerAccount e =
  CustomerAccount <$> require e organisationName <*> require e accountManager

payee :: EntityId -> Query Payee
payee e = Payee <$> require e organisationName <*> require e paymentTerms
```

Both queries use the same name. A successful `payee` query establishes
that these inputs were available. Eligibility to receive a payment is a
separate business rule. Product construction alone confers no authority.
There is no general inverse from a computed product to a set of edits.

### Completeness and meaning

A KB can accept incomplete knowledge while requiring a complete product
for a specific operation. A rule that must hold for every accepted root
belongs in the pure validator of [ADR 0011](0011-validation.md). It checks
the supplied facts directly, without invoking an effectful query. For
example, require payment terms for every approved payee. A validator can
also require a reference to resolve to a person with a particular role.

Absence means no current assertion. To distinguish an explicit refusal,
a dispute or a known negative answer, model it as a value. In particular,
an empty result alone does not establish that no dependency exists in
the business.

### Evolution and explanation

Adding a new attribute does not populate it for existing entities.
Renaming a Haskell binding while keeping its ID and meaning preserves
identity. A change to value representation or cardinality requires an
explicit evolution accounting for existing values. A new meaning gets a
new ID. Do not infer identity from matching names or values.

For each step compare the assertions before and after the edit. A
replacement explains both the old assertion's removal and the new one's
addition under the same rationale and evidence. Keep changes from separate
steps even when they cancel. A no-op keeps its reason without inventing
an assertion. A newly computed answer alone creates no stored change.

A retained step can explain an observed change. It cannot establish when
the underlying business event happened. Model effective dates explicitly.
Use the retention rules of [ADR 0010](0010-evolutions.md). Reading current
knowledge requires no historical replay. A gap in retained reports cannot
supply an earlier value, reason or complete historical snapshot.

## Worked example and verification

Use one identity for Acme throughout. Each row describes a separate
evolution and the reason its author gives.

| Evolution | Change | Observable result |
| --- | --- | --- |
| 1. Register the account | Assert Acme's name and Alice as account manager. | The customer account reads successfully. The payee query identifies missing terms. |
| 2. Sign a supply agreement | Assert Net30 terms for Acme and cite the agreement. | Both products read the same name. Neither needs a duplicate organisation. |
| 3. Track delivery commitments | Assert that two commitments depend on release R. | Inverse lookup from R returns both identities. |
| 4. Correct the agreement | Replace Net30 with Net60 and cite the amendment. | The payee sees Net60. The account is unchanged. The retained step explains both changes. |
| 5. End account management | Retract Alice as Acme's manager. | The account query reports the missing manager. The payee still reads successfully. |

Verify that a date supplied as payment terms fails to type-check. Verify
that adding a second dependency preserves the first and that retracting
one preserves the other. Rename the terms binding and check that its
identity survives. Remove the amendment report and confirm that the
current payee still has Net60 without attributing it to the old agreement.

## Alternatives and consequences

A mandatory outer product makes completeness easy to check at construction
but couples independently acquired facts to one shape. Separate records
per role permit different shapes but require an explicit way to share
identity and reconcile common fields. Typed assertions put that identity
at the centre and move completeness to projections and validation. The
cost is explicit attribute identity and fewer static guarantees about
which entities can carry a given attribute.

The model draws on [Datomic's assertions and retractions](https://docs.datomic.com/transactions/model.html)
and [Project:M36's typed values](https://github.com/agentm/project-m36/blob/master/docs/new_datatypes.markdown).
Neither a particular database engine nor a complete transaction history
is required by this contract.
