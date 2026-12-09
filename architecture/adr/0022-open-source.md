---
id: 0022
title: 'Apache-2.0; deliberate dependency, notice and contribution choices'
---

# Apache-2.0; deliberate dependency, notice and contribution choices

## Context

Kyyn's source and its prebuilt binaries are public. A public repository without
a licence grants nobody the right to use it, which contradicts the intent: Kyyn
is a set of tools meant to work alongside other tools, and KB authors compile
against its SDK and keep generated code in their own repositories. The owner
wants the fewest conditions on use, does not want a copyleft licence, and wants
to keep the ability to change the licence later.

## Decision

Kyyn-owned code and project documentation are licensed under the Apache License,
Version 2.0. This covers the host, the guest SDK, runtime and build helper, the
first-party plugins, the KB template, the tools and the documentation in this
repository. The owner chose it over MIT for its explicit patent
grant, its statement that contributions arrive under the same licence, and its
statement that the licence grants no right to the project's name.

The repository root carries the unmodified licence text in `LICENSE` and the
project's attribution in `NOTICE`:

```text
Kyyn
Copyright 2026 The Kyyn authors
```

Each Kyyn-owned Cabal package declares `license: Apache-2.0`. Source files carry
no per-file licence header; the root files govern. The name "Kyyn" is not
licensed by Apache-2.0.

This licence does not replace third-party licences or notices and does not
relicense copied code. Material with its own notice keeps it.

### What a KB receives from Kyyn

A KB is its author's work, and so is a plugin someone else writes; each is theirs
to license. Two kinds of project-owned material end up inside a KB:

- **Template and generated files.** `kb init` copies the KB template into the new
  repository, and Kyyn writes generated code and files into a KB as it is used.
  As an additional permission, the project places no attribution or notice
  condition on these copies: anyone may use, modify and distribute them without
  keeping the Apache-2.0 licence text or the project's notice.
- **Vendored first-party plugin source.** Installing a first-party plugin copies
  its source into the KB. That source stays under Apache-2.0, like any library
  a KB depends on.

The public-capability architecture and plugin authoring boundary stay independent
of the licensing choice. No mandatory signing or approval service and no plugin
compatibility lock follow from it.

## Outside contributions

Under Apache-2.0 section 5, a contribution intentionally submitted for inclusion
is by default under Apache-2.0, unless it states other terms or a separate
agreement applies. Submitting a contribution does not itself transfer copyright.
The owner wants to keep the option
of changing the licence later. When the first pull request from outside the
project's team is reviewed, consider whether a contributor licence agreement is
appropriate to preserve that option.

## Dependency selection and distribution

Review the actual sources included in native binaries, guest bundles, generated
code, runtime tools and web assets. Preserve applicable notices and document local
patches. Guest build-tool compiler integration needs this review as well as
distributed compiler tools; their absence from the user-facing API does not remove
them from the distributed software.

Select dependencies whose terms permit distribution inside an Apache-2.0 project
without adding conditions for Kyyn's users. Permissive licences such as BSD, MIT,
ISC and Apache-2.0 fit. A copyleft or otherwise conditional licence is a question
to resolve explicitly before adopting the code, not after. Obtain legal review
where the implications are unclear; this ADR establishes no conclusion about any
particular combined artifact.

The selected host/guest JSON libraries are recorded in [ADR 0007](0007-wire.md),
with source revisions pinned by flake.lock and source/license inventory in
[dependency sources](../../docs/dependency-sources.md). The inventory must cover
the actual locked host and guest dependencies, including upstream flake inputs.
Check the exact selected source/dependency terms alongside the compatibility proof;
API convenience alone is not distribution clearance. This is one
dependency-selection check, not a new runtime enforcement mechanism.

## Verification

For any distribution, check that Kyyn-owned artifacts carry the Apache-2.0
licence and the project notice, and retain their dependencies' required notices
and permissions. Confirm that generated and copied code is included in that
review. Do not replace third-party headers with the project's notice.

The root `LICENSE` and `NOTICE` and the Cabal declarations license the source
repository. They do not by themselves ship the licence and notice with built
artifacts: the installed package and the published binaries do not yet carry
Kyyn's own notice or their dependencies' notices. That delivery, and the review
of the binaries already published to the public cache, are outstanding and
tracked in [#384](https://github.com/drshade/kyyn-v2/issues/384).
