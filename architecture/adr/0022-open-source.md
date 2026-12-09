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

Select dependencies whose terms permit distribution inside an Apache-2.0 project
without adding conditions for Kyyn's users. Permissive licences such as BSD, MIT,
ISC and Apache-2.0 fit. A copyleft or otherwise conditional licence is a question
to resolve explicitly before adopting the code, not after. Obtain legal review
where the implications are unclear; this ADR establishes no conclusion about any
particular combined artifact. Preserve the notices of any third-party code copied
into this repository and document local patches.

Kyyn is distributed as source through its Nix flake under
[ADR 0020](0020-distribution.md). The flake's lock pins the Nix package set, which
identifies the upstream source of every dependency, and the public binary cache
holds outputs built from those sources. Each dependency's licence file is part of its upstream source, and the
Nix package set places it in a separate output of that dependency's package.
Installing a cached build fetches only what the executable needs to run, so it
does not deliver those files: a person who wants them obtains them from the
pinned sources or those package outputs. Kyyn's licence and notice are in this
repository, which is the flake's source.

The project therefore ships no bundle of third-party notices with the installed
package or the cached binaries, installs no copy of its own `LICENSE` and
`NOTICE` beside the executable, and keeps no inventory of every package it is
built with. This follows the practice of Haskell tools distributed through Nix.
The owner chose it over generating a notice bundle in the build, judging the
bundle effort without a matching benefit while Nix is the only distribution
channel.

Revisit this when Kyyn is distributed outside Nix, for example as a standalone
binary, an installer or a container image: there the recipient has no pinned
flake from which to find each dependency's source and licence.

[Dependency sources](../../docs/dependency-sources.md) records licence evidence
inspected for selected packages, including the browser assets, whose licence
files ship with them. It is not an inventory of everything Kyyn is built with.

## Verification

- The repository root has the unmodified Apache-2.0 text and the project notice,
  and each Kyyn-owned Cabal package declares `Apache-2.0`.
- Third-party code copied into the repository keeps its own notice; the
  project's notice does not replace it.
- A new dependency under a conditional licence is resolved explicitly before it
  is adopted.
