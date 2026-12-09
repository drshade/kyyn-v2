# Kyyn

A toolbox for agents to build work that lasts.

Kyyn gives the agent you already use the tools to make its work repeatable,
checked and visible. What you work out together becomes a knowledge base in Git:
typed facts, the rules that check them, and the queries, flows and pages built
on them.

See [kyyn.io](https://kyyn.io) for what it does and what you can build with it.

## Install

Kyyn installs with Nix and needs Git. To download prebuilt binaries when
available, configure the [binary cache](docs/guide.md#use-the-binary-cache)
before installing.

```sh
nix profile install github:drshade/kyyn-v2
```

Then ask your agent to use it:

```text
Use kyyn-v2 to build a knowledge base in this folder. Run `kyyn-v2 guide` first.
```

[The guide](docs/guide.md) covers setup, a first change and every workflow.
`kyyn-v2 guide` prints the same text.

## Status and feedback

Kyyn is in early development. If something breaks or is missing,
[open an Issue](https://github.com/drshade/kyyn-v2/issues/new/choose); the guide
says [what a useful report contains](docs/guide.md#report-a-bug-or-request-a-feature).

## Develop it

Read [contributing](CONTRIBUTING.md), [the SDLC](docs/SDLC.md) and
[project practices](docs/PROJECT-PRACTICES.md). Start design work with
[architectural principles](architecture/principles.md) and
[the ADR index](architecture/README.md). The
[development history](https://drshade.github.io/kyyn-v2/) shows each decision
against what has been built.

## Licence

[Apache License 2.0](LICENSE). Kyyn-owned material copied from the KB template
or generated into your knowledge base need not keep Kyyn's licence text or
notice; see
[what a KB receives from Kyyn](architecture/adr/0022-open-source.md#what-a-kb-receives-from-kyyn).
