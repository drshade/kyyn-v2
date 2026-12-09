# Kyyn

Track development progress -> https://drshade.github.io/kyyn-v2/

Kyyn is an agent/human workbench and runtime for executable knowledge bases.
Facts, Haskell schemas, validation, tools and recipes evolve together through
reviewable proposals in Git.

The development CLI supports KB initialization, typed evolutions and acceptance,
source plugins/taps, latest evidence, typed per-recipe state, model-assisted tools,
closed recipes and API/fact browsing.

## Use it

```sh
nix profile install github:drshade/kyyn-v2
kyyn-v2 --kb /path/to/my-kb kb init
kyyn-v2 --kb /path/to/my-kb evolution new first-change
```

Start with [the user guide](docs/guide.md) for setup, a first evolution and the
available workflows. The executable is named `kyyn-v2` to coexist with kyyn-v1.
There are no published releases; this is a development source build.
Kyyn is open source under the [Apache License 2.0](LICENSE). You may use,
modify and distribute Kyyn-owned material copied from the KB template or
generated into your KB without retaining Kyyn's licence text or attribution
notice. Vendored first-party plugins remain under Apache-2.0. See
[what a KB receives from Kyyn](architecture/adr/0022-open-source.md#what-a-kb-receives-from-kyyn).

## Develop it

Read [contributing](CONTRIBUTING.md), [the SDLC](docs/SDLC.md) and
[project practices](docs/PROJECT-PRACTICES.md) for prerequisites and proportionate
verification. Test scripts select suites; test headers explain coverage.

Start design work with [architectural principles](architecture/principles.md) and
[the ADR index](architecture/README.md). Earlier experiments live in the separate
`kyyn-v2-experiment` repository.
