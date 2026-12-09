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
Kyyn is open source under the [Apache License 2.0](LICENSE). Files it copies
from its template or generates into your knowledge base carry no licence
conditions; see the [licensing decision](architecture/adr/0022-open-source.md).

## Develop it

Read [contributing](CONTRIBUTING.md), [the SDLC](docs/SDLC.md) and
[project practices](docs/PROJECT-PRACTICES.md) for prerequisites and proportionate
verification. Test scripts select suites; test headers explain coverage.

Start design work with [architectural principles](architecture/principles.md) and
[the ADR index](architecture/README.md). Earlier experiments live in the separate
`kyyn-v2-experiment` repository.
