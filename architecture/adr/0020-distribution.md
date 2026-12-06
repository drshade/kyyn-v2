---
id: 0020
title: 'Native host installation and KB-owned Nix provisioning'
---
# Native host installation and KB-owned Nix provisioning

## Context

Authors need mature guest libraries without manually assembling compilers and
package databases. Nix can provision the compiler and dependencies selected by a
KB; Kyyn must distinguish that setup from checking or invoking accepted code.
Agents should be able to diagnose setup on an ordinary user's machine.

## Decision

Build the native host from this repository's flake and locate a supported Nix
installation and Git executable. The flake exports `packages.${system}.kyyn`
and makes it the default package, alongside the guest SDK and KB build helper.
Install with:

```sh
nix profile install github:drshade/kyyn-v2
```

Contributors use `nix develop` for the pinned toolchain; ordinary Cabal commands
remain available inside that environment. KB templates pin their SDK input to
the repository revision that built the host. Later dependency changes remain
explicit KB source changes, not automatic host-upgrade rewrites.

Each KB's `flake.nix` and `flake.lock` own its guest build and
dependencies under ADR 0002. GHC is supplied by that environment, not by a global
Cabal setup. Authors may select arbitrary
Haskell libraries, subject to their chosen compiler/SDK actually building them.

The standard guest environment explicitly exposes the Kyyn SDK and build support,
`aeson`, `bytestring`, `text`, `containers`, `time`, `cryptohash-sha256`, `lens` and
`generic-lens`, `scientific`, `attoparsec`, `attoparsec-aeson` and `http-types`, alongside the compiler's bundled libraries. These cover ordinary
structured data, collections, time arithmetic, hashing, typed record updates,
exact decimal rendering, parsing and HTTP/URI encoding;
authors should use them instead of implementing those facilities in each KB.
The locked package set selects their versions. A KB may add dependencies through
`mkGuest`'s `dependencies` function or select its own `haskellPackages`; neither
requires a host configuration change. The guide owns the author-facing library
list and flake example.

Nix is a user prerequisite on Linux, macOS and Windows through WSL2. This is not a
native Windows execution promise. Installation may require OS permissions, daemon
setup or authentication; report those requirements explicitly rather than changing
host configuration silently. Resolve the Nix executable once through installation
configuration and invoke its absolute path; an agent can use it without changing
an existing terminal's PATH. Do not require users to understand compiler internals.

### Locked builds during ordinary operations

The host invokes Nix for the selected captured source and lock. A check may fetch
locked sources or cached outputs and build missing dependencies. It never updates
the lock or resolves an alternative version. There is no mandatory separate
preparation lifecycle. Authors explicitly update missing/outdated locks as an
ordinary source change; checking reports that need rather than doing it implicitly.

Cold builds may be expensive. Show dependency/build progress and distinguish a
cached execution from a fresh build. Measure representative cold/warm workloads;
Nix installation alone does not establish that the selected package set builds.
Offline execution/rebuild works when the necessary outputs/inputs are available;
missing data or unavailable remote access produces ordinary actionable errors.

### Public binary cache

The project publishes prebuilt outputs to a public binary cache,
`https://kyyn.cachix.org`. A workflow builds each `main` revision for
`x86_64-linux`, `aarch64-linux` and `aarch64-darwin` from the published flake
reference and pushes the host package and the standard guest environment. While
the cache holds a revision's outputs, an installation of that revision, and the
first guest build of a KB pinned to it, download them. A failed upload or the
cache's eviction of older entries removes that coverage, not the ability to build.

Nix uses the cache only when the machine's Nix configuration lists it as a
substituter with its public key. Adding that is a host configuration change:
make it explicitly, as the rule above requires, and tell the person what was
added. The guide owns the commands.

The cache is not a prerequisite. A miss builds from the locked sources and never
selects another compiler/library version. Other systems, older revisions the cache
has evicted, a KB's added dependencies and each KB's own guest build locally.
Publishing these binaries is a distribution under [ADR 0022](0022-open-source.md).
The owner chose to publish before that ADR's notice and dependency review, while
Kyyn has no users outside the project. Complete the review, tracked in
[#384](https://github.com/drshade/kyyn-v2/issues/384), before offering Kyyn to
outside users.

```haskell
data SetupReport = SetupReport
  { installed :: [InstalledComponent]
  , outstanding :: [SetupRequirement]
  }

data SetupRequirement
  = MissingComponent ComponentName
  | PermissionRequired Text
  | AuthenticationRequired Text
  | UnsupportedConfiguration Text
```

InstalledComponent records the verified version and resolved location. Readiness
checks the installed tools without changing host configuration. A working guest build is
checked through ordinary build/describe operations. A nonempty outstanding list is not success.
Setup and readiness remain separate operations, not a persisted approval workflow.

Changing a flake or lock is an ordinary reviewed KB source/configuration change.
The host decodes guest messages using the current protocol types. A message that
does not decode produces a precise diagnostic; the author repairs the SDK pin/code
and rebuilds. SDK source revisions are external dependency pins.

### Distribution boundaries

Host-initiated guest builds use captured source/configuration plus locked
dependency inputs only. That capture excludes facts, evidence, credentials, Git
metadata and execution records. Authors running Nix directly in their checkout
get ordinary Nix source inclusion behavior; this is not a restriction on their
flake or a promise to filter every direct Nix invocation. Facts and secrets remain
host-managed runtime inputs. Build outputs and their dependency closures are retained through owned GC
roots while in use (ADR 0002), and may be rebuilt after derived caches are removed.

Tap installation still vendors plugin source under ADR 0015. All adapters in a KB
use the same selected SDK/environment; plugin installation does not secretly create
an independent compiler environment. Nix may provide fixed compiled outputs from
its caches; this is distinct from accepting arbitrary tap executable entry points.
Keep build inputs/notices for distributable dependencies available under ADR 0022.

The development host executable remains `kyyn-v2` to coexist with v1. The user guide
owns installation commands; this ADR defines the distribution contract.
Add a Web UI package when its implementation exists;
its build technology and packaging do not need to be chosen for this change.

## Verification

Verify a fresh install on Linux, macOS and WSL2, including Nix availability, Git,
source-only KB initialization, locked dependency resolution, description, query,
evolution, plugin calls and rendering. Repeat checks/invocations offline, and
rebuild after deleting derived outputs while keeping provisioned build inputs. No separate preparation command is required.
Check missing inputs, unsupported outputs, incompatible descriptions and permission
failures. Test install reruns, cancellation and GC retention/release.

Run actual Windows-to-WSL launch, paths, browser and MCP checks before claiming that
journey. A Linux build alone is insufficient. A Nix build specification does not
prove every dependency works on every platform or that cached binaries exist.
