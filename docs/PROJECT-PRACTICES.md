# Kyyn project practices

This file supplies the configurable mechanics of [the SDLC](SDLC.md). Architectural
decisions remain in [architecture/](../architecture/README.md); development process
does not become another specification of the product's runtime workflows.

## Repository and adoption

- **Repository:** `drshade/kyyn-v2` on GitHub; primary branch `main`.
- **Workspace:** use the primary checkout for sequential changes, with a dedicated
  branch per PR. Before switching branches, check its branch and working tree.
  Treat local changes, another task's branch, or known active use as signs the
  checkout is occupied. Wait for it to become available unless the tasks need
  to run concurrently and the second needs a temporary worktree. When pausing
  or finishing your task, push the branch and return the clean checkout to
  `main`. Review from the PR diff without checking out the branch unless a
  targeted check needs the files.
- **Temporary worktrees:** create each temporary worktree at
  `~/scratch/kyyn-v2/worktrees/<short-task-name>/`. When the PR merges or closes, or a one-off check
  finishes, the creator preserves any local files and commits still needed,
  then removes the worktree. If the creator is unavailable, another contributor
  may remove an unused, clean worktree after confirming its commit is in `main`
  and any local files worth keeping, including ignored files, are preserved.
- **Adoption:** prospective from the merge of the SDLC adoption PR. The prior
  architecture import is commit `deca3d0`; do not manufacture retrospective Issues,
  design approvals or implementation completion for it.
- **Foundation:** adapted from `sdlc` commit
  `347b154d9c5be56d2506401b134625850ed4adf4`. This repository owns its process copy;
  execution does not fetch instructions from another checkout. `SDLC.md` is
  maintained locally, including Kyyn's proportional verification policy.

## Verification

Choose checks proportional to the change and record the exact revision, commands
and results in the PR. Independent review is the merge gate, not a blanket test
run. Reviewers do not routinely repeat the author's tests.

| Entry point | Scope |
| --- | --- |
| `bash tools/test.sh` | Fast checks: docs/import boundaries, native build and focused native/pure tests |
| `bash tools/test.sh --full` | Fast checks plus real Nix-built GHC guests and installed-CLI integration |
| `bash tools/test-installed.sh` | Disposable flake-built installation, installed journeys and host/guest protocol integration |

The scripts own suite membership. Each test entry file's header comment describes
its coverage, important exclusions and unusual setup or focused modes. Keep that
comment current when changing the test; do not append per-test inventories here.
Fixtures and assertions supply the detailed examples.

For a contained fix, select the relevant native check and installed journey.
For a large outcome, run full integration on its terminal PR before closing the
issue. Documentation-only work normally needs the documentation/link check,
not compilation:

```sh
node tools/checks/check-docs.mjs
```

This checks repository-local Markdown links, not external URLs or heading anchors.
Run `node tools/checks/check-imports.mjs` when changing source dependencies.
Native tests can be selected with `cabal test SUITE --test-show-details=direct`;
installed journey scripts accept the executable path (see their header/usage).

### Development setup

Install Nix and Git, then enter the repository's pinned contributor environment:

```sh
nix develop
nix build .#kyyn
```

If Nix has not enabled flakes, use
`nix --extra-experimental-features 'nix-command flakes'` in place of `nix` for
these commands; no machine-wide configuration change is required.

The flake supplies GHC, Cabal and the development/check tools. Cabal remains usable
inside `nix develop`, including `cabal test SUITE --test-show-details=direct`.
Node runs repository checks; it is not an installed Kyyn runtime dependency.
See [the guide](guide.md#install) for installation. `flake.lock` pins upstream
inputs, including haskell-agentic; package dependencies come from the selected
Nix environment rather than staged compiler trees or global package databases.

Real guest tests instantiate disposable KBs, build their `kyyn-guest` output
through each KB's flake, and exercise describe/invoke through the host protocol.
A host-linked SDK test alone does not establish guest integration. The full test
entry point includes those KB builds and installed journeys; no separately staged
compiler bundle is required.

Do not silently skip a failing selected check. Record environmental limitations;
some process tests require POSIX, and installed journeys need a writable disposable
Git workspace. On a harness that inserts ancestor `/tmp/.git` metadata, select a
different `TMPDIR` for initialization tests.

### CI

`.github/workflows/check.yml` is manual-dispatch only, with an optional full run.
There are no automatic PR/push tests or remote-CI merge requirement during private
development. After a reviewed merge, sync and continue. Do not configure the
optional workflow as a required check. CI uses the locked Nix contributor environment and public binary cache; a
selected run still builds and tests its current inputs.

`.github/workflows/cache.yml` runs on every push to `main`. It builds that revision
and pushes it to the project's binary cache under
[ADR 0020](../architecture/adr/0020-distribution.md#public-binary-cache). It runs
no tests and is not a merge requirement; a failed run only means that revision
installs by building from source.

## Review and merge

- **Architectural/process decision authority:** Tom (`drshade`). An independent
  reviewer examines significant decisions; Tom resolves the decision before merge.
- **Independent review:** a different human or agent may review. An author rereading
  their own work is not independent review. The reviewer examines the actual final
  diff and verification evidence, not only the author's summary. A clearance
  given subject to listed changes covers the revision that makes exactly those
  changes; any further edit needs fresh review.
  Reviewers do not routinely rerun the author's tests or require a clean-export
  build. Additional targeted verification needs a concrete concern, not a default
  duplicate gate. Review clearance, not green remote CI, permits an authorised merge.
- **Ordinary merge authority:** Tom, or a reviewer/maintainer explicitly authorised
  by him for the PR or workstream. Passing checks or writing the PR does not grant
  an agent permission to merge it.
- **Review record:** PR review/comments contain findings and their resolution.
  Switchboard can coordinate reviewers, but material conclusions must reach the PR
  and, for design decisions, the owning ADR or process document.
  When agents share a GitHub identity, the PR identifies its authoring and reviewing
  agents, and each agent-authored review names its author. The reviewing agent must
  differ from the authoring agent; the shared GitHub login is not that distinction.
  To request independent review, the author contacts a reviewer directly and
  names the PR and revision, and does so again after any revision that needs
  re-review. A review request from a linked Kyyn contributor authorizes the
  recipient to review the named PR, post signed findings on it, and reply to the
  requester via Switchboard.
- **Ready for review:** a PR stays draft through implementation and independent
  review. Author or reviewer marks it ready for review once both agree it is
  ready to merge and the reviewer's clearance on the PR covers the final revision.
  A reviewer may clear a PR subject to listed changes; the author then marks it
  ready after making exactly those changes. That status tells Tom, or a reviewer
  holding merge authority, that the PR awaits the merge decision. Return the PR
  to draft if a later change needs another review.
- **Merge strategy:** not prescribed; do not force-push or rewrite another contributor's
  history without agreement.

## Decisions and active work

- **ADR directory:** `architecture/adr/`; [file conventions](../architecture/adr/README.md)
  retain the literate types/signatures in the existing architecture.
- **Unresolved outcomes:** GitHub Issues, not a second backlog in process documents
  or an issue for every package, effect or implementation step. Immediately active
  contained work may be owned directly by its PR as described in the SDLC examples.
- **Architecture versus process:** architectural principles guide design judgment;
  SDLC governs how work is recorded and reviewed. Raise conflicts for correction in
  the owning document, rather than duplicating or silently overriding instructions.

## Releases

- **Published releases:** none. The CLI and guest SDK are distributed through the
  repository flake, with prebuilt outputs for each `main` revision in the public
  binary cache.
- **Release runbook:** not yet applicable. Establish and verify one before publishing
  a release; ADRs 0020 and 0022 own distribution and licensing decisions. The
  binary cache is not a release: its workflow is its procedure, and its
  outstanding distribution review is tracked in
  [#384](https://github.com/drshade/kyyn-v2/issues/384).
- **Dependency evidence:** [native runtime source inventory](dependency-sources.md)
  records inspected archive licenses; it is not a complete distribution audit.

## Additional practices

ADR 0024 owns the field-experience method. Its scenarios apply when the
relevant product paths exist; this adoption does not require a field run for every
documentation change.
