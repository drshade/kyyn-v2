#!/usr/bin/env bash
# Flake-built CLI in a disposable GC root. Real Git/Dhall/locked guest journeys;
# no live credentials or changes to the user installation.
set -euo pipefail
cd "$(dirname "$0")/.."

journey_stage=$(mktemp -d /tmp/kyyn-installed-stage.XXXXXXXX)
trap 'rm -rf -- "$journey_stage"' EXIT
nix --extra-experimental-features 'nix-command flakes' build .#kyyn --no-update-lock-file --out-link "$journey_stage/install"
node tests/integration/test-native-guest.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-stored-evolution.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-guide.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-secrets.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-compiler-diagnostics.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-judgement.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-discovery-scope.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-guest-api.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-closed-recipes.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-recipe-state.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-recipe-state-run.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-recipe-run.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-live-query.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-interactive-flow.mjs "$journey_stage/install/bin/kyyn-v2"
run_view_system=$(nix eval --impure --raw --expr builtins.currentSystem)
nix build ".#checks.$run_view_system.guest-recipe" --no-update-lock-file --out-link "$journey_stage/run-guest"
node tests/integration/test-flow-observation.mjs "$journey_stage/run-guest/bin/kyyn-guest" "$journey_stage/recordings"
node tests/integration/test-run-web.mjs "$journey_stage/install/bin/kyyn-v2" "$journey_stage/recordings"
node tests/integration/test-assertion-proposal.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-root-browsing.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-authored-api.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-plugin-install.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-plugin-onboarding.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-event-connectors.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-event-waits.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-plugin-guides.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-plugin-taps.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-plugin-evolution.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-connector-fetch.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-connector-fetch.mjs "$journey_stage/install/bin/kyyn-v2" --report-smoke
node tests/integration/test-network-connector.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-blob-connector.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-graph-install.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-graph-transcript.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-salesforce-install.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-github-install.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-initialization.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-model-tool.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-probability.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-unit-contract.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-web.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-evidence-web.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-configuration-web.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-current-examples.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-query-cli.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-mandates.mjs "$journey_stage/install/bin/kyyn-v2"
node tests/integration/test-output-cli.mjs "$journey_stage/install/bin/kyyn-v2"
KYYN_TEST_ROOT="$PWD" KYYN_TEST_CLI="$journey_stage/install/bin/kyyn-v2" \
  cabal test installed-journey --test-show-details=direct
