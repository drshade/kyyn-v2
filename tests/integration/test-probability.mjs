// Installed Probability contracts: generated model instance, direct tool payload,
// nested and scalar facts, schema evolution and exact assertion persistence.
// Refuses out-of-range stored/input values; no live model provider.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';

assert.equal(process.argv.length, 3, 'Usage: node tests/integration/test-probability.mjs INSTALLED_EXECUTABLE');
const executable = fs.realpathSync(process.argv[2]);
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-probability-'));
const kb = path.join(temporary, 'kb');
const env = { ...process.env, GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: '/dev/null',
  GIT_AUTHOR_NAME: 'Probability fixture', GIT_AUTHOR_EMAIL: 'fixture@example.invalid',
  GIT_COMMITTER_NAME: 'Probability fixture', GIT_COMMITTER_EMAIL: 'fixture@example.invalid' };
function invoke(command, args, status = 0) {
  const result = spawnSync(command, args, { cwd: temporary, env, encoding: 'utf8', timeout: 600000, maxBuffer: 16 * 1024 * 1024 });
  assert.equal(result.status, status, JSON.stringify({ command, args, ...result }));
  return result.stdout;
}
const cli = (args, status = 0) => JSON.parse(invoke(executable, ['--kb', kb, '--json', ...args], status));
try {
  cli(['kb', 'init']);
  const draft = cli(['evolution', 'new', 'probabilities']).result;
  const target = path.join(draft.path, 'target');
  fs.writeFileSync(path.join(target, 'src/Results.hs'), `{-# LANGUAGE DataKinds, DeriveAnyClass, DeriveGeneric, DerivingStrategies, OverloadedStrings #-}
module Results where
import GHC.Generics (Generic)
import Agentic.Questions (Probability)
import Kyyn.Schema (Contract)
data Result = Result { confidence :: Probability, alternatives :: [Probability] } deriving stock Generic deriving anyclass Contract
`);
  fs.writeFileSync(path.join(target, 'src/RootV2.hs'), `{-# LANGUAGE DataKinds, DeriveAnyClass, DeriveGeneric, DerivingStrategies, OverloadedStrings #-}
module RootV2 where
import GHC.Generics (Generic)
import Kyyn.Schema
import Agentic.Questions (Probability)
import Results (Result)
estimates :: AttributeDecl 'One Result
estimates = attribute "estimates"
probabilities :: AttributeDecl 'One Probability
probabilities = attribute "probabilities"
metadata :: SchemaMetadata
metadata = SchemaMetadata [] []
`);
  fs.writeFileSync(path.join(target, 'src/Tools.hs'), `module Tools where
import qualified Agentic as A
import Agentic.Questions (Probability)
import qualified Data.Text as Text
import Kyyn.Agentic (Flow)
import Kyyn.Connectors (Tool)
import Kyyn.Plugin (FetchError)
import Results (Result)
type Input = Probability
type Output = Probability
echo :: Input -> Tool (Either FetchError Output)
echo = pure . Right
draft :: Flow Text.Text Result
draft = A.draft (A.Instruction (Text.pack "Estimate confidence"))
`);
  for (const name of ['kb.dhall']) {
    const file = path.join(target, name);
    fs.writeFileSync(file, fs.readFileSync(file, 'utf8').replaceAll('Schema', 'RootV2')
      .replace('attributes = [] : List Text', 'attributes = [ "RootV2.estimates", "RootV2.probabilities" ]'));
  }
  const manifest = path.join(target, 'kb.dhall');
  const empty = '[] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text }';
  const original = fs.readFileSync(manifest, 'utf8');
  assert(original.includes(empty));
  fs.writeFileSync(manifest, original.replace(empty,
    '[{ name = "echo", description = "Echo probability", implementation = "Tools.echo", inputType = "Tools.Input", resultType = "Tools.Output" }]'));
  fs.writeFileSync(path.join(draft.path, 'change/Evolution.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Evolution where
import Kyyn.Workspace.Evolution
import Kyyn.Schema
import Results (Result(..))
import qualified Kyyn.Workspace.Target as After
evolution :: Evolution After.Root
evolution = prepare (pure ()) $ step (Rationale "Store confidence" []) [Add (Module "RootV2"), Add (AttributeBinding "RootV2.estimates"), Add (AttributeBinding "RootV2.probabilities"), Modify MetadataBinding, Add (Module "Results"), Add (Module "Tools"), Add (Tool "echo")] (zoom assertions (do
    After.assert (either (error . show) id (entityId "estimate")) After.estimates (Result 0.85 [0, 1])
    After.assert (either (error . show) id (entityId "direct")) After.probabilities 0.85))
`);
  const selection = ['--evolution', draft.id];
  assert.match(cli(['root', 'schema', 'show', 'Results.Result', ...selection]).result.dhallType, /Natural/);
  cli(['root', 'tool', 'show', 'echo', ...selection]);
  assert.match(JSON.stringify(cli(['guest', 'module', 'show', 'Results', ...selection])), /Result/);
  cli(['evolution', 'check', draft.id]);
  cli(['evolution', 'ready', draft.id]);
  cli(['evolution', 'accept', draft.id]);
  cli(['root', 'check']);
  assert.deepEqual(cli(['root', 'assertion', 'show', 'estimates', 'estimate']).result.assertions[0].value,
    { confidence: '8500', alternatives: ['0', '10000'] });
  assert.equal(cli(['root', 'assertion', 'show', 'probabilities', 'direct']).result.assertions[0].value, '8500');
  for (const n of ['0', '8500', '10000']) {
    const response = cli(['root', 'tool', 'execute', 'echo', '--input', n]);
    assert.match(JSON.stringify(response.result), new RegExp(n));
  }
  for (const n of ['10001', '-1', '0.85']) {
    assert(cli(['root', 'tool', 'execute', 'echo', '--input', n], 1).diagnostics.length > 0);
  }
  const factRelative = 'root/assertions.jsonl';
  const facts = path.join(kb, factRelative);
  const stored = fs.readFileSync(facts, 'utf8');
  assert.match(stored, /8500/);
  assert.doesNotMatch(stored, /0\.85/);
  fs.writeFileSync(facts, stored.replace('8500', '10001'));
  invoke('git', ['-C', kb, 'add', factRelative]);
  invoke('git', ['-C', kb, '-c', 'commit.gpgsign=false', 'commit', '-qm', 'Invalid probability fixture']);
  assert(cli(['root', 'check'], 1).diagnostics.length > 0);
  console.log('Probability: generated model/tool contracts, scalar/nested facts, acceptance, basis-point persistence and invalid-range refusals passed.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
