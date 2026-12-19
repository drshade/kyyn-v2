// Installed unit contracts: tool input/output, identified unit facts, acceptance
// and assertion persistence. Uses a disposable KB; no provider calls or recipe runs.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';

assert.equal(process.argv.length, 3, 'Usage: node tests/integration/test-unit-contract.mjs INSTALLED_EXECUTABLE');
const executable = fs.realpathSync(process.argv[2]);
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-unit-contract-'));
const kb = path.join(temporary, 'kb');
const env = { ...process.env, GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: '/dev/null',
  GIT_AUTHOR_NAME: 'Unit fixture', GIT_AUTHOR_EMAIL: 'fixture@example.invalid',
  GIT_COMMITTER_NAME: 'Unit fixture', GIT_COMMITTER_EMAIL: 'fixture@example.invalid' };
function cli(args, expected = 0) {
  const result = spawnSync(executable, ['--kb', kb, '--json', ...args],
    { cwd: temporary, env, encoding: 'utf8', timeout: 600000, maxBuffer: 16 * 1024 * 1024 });
  assert.equal(result.status, expected, JSON.stringify({ args, ...result }));
  return JSON.parse(result.stdout);
}
try {
  cli(['kb', 'init']);
  const draft = cli(['evolution', 'new', 'unit values']).result;
  const target = path.join(draft.path, 'target');
  fs.writeFileSync(path.join(target, 'src/RootV2.hs'), `{-# LANGUAGE DataKinds, DeriveAnyClass, DeriveGeneric, DerivingStrategies, OverloadedStrings #-}
module RootV2 where
import GHC.Generics (Generic)
import Kyyn.Schema
markers :: AttributeDecl 'One ()
markers = attribute "markers"
metadata :: SchemaMetadata
metadata = SchemaMetadata [] []
`);
  fs.writeFileSync(path.join(target, 'src/Tools.hs'), `module Tools where
import Kyyn.Connectors (Tool)
import Data.Text (Text, pack)
import Kyyn.Mandate (Caller(..), Acting(..), principalKey)
import Kyyn.Plugin (FetchError)
type Unit = ()
echo :: Caller -> Unit -> Tool (Either FetchError Unit)
echo _ = pure . Right

type Output = Text
speaker :: Caller -> Unit -> Tool (Either FetchError Output)
speaker caller () = pure . Right $ case caller of
  Anonymous -> pack "anonymous"
  Operator -> pack "operator"
  Identified (Direct who) -> principalKey who
  Identified (OnBehalfOf _ _) -> pack "delegated"
`);
  for (const name of ['kb.dhall']) {
    const file = path.join(target, name);
    fs.writeFileSync(file, fs.readFileSync(file, 'utf8').replaceAll('Schema', 'RootV2')
      .replace('attributes = [] : List Text', 'attributes = [ "RootV2.markers" ]'));
  }
  const manifest = path.join(target, 'kb.dhall');
  const empty = '[] : List { name : Text, description : Text, implementation : Text, inputType : Text, resultType : Text }';
  const original = fs.readFileSync(manifest, 'utf8');
  assert(original.includes(empty));
  fs.writeFileSync(manifest, original.replace(empty,
    '[{ name = "echo", description = "Echo unit", implementation = "Tools.echo", inputType = "Tools.Unit", resultType = "Tools.Unit" }, { name = "speaker", description = "Identify caller", implementation = "Tools.speaker", inputType = "Tools.Unit", resultType = "Tools.Output" }]'));
  fs.writeFileSync(path.join(draft.path, 'change/Evolution.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Evolution where
import Kyyn.Workspace.Evolution
import Kyyn.Schema
import qualified Kyyn.Workspace.Target as After
evolution :: Evolution After.Root
evolution = prepare (pure ()) $ step (Rationale "Store a unit marker" []) [Add (Module "RootV2"), Add (AttributeBinding "RootV2.markers"), Modify MetadataBinding, Add (Module "Tools"), Add (Tool "echo"), Add (Tool "speaker")]
  (zoom assertions (After.assert (entityLiteral "ready") After.markers ()))
`);
  const shown = cli(['root', 'tool', 'show', 'echo', '--evolution', draft.id]).result;
  assert.equal(shown.inputType.trim(), '{}');
  assert.equal(shown.resultType.trim(), '{}');
  cli(['evolution', 'check', draft.id]);
  cli(['evolution', 'ready', draft.id]);
  cli(['evolution', 'accept', draft.id]);
  cli(['root', 'check']);
  assert.deepEqual(cli(['root', 'assertion', 'show', 'markers', 'ready']).result.assertions[0].value, {});
  assert.match(fs.readFileSync(path.join(kb, 'root/assertions.jsonl'), 'utf8'), /"record",\[\]/);
  cli(['root', 'tool', 'execute', 'echo', '--input', '{=}']);
  const speaker = ['root', 'tool', 'execute', 'speaker', '--input'];
  for (const [flags, expected] of [[[], 'anonymous'], [['--operator'], 'operator'], [['--as', 'alice'], 'alice'], [['--as', 'bob'], 'bob']]) {
    assert.equal(cli([...flags, ...speaker, '{=}']).result, expected);
  }
  cli(['--as', 'alice', ...speaker, '{ caller = "operator" }'], 1);
  for (const input of ['True', '{ extra = True }', '[] : List Bool']) {
    assert(cli(['root', 'tool', 'execute', 'echo', '--input', input], 1).diagnostics.length > 0);
  }
  console.log('Unit contracts: discovery, tool caller isolation, codecs, assertion acceptance, assertion persistence and invalid-input refusal passed.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
