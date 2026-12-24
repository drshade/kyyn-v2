// Installed current-type decoding: a legacy caller is repaired by evolution. A named caller survives a documentation
// edit, while an incompatible result type reports the named example. A malformed
// guest description exercises the installed host reader with a stub guest. No providers.
import { declareSources } from './lib/evolution.mjs';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';

const executable = fs.realpathSync(process.argv[2]);
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-current-examples-'));
const kb = path.join(temporary, 'kb');
const env = { ...process.env, GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: '/dev/null',
  GIT_AUTHOR_NAME: 'Current types fixture', GIT_AUTHOR_EMAIL: 'fixture@example.invalid',
  GIT_COMMITTER_NAME: 'Current types fixture', GIT_COMMITTER_EMAIL: 'fixture@example.invalid' };
function cli(args, expected = 0) {
  const result = spawnSync(executable, ['--kb', kb, '--json', ...args],
    { cwd: temporary, env, encoding: 'utf8', timeout: 600000, maxBuffer: 16 * 1024 * 1024 });
  assert.equal(result.status, expected, JSON.stringify({ args, ...result }));
  return JSON.parse(result.stdout);
}
function accept(draft) {
  cli(['evolution', 'check', draft.id]);
  cli(['evolution', 'ready', draft.id]);
  cli(['evolution', 'accept', draft.id]);
}
try {
  cli(['kb', 'init']);
  const draft = cli(['evolution', 'new', 'saved-example']).result;
  const target = path.join(draft.path, 'target');
  const source = `{-# LANGUAGE DeriveGeneric, DeriveAnyClass, DerivingStrategies #-}
module Reporting where
import GHC.Generics (Generic)
import Kyyn.Schema
import Kyyn.Mandate (Caller, representedPrincipal, principalKey)
import Kyyn.Root (Query)
type Unit = ()
-- | The result before its documentation edit.
data Answer = Answer { count :: Integer } deriving stock Generic deriving anyclass Contract
metadata :: SchemaMetadata
metadata = SchemaMetadata [] []
answer :: Caller -> Unit -> Query Answer
answer caller () = case principalKey <$> representedPrincipal caller of
  Just "alice" -> pure (Answer 7)
  _ -> error "Expected the fixed example caller"
`;
  fs.writeFileSync(path.join(target, 'src/Reporting.hs'), source);
  const manifest = path.join(target, 'kb.dhall');
  const empty = 'queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, inputMetadata : Text, resultType : Text, resultMetadata : Text }';
  const original = fs.readFileSync(manifest, 'utf8');
  assert(original.includes(empty));
  fs.writeFileSync(manifest, original.replace(empty, 'queries = [{ name = "answer", description = "Saved example", implementation = "Reporting.answer", inputType = "Reporting.Unit", inputMetadata = "Reporting.metadata", resultType = "Reporting.Answer", resultMetadata = "Reporting.metadata" }]'));
  const example = path.join(target, 'examples/answer');
  fs.mkdirSync(example, { recursive: true });
  fs.writeFileSync(path.join(example, 'example.dhall'), '{ name = "answer", query = "answer", caller = < Anonymous | Operator | Identified : Text >.Identified "alice", explanation = "Seven items", requirement = < Required | Illustrative >.Required }');
  fs.writeFileSync(path.join(example, 'arguments.dhall'), '{=}');
  fs.writeFileSync(path.join(example, 'expected.dhall'), '{ count = +7 }');
  declareSources(draft, 'Save a reporting example', ['Add (Module "Reporting")', 'Add (Query "answer")', 'Add (Example "answer")']);
  accept(draft);

  // The old caller union fails even in an ungoverned KB. Repair the target
  // under the new SDK without needing to validate the incompatible base.
  const metadata = 'examples/answer/example.dhall';
  const file = path.join(kb,'root',metadata);
  const current = fs.readFileSync(file,'utf8');
  fs.writeFileSync(file, current.replace('Identified : Text >.Identified',
    'Direct : Text | OnBehalfOf : { actor : Text, represented : Text } >.Direct'));
  const legacy = spawnSync('git',['commit','-qam','Old example'],{cwd:kb,env});
  assert.equal(legacy.status,0);
  assert(cli(['root','check'],1).diagnostics.some(d => d.code === 'dhall.type' && d.location.name === 'answer'));
  const repair = cli(['--operator','evolution','new','repair-example']).result;
  fs.writeFileSync(path.join(repair.path,'target',metadata),current);
  declareSources(repair,'Upgrade saved caller',['Modify (Example "answer")']);
  for (const op of ['check','ready','accept']) cli(['--operator','evolution',op,repair.id]);
  cli(['root','check']);
  console.log('Repaired an incompatible saved example on an ungoverned KB.');

  const docs = cli(['evolution', 'new', 'document-answer']).result;
  fs.writeFileSync(path.join(docs.path, 'target/src/Reporting.hs'), source.replace('The result before its documentation edit.', 'The number of captured items.'));
  declareSources(docs, 'Document the result', ['Modify (Module "Reporting")']);
  accept(docs);
  cli(['root', 'check']);
  const incompatible = cli(['evolution', 'new', 'change-answer-type']).result;
  fs.writeFileSync(path.join(incompatible.path, 'target/src/Reporting.hs'), source.replace('count :: Integer', 'count :: Bool').replace('Answer 7', 'Answer True'));
  declareSources(incompatible, 'Change the result type', ['Modify (Module "Reporting")']);
  const rejected = cli(['evolution', 'check', incompatible.id], 1);
  assert.match(JSON.stringify(rejected), /dhall.type/);
  assert(rejected.diagnostics.some(d => d.location?.kind === "example" && d.location.name === "answer"), JSON.stringify(rejected));
  assert.doesNotMatch(JSON.stringify(rejected), /contracts changed|rebuild the example/);
  const mismatch = cli(['evolution', 'new', 'guest-shape-mismatch']).result;
  fs.appendFileSync(path.join(mismatch.path, 'target/src/Reporting.hs'), '\n-- Distinct build for the malformed guest fixture.\n');
  const output = path.join(temporary, 'stub-output');
  fs.mkdirSync(path.join(output, 'bin'), { recursive: true });
  const guest = path.join(output, 'bin/kyyn-guest');
  fs.writeFileSync(guest, `#!${process.execPath}
process.stdin.resume();
process.stdin.on('end', () => {
  const value = JSON.stringify({ entries: true, modules: [] });
  process.stdout.write(Buffer.byteLength(value) + '\\n' + value + '0\\n0\\n');
});
`, { mode: 0o755 });
  const nix = path.join(temporary, 'stub-nix');
  fs.writeFileSync(nix, `#!${process.execPath}
const fs = require('node:fs');
const output = ${JSON.stringify(output)};
const linkIndex = process.argv.indexOf('--out-link');
if (linkIndex < 0) {
  require('node:child_process').execFileSync('nix', process.argv.slice(2), { stdio: 'inherit' });
  process.exit(0);
}
const retention = process.argv[linkIndex + 1];
fs.symlinkSync(output, retention);
process.stdout.write(JSON.stringify([{ drvPath: output + '.drv', outputs: { out: output } }]));
`, { mode: 0o755 });
  const malformed = cli(['--nix', nix, 'evolution', 'check', mismatch.id], 1);
  assert.match(JSON.stringify(malformed), /guest.description/);
  assert.match(JSON.stringify(malformed), /entries/);
  console.log('Saved example survived documentation edit; incompatible result and guest description produced located decode errors.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
