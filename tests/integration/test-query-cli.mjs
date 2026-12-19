// Installed query discovery/execution over accepted code, typed and unit arguments,
// and over a draft's checked candidate with warnings for work an accepted read omits.
// Disposable KB; no live providers or output writes.
import { declareSources } from './lib/evolution.mjs';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';

const executable = fs.realpathSync(process.argv[2]);
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-query-cli-'));
const kb = path.join(temporary, 'kb');
const env = { ...process.env, GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: '/dev/null',
  GIT_AUTHOR_NAME: 'Query fixture', GIT_AUTHOR_EMAIL: 'fixture@example.invalid',
  GIT_COMMITTER_NAME: 'Query fixture', GIT_COMMITTER_EMAIL: 'fixture@example.invalid' };
function human(args, expected) {
  const result = spawnSync(executable, ['--kb', kb, ...args], { cwd: temporary, env, encoding: 'utf8', timeout: 600000 });
  assert.equal(result.status, expected, JSON.stringify({ args, ...result }));
  return result;
}
function cli(args, expected = 0, json = true) {
  const result = spawnSync(executable, ['--kb', kb, ...(json ? ['--json'] : []), ...args],
    { cwd: temporary, env, encoding: 'utf8', timeout: 600000 });
  assert.equal(result.status, expected, JSON.stringify({ args, ...result }));
  return json ? JSON.parse(result.stdout) : result.stdout;
}
try {
  cli(['kb', 'init']);
  assert.deepEqual(cli(['root', 'query', 'list']).result.queries, []);
  const draft = cli(['evolution', 'new', 'reporting']).result;
  const target = path.join(draft.path, 'target');
  fs.writeFileSync(path.join(target, 'src/Reporting.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Reporting where
import Kyyn.Schema
import Data.Text (Text)
import Kyyn.Mandate (Caller)
import Kyyn.Root (Query)
type Unit = ()
type Input = Text
type Output = Text
metadata :: SchemaMetadata
metadata = SchemaMetadata [] []
hello :: Caller -> Unit -> Query Output
hello _ () = pure "Hello from the KB"
echo :: Caller -> Input -> Query Output
echo _ = pure
`);
  const manifest = path.join(target, 'kb.dhall');
  const original = fs.readFileSync(manifest, 'utf8');
  const empty = 'queries = [] : List { name : Text, description : Text, implementation : Text, inputType : Text, inputMetadata : Text, resultType : Text, resultMetadata : Text }';
  assert(original.includes(empty));
  const declaration = (name, input) => `{ name = "${name}", description = "${name} query", implementation = "Reporting.${name}", inputType = "Reporting.${input}", inputMetadata = "Reporting.metadata", resultType = "Reporting.Output", resultMetadata = "Reporting.metadata" }`;
  fs.writeFileSync(manifest, original.replace(empty, `queries = [${declaration('hello', 'Unit')}, ${declaration('echo', 'Input')}]`));
  assert.deepEqual(cli(['root', 'query', 'list']).result.queries, []);
  declareSources(draft, 'Invalid path', ['Add (Page "../page")']);
  const badPath = cli(['evolution', 'check', draft.id], 1);
  const location = badPath.diagnostics.find(d => d.code === 'evolution.declarations')?.location;
  assert.match(location?.path ?? '', /(^|\/)Evolution\.hs$/, JSON.stringify(badPath));
  assert.equal(location.line, fs.readFileSync(path.join(draft.path, 'change/Evolution.hs'), 'utf8')
    .split('\n').findIndex(line => line.startsWith('evolution =')) + 1);

  // The target compiles, but its second query has no rationale yet.
  declareSources(draft, 'Register hello', ['Add (Query "unused")', 'Add (Query "hello")', 'Add (Module "Reporting")']);
  const rejected = cli(['evolution', 'check', draft.id], 1);
  assert.equal(rejected.result.candidateSaved, true);
  assert(rejected.diagnostics.some(d => d.code === 'evolution.scope' && d.message.includes('unclaimed Add (Query "echo")')));
  const review = cli(['evolution', 'show', draft.id]).result.report;
  const query = value => ({ operation: 'Add', subject: { tag: 'Query', value } });
  assert.deepEqual(review.unclaimedChanges, [{ ...query('echo'), paths: ['kb.dhall'] }]);
  assert.deepEqual(review.steps.flatMap(step => step.unmatchedClaims), [query('unused')]);
  const shown = human(['evolution', 'show', draft.id], 0).stdout;
  assert.match(shown, /Unmatched declaration: Add \(Query "unused"\)/);
  assert.match(shown, /Unclaimed changes[\s\S]*Add \(Query "echo"\)/);
  cli(['evolution', 'ready', draft.id]);
  assert(cli(['evolution', 'accept', draft.id], 1).diagnostics.some(d => d.code === 'evolution.scope'));
  assert.deepEqual(cli(['root', 'query', 'list']).result.queries, []);
  cli(['evolution', 'draft', draft.id]);
  declareSources(draft, 'Register reporting queries', ['Add (Query "hello")', 'Add (Query "echo")', 'Add (Module "Reporting")']);
  const checked = cli(['evolution', 'check', draft.id]).result.report;
  assert.deepEqual(checked.unclaimedChanges, []);
  assert.deepEqual(checked.steps.flatMap(step => step.sourceEffects).filter(e => e.subject.tag === 'Query'),
    ['hello', 'echo'].map(name => ({ ...query(name), paths: ['kb.dhall'] })));
  cli(['evolution', 'ready', draft.id]);
  // Change only a declaration. Acceptance must use the exact checked inputs.
  const entry = path.join(draft.path, 'change/Evolution.hs');
  const authored = fs.readFileSync(entry, 'utf8');
  fs.writeFileSync(entry, authored.replace('Add (Query "echo")', 'Modify (Query "echo")'));
  const stale = cli(['evolution', 'accept', draft.id], 1);
  assert(stale.diagnostics.some(d => d.code === 'acceptance.workspace-changed'));
  assert.deepEqual(cli(['root', 'query', 'list']).result.queries, []);
  fs.writeFileSync(entry, authored);
  cli(['evolution', 'accept', draft.id]);
  assert.deepEqual(cli(['root', 'query', 'list']).result.queries.map(q => q.name), ['hello', 'echo']);
  assert.equal(cli(['root', 'query', 'show', 'hello']).result.inputType.trim(), '{}');
  assert.equal(cli(['root', 'query', 'show', 'echo']).result.inputType.trim(), 'Text');
  assert.equal(cli(['root', 'query', 'execute', 'hello']).result, 'Hello from the KB');
  assert.equal(cli(['root', 'query', 'execute', 'echo', '--input', '"Snow 雪"']).result, 'Snow 雪');
  assert.match(cli(['root', 'query', 'execute', 'hello'], 0, false), /"Hello from the KB"/);
  assert.equal(cli(['root', 'query', 'execute', 'echo'], 1).diagnostics[0].code, 'query.arguments');
  assert.equal(cli(['root', 'query', 'execute', 'echo', '--input', 'True'], 1).diagnostics[0].code, 'dhall.type');
  assert.equal(cli(['root', 'query', 'show', 'missing'], 1).diagnostics[0].code, 'query.unknown');
  // JSON names what was read even when the result is a scalar.
  const accepted = cli(['root', 'query', 'execute', 'hello']);
  assert.match(accepted.context.revision, /^[0-9a-f]{40}$/);
  assert.equal(accepted.context.evolution, null);
  assert.deepEqual(accepted.diagnostics, []);

  // An edited query is observable before acceptance, and an accepted read says what it omitted.
  const edit = cli(['evolution', 'new', 'greeting']).result;
  const source = path.join(edit.path, 'target/src/Reporting.hs');
  const rewrite = (from, to) => fs.writeFileSync(source, fs.readFileSync(source, 'utf8').replace(from, to));
  rewrite('Hello from the KB', 'Hello from the draft');
  const omitted = cli(['root', 'query', 'execute', 'hello']);
  assert.equal(omitted.result, 'Hello from the KB');
  assert.deepEqual(omitted.diagnostics.map(d => [d.severity, d.code]), [['Warning', 'root.open-evolutions']]);
  assert(omitted.diagnostics[0].message.includes(edit.id) && omitted.diagnostics[0].message.includes(accepted.context.revision));
  assert.equal(cli(['root', 'query', 'execute', 'hello', '--evolution', edit.id], 1).diagnostics[0].code, 'evolution.no-candidate');

  // A refusal after the root is selected keeps its context and the hint towards the draft.
  rewrite('echo _ = pure', 'echo _ = pure\ndraftOnly :: Caller -> Unit -> Query Output\ndraftOnly _ () = pure "Only in the draft"');
  const draftManifest = path.join(edit.path, 'target/kb.dhall');
  fs.writeFileSync(draftManifest, fs.readFileSync(draftManifest, 'utf8').replace(declaration('echo', 'Input'), `${declaration('echo', 'Input')}, ${declaration('draftOnly', 'Unit')}`));
  const unknown = cli(['root', 'query', 'execute', 'draftOnly'], 1);
  assert.deepEqual(unknown.diagnostics.map(d => [d.severity, d.code]), [['Warning', 'root.open-evolutions'], ['Error', 'query.unknown']]);
  assert(unknown.diagnostics[0].message.includes(edit.id) && unknown.diagnostics[0].message.includes('--evolution'));
  assert.deepEqual(unknown.context, { revision: accepted.context.revision, evolution: null });
  const unknownText = human(['root', 'query', 'show', 'draftOnly'], 1);
  assert(unknownText.stdout.includes(`Root at ${accepted.context.revision}`));
  assert(unknownText.stderr.includes('query.unknown') && unknownText.stderr.includes(edit.id) && unknownText.stderr.includes('--evolution'));
  declareSources(edit, 'Add a draft greeting', ['Add (Query "draftOnly")', 'Modify (Module "Reporting")']);
  cli(['evolution', 'check', edit.id]);
  const preview = cli(['root', 'query', 'execute', 'hello', '--evolution', edit.id]);
  assert.equal(preview.result, 'Hello from the draft');
  assert.deepEqual(preview.context, { revision: accepted.context.revision, evolution: edit.id });
  assert.deepEqual(preview.diagnostics, []);
  assert.match(cli(['root', 'query', 'execute', 'hello', '--evolution', edit.id], 0, false), new RegExp(`Evolution ${edit.id} target`));
  assert.deepEqual(cli(['root', 'query', 'list', '--evolution', edit.id]).result.queries.map(q => q.name), ['hello', 'echo', 'draftOnly']);
  assert.equal(cli(['root', 'query', 'execute', 'draftOnly', '--evolution', edit.id]).result, 'Only in the draft');
  assert.equal(cli(['root', 'query', 'show', 'echo', '--evolution', edit.id]).context.evolution, edit.id);
  assert.equal(cli(['root', 'query', 'execute', 'hello']).result, 'Hello from the KB');
  fs.mkdirSync(path.join(edit.path, 'target/views'), { recursive: true });
  fs.writeFileSync(path.join(edit.path, 'target/views/page.html'), '<p>live page</p>');
  assert.equal(cli(['root', 'query', 'execute', 'hello', '--evolution', edit.id]).result, 'Hello from the draft');
  fs.rmSync(path.join(edit.path, 'target/views'), { recursive: true });

  // A candidate older than the workspace is refused, not answered from.
  rewrite('Hello from the draft', 'Hello again');
  const outdated = cli(['root', 'query', 'execute', 'hello', '--evolution', edit.id], 1);
  assert.equal(outdated.diagnostics[0].code, 'evolution.stale-candidate');
  assert(outdated.diagnostics[0].message.includes(`evolution check ${edit.id}`));

  // Uncommitted edits to the accepted root are not read either.
  const current = path.join(kb, 'root/src/Reporting.hs');
  const committed = fs.readFileSync(current, 'utf8');
  fs.writeFileSync(current, committed.replace('Hello from the KB', 'Hello from the checkout'));
  const local = cli(['root', 'query', 'execute', 'hello']);
  assert.equal(local.result, 'Hello from the KB');
  assert.deepEqual(local.diagnostics.map(d => d.code), ['root.uncommitted-changes', 'root.open-evolutions']);
  assert(local.diagnostics[0].message.includes('root/src/Reporting.hs'));
  fs.writeFileSync(current, committed);

  // A path scan that fails operationally keeps the result, the exit status and the other warning.
  const unreadable = Buffer.concat([Buffer.from(path.join(kb, 'root') + path.sep), Buffer.from([0x66, 0xff, 0x6f])]);
  fs.writeFileSync(unreadable, 'untracked, not UTF-8');
  const scanned = cli(['root', 'query', 'execute', 'hello']);
  assert.equal(scanned.result, 'Hello from the KB');
  assert.deepEqual(scanned.diagnostics.map(d => [d.severity, d.code]),
    [['Warning', 'root.uncommitted-changes-unknown'], ['Warning', 'root.open-evolutions']]);
  fs.rmSync(unreadable);

  cli(['evolution', 'check', edit.id]);
  cli(['evolution', 'ready', edit.id]);
  cli(['evolution', 'accept', edit.id]);
  const later = cli(['root', 'query', 'execute', 'hello']);
  assert.equal(later.result, 'Hello again');
  assert.deepEqual(later.diagnostics, []);
  assert.equal(cli(['root', 'query', 'execute', 'hello', '--evolution', edit.id], 1).diagnostics[0].code, 'query.accepted-evolution');
  console.log('Installed query discovery, accepted revision, unit/typed arguments, Dhall/JSON execution, draft execution and unread-work warnings passed.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
