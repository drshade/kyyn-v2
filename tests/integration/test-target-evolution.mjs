// One real target-only Nix/GHC guest: assertions and a closed recipe
// migrate together; an obsolete flow name is data and is retired without imports.
// The installed CLI/publication proof is a separate journey.
import assert from 'node:assert/strict';
import { execFileSync } from 'node:child_process';
import { Readable } from 'node:stream';
import path from 'node:path';
import { encodeFrame, readFrames } from './lib/framing.mjs';

if (process.argv.length !== 3) throw new Error('Usage: node tests/integration/test-target-evolution.mjs GUEST');
const executable = path.resolve(process.argv[2]);
async function invoke(request) {
  const bytes = execFileSync('bash', ['-c', 'set -o pipefail; cat | "$@" | cat', 'target-evolution', executable],
    { input: encodeFrame(request), timeout: 60000, maxBuffer: 16 * 1024 * 1024 });
  const replies = [];
  for await (const frame of readFrames(Readable.from([bytes]))) replies.push(frame.metadata);
  assert.equal(replies.length, 1);
  return replies[0];
}
const shape = (tag, contents) => contents === undefined ? {tag} : {tag, contents};
const record = fields => shape('StoredRecord', Object.entries(fields));
const text = shape('StoredText'), integer = shape('StoredInteger');
const stored = (shape, value) => ({shape, value});
const snapshot = {
  assertions: [['one','items',['record',[['amount',['scalar','integer',[],'7']]]]],['two','obsolete-data','old']],
  recipes: [
    ['weekly', {definition: {kind: 'closed', lifetime: {tag: 'Ordinary'}, flow: 'Flows.review'}, state: stored(record({count: integer}), {count: '4'})}],
    ['notAFlow', {definition: {kind: 'closed', lifetime: {tag: 'Ordinary'}, flow: 'Flows.oldFlow'}, state: stored(record({}), {})}],
    ['noContract', {definition: {kind: 'open', lifetime: {tag: 'Ordinary'}, instructions: 'Obsolete', stateType: 'Flows.OldState'}, state: stored(record({}), {})}],
    ['obsolete', {definition: {kind: 'closed', lifetime: {tag: 'Ordinary'}, flow: 'Missing.obsolete'}, state: stored(record({}), {})}],
  ].sort(([a],[b]) => a.localeCompare(b)),
};
const description = await invoke({operation: 'describe'});
assert.equal(description.entries.find(e => e.kind === 'evolution').contracts.kind, 'target');
assert(!JSON.stringify(description).includes('.kyyn-before'));
const result = await invoke({operation: 'invoke', context: {tag: 'NoCaller'}, entry: 'Evolution.evolution', argument: {snapshot, explanation: 'Fixture migration'}});
assert.equal(result.tag, 'Succeeded', JSON.stringify(result));
assert.deepEqual(result.value.after.assertions, [['one','items',['record',[['amount',['scalar','integer',[],'7']],['note','migrated']]]]]);
const recipes = new Map(result.value.after.recipes);
assert.equal(recipes.size, 3);
assert.deepEqual(recipes.get('weekly').state.value, {runs: '4', reviewed: true});
const interactive = recipes.get('conversation');
assert.deepEqual(interactive.definition, {kind: 'closed', lifetime: {tag: 'Interactive', value: {children: [], events: []}}, flow: 'Flows.conversation'});
assert.deepEqual(interactive.state.value, {});
const parent = recipes.get('coordinator');
assert.deepEqual(parent.definition.lifetime.value.children, [{recipe: 'conversation', flow: 'Flows.conversation'}]);
assert.deepEqual(result.value.steps.map(s => s.origin), ['authored', 'authored', 'authored', 'authored', 'authored', 'authored', 'target-projection', 'authored', 'authored']);
const moduleClaim = (operation, value) => ({operation, subject: {tag: 'Module', value}});
assert.deepEqual(result.value.steps.map(step => step.declarations), [
  [moduleClaim('Modify','Schema')], [], [], [], [], [], [],
  [moduleClaim('Modify','Flows')], [moduleClaim('Add','Annotations')]
]);
assert.deepEqual(result.value.steps.at(-1).before, result.value.steps.at(-1).after);
assert.deepEqual(result.value.steps[0].before, snapshot);
for (let i = 1; i < result.value.steps.length; i++) assert.deepEqual(result.value.steps[i].before, result.value.steps[i-1].after);
const projection = result.value.steps.find(s => s.origin === 'target-projection');
assert.equal(projection.rationale.explanation, 'Fixture migration');
const verified = await invoke({operation: 'invoke', context: {tag: 'NoCaller'}, entry: '$evolution.project',
  argument: {snapshot: projection.before, explanation: 'Fixture migration'}});
assert.equal(verified.tag, 'Succeeded');
assert.equal(verified.value.steps.length, 1);
assert.deepEqual(verified.value.steps[0].after, projection.after);
assert.deepEqual(verified.value.after.assertions, result.value.after.assertions);
assert.equal(verified.value.after.recipes.length, 1); // creation follows projection in the target edit
const invalid = structuredClone(snapshot);
invalid.assertions[0][2][1][0][0] = 'wrong';
const rejected = await invoke({operation: 'invoke', context: {tag: 'NoCaller'}, entry: 'Evolution.evolution', argument: {snapshot: invalid, explanation: 'Bad input'}});
assert.equal(rejected.tag, 'Rejected');
console.log('Real target-only guest migration and strict input refusal passed.');
