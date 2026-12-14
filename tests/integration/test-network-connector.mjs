// Installed connector registration/login/fetch against a loopback HTTP fixture.
// Exercises local secrets, mixed host calls, bounded overlap at widths 1/4/8
// and failed-fetch publication preservation; no real credentials.

import { declareSources } from './lib/evolution.mjs';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import http from 'node:http';
import { execFile } from 'node:child_process';
import { promisify } from 'node:util';
import { fileURLToPath } from 'node:url';

const execute = promisify(execFile);
const executable = path.resolve(process.argv[2]);
const repository = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../..');
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-network-'));
const kb = path.join(temporary, 'kb');
const home = path.join(temporary, 'home');
fs.mkdirSync(home);
const env = { ...process.env, HOME: home, GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: path.join(home, '.gitconfig') };
const git = async (cwd, ...args) => (await execute('git', args, { cwd, env })).stdout.trim();
const calls = [];
let payload = 'first 雪';
let failFetch = false;
let active = 0, peak = 0;
const server = http.createServer((request, response) => {
  calls.push(request.url);
  if (request.url === '/login') response.end('private-fixture-token');
  else {
    assert.equal(request.headers.authorization, 'private-fixture-token');
    active++;
    peak = Math.max(peak, active);
    setTimeout(() => {
      response.statusCode = failFetch ? 500 : 200;
      response.end(payload);
      active--;
    }, 75);
  }
});
await new Promise(resolve => server.listen(0, '127.0.0.1', resolve));
async function cli(args, expected = 0, selected = kb, overrides = {}) {
  let output;
  try { output = await execute(executable, ['--kb', selected, '--json', ...args], { cwd: temporary, env: { ...env, ...overrides }, timeout: 600000 }); }
  catch (error) { assert.equal(error.code, expected, error.stderr + error.stdout); output = error; }
  if (expected === 0) assert.equal(output.code, undefined, output.stderr);
  assert(!output.stdout.includes('private-fixture-token'));
  assert(!output.stderr.includes('private-fixture-token'));
  return { ...output, value: JSON.parse(output.stdout) };
}
try {
  await git(temporary, 'config', '--global', 'user.name', 'Network fixture');
  await git(temporary, 'config', '--global', 'user.email', 'fixture@example.invalid');
  const source = path.join(temporary, 'source');
  fs.cpSync(path.join(repository, 'tests/integration/fixtures/network-plugin'), source, { recursive: true });
  await git(source, 'init', '-qb', 'main');
  await git(source, 'add', '.');
  await git(source, '-c', 'commit.gpgsign=false', 'commit', '-qm', 'Fixture');
  await cli(['kb', 'init']);
  const draft = (await cli(['evolution', 'new', 'network'])).value.result;
  await cli(['plugin', 'install', '--evolution', draft.id, '--from', source]);
  const schema = (await cli(['plugin', 'connector', 'schema', 'show', 'network-fixture', '--evolution', draft.id])).value.result.schema;
  const configPath = path.join(draft.path, 'target/plugins/config/network-fixture.dhall');
  const localPath = path.join(temporary, 'suffix.txt');
  fs.writeFileSync(localPath, ' local');
  fs.mkdirSync(path.dirname(configPath), { recursive: true });
  fs.writeFileSync(configPath, `([ { name = "test", binding = "test", connector =
    < Network : { endpoint : Text, secretKey : Text, localPath : Text } >.Network
      { endpoint = "http://127.0.0.1:${server.address().port}", secretKey = "test-token", localPath = ${JSON.stringify(localPath)} } } ]) : (${schema})`);
  declareSources(draft, 'Configure the network fixture', ['Add (PluginPackage "network-fixture")', 'Add (PluginConfiguration "network-fixture")']);
  await cli(['evolution', 'check', draft.id]);
  await cli(['evolution', 'ready', draft.id]);
  await cli(['evolution', 'accept', draft.id]);
  assert.deepEqual(calls, [], 'preparation executed network/authentication');
  const head = await git(kb, 'rev-parse', 'HEAD');
  const missing = await cli(['evidence', 'fetch', 'network-fixture', 'test'], 1);
  assert(missing.value.diagnostics.some(d => d.code === 'plugin.fetch-failed'));
  assert.deepEqual(calls, []);
  const loggedIn = await cli(['plugin', 'connector', 'login', 'network-fixture', 'test']);
  assert.match(loggedIn.stderr, /Fixture login instructions/);
  const fetch = (width = 4) => cli(['evidence', 'fetch', 'network-fixture', 'test'], 0, kb,
    { KYYN_FETCH_CONCURRENCY: String(width) });
  let priorItems;
  for (const width of [1, 4, 8]) {
    peak = 0;
    const before = calls.length;
    await fetch(width);
    assert.equal(calls.length - before, 9);
    assert.equal(active, 0, 'fetch returned with requests still active');
    assert.equal(peak, width, `expected width ${width}, observed ${peak}`);
    const items = (await cli(['evidence', 'list', 'network-fixture', 'test'])).value.result.items;
    if (priorItems) assert.deepEqual(items, priorItems, 'width changed published evidence');
    priorItems = items;
  }
  payload = 'second 雪';
  await fetch();
  const latest = (await cli(['evidence', 'list', 'network-fixture', 'test'])).value.result;
  assert.equal(latest.items[0].fingerprint, payload + ' local');
  const selected = (await cli(['evidence', 'show', 'network-fixture', 'test', 'one'])).value.result;
  assert.deepEqual(selected.payload, { tag: 'Available', value: payload + ' local' });
  failFetch = true;
  await cli(['evidence', 'fetch', 'network-fixture', 'test'], 1);
  assert.deepEqual((await cli(['evidence', 'list', 'network-fixture', 'test'])).value.result, latest);
  assert.equal(await git(kb, 'rev-parse', 'HEAD'), head);
  assert.match(await git(kb, 'check-ignore', '.kyyn/secrets/test-token.dhall'), /test-token/);
  console.log('Installed connector: explicit login, bounded concurrent HTTP/file/secret/wait/evidence acquisition and failed-fetch atomicity passed.');
} finally {
  await new Promise(resolve => server.close(resolve));
  fs.rmSync(temporary, { recursive: true, force: true });
}
