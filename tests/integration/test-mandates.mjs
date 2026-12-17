// Disposable committed KB and real locked guest. Direct trusted-local reads
// only. No authentication, evolution authoring or external providers.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { once } from 'node:events';
import { spawn, spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const cli = fs.realpathSync(process.argv[2]);
const kb = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-mandates-'));
const root = path.join(kb, 'root');
const env = { ...process.env, GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: '/dev/null',
  GIT_AUTHOR_NAME: 'Fixture', GIT_AUTHOR_EMAIL: 'fixture@example.invalid',
  GIT_COMMITTER_NAME: 'Fixture', GIT_COMMITTER_EMAIL: 'fixture@example.invalid' };
function run(exe, args, expected = 0, cwd = kb) {
  const result = spawnSync(exe, args, { cwd, env, encoding: 'utf8', timeout: 600000 });
  assert.equal(result.status, expected, JSON.stringify({ args, ...result }));
  return result.stdout;
}
const call = (args, expected) => JSON.parse(run(cli, ['--json', ...args], expected));
const commit = () => { run('git', ['add', 'root']); run('git', ['commit','-qm','Snapshot']); };
const write = (p, value) => fs.writeFileSync(path.join(root,p),value);
const query = ['root','query','execute','total'];
async function serve(options, test) {
  const child = spawn(cli,[...options,'web','serve','--port','0'],{cwd:kb,env});
  const exit = once(child,'exit');
  let log = '';
  child.stderr.on('data', x => log += x);
  try {
    const url = await new Promise((resolve,reject) => {
      const timer = setTimeout(() => reject(new Error('Web startup timeout: '+log)),30000);
      child.stdout.on('data', x => {
        log += x;
        const match = log.match(/Serving (http:\/\/127\.0\.0\.1:\d+)\//);
        if (match) { clearTimeout(timer); resolve(match[1]); }
      });
      exit.then(() => { clearTimeout(timer); reject(new Error(log)); });
    });
    async function read(route,status=200,post=false) {
      const response = await fetch(url+route,post ? {
        method:'POST',headers:{'Content-Type':'application/json'},body:'{}'
      } : {});
      const text = await response.text();
      assert.equal(response.status,status,route+' '+text.slice(-500));
      assert.match(response.headers.get('cache-control'),/no-store/);
      assert(!text.includes('private-policy-failure'));
      return text;
    }
    await test(read);
  } finally { child.kill(); await exit; }
}
const alice = ['--as','alice'];
try {
  run('git', ['init','-q']);
  fs.cpSync(fileURLToPath(new URL('./fixtures/ghc-guest', import.meta.url)), root, {recursive:true});
  const nix = (args,cwd) => run('nix',['--extra-experimental-features','nix-command flakes',...args],0,cwd);
  const source = JSON.parse(nix(['flake','archive','--json','--no-update-lock-file'], process.cwd())).path;
  const system = nix(['eval','--raw','--impure','--expr','builtins.currentSystem']);
  write('flake.nix', `{ inputs.kyyn.url = "path:${source}";
    outputs = { self, kyyn }: { packages.${system}.kyyn-guest = kyyn.lib.mkGuest { system = "${system}"; src = ./.; }; }; }`);
  run('git',['add','root']);
  nix(['flake','lock'],root);
  const row = (key,amount) => JSON.stringify([key,'items',['record',[['amount',['scalar','decimal',['100'],amount]]]]]);
  const facts = amount => [row('a',amount),'["a","links",["ref","b"]]',row('b','3'),
    '["b","links",["ref","private-target"]]',''].join('\n');
  write('assertions.jsonl',facts('5'));
  write('src/Links.hs',`{-# LANGUAGE DataKinds #-}
module Links where
import Kyyn.Schema
links :: AttributeDecl 'Many EntityId
links = attribute "links"
`);
  const manifest = fs.readFileSync(path.join(root,'kb.dhall'),'utf8')
    .replace('"Main.items"','"Main.items", "Links.links"');
  write('kb.dhall',manifest);
  write('src/Access.hs',`module Access where
import Kyyn.Mandate
import Kyyn.Schema
policy :: Policy
policy (Direct who) _ = case principalKey who of
  "alice" -> Just (own "a")
  "bob" -> Just (own "b")
  "manager" -> Just mempty { knowledge = DataMandate universal none none }
  "broken" -> error "private-policy-failure"
  _ -> Nothing
  where own key = mempty { knowledge = DataMandate (forEntities ((== key) . entityKey)) none none, createEvolutions = True }
policy _ _ = Nothing
`);
  commit();
  assert.equal(call([...alice,'mandate','show']).result.dataScope,'universal');
  write('kb.dhall','('+manifest+') // { mandates = Some "Access.policy" }');
  commit();
  write('kb.dhall',manifest);
  for (const [options,amount] of [[alice,5],[['--as','bob'],3],[['--as','manager'],8],[[],0],[['--as','unknown'],0],[['--operator'],8]]) {
    const response = call([...options,...query]);
    assert.equal(Number(response.result),amount,JSON.stringify(response));
    assert.equal(response.context.governed,true);
  }
  const decision = call([...alice,'mandate','show']).result;
  assert.equal(decision.createEvolutions,true);
  assert.equal(decision.acceptEvolutions,false);
  assert.equal(call(['mandate','show']).result.dataScope,'empty');
  assert.equal(call([...alice,'root','entity','list']).result.entities.length,1);
  assert.equal(call([...alice,'root','projection','coverage','inventory']).result.entities.length,1);
  call([...alice,'root','assertion','show','items','a']);
  call([...alice,'root','attribute','show','items']);
  call([...alice,'root','schema','list']);
  for (const args of [['root','entity','show','b'],['root','assertion','show','items','b'],
    ['root','show'],['evolution','list'],['guest','module','list','--evolution','draft'],
    [...query,'--evolution','draft'],['secret','list'],['web','serve','--port','0','--evolution','draft']]) {
    assert.equal(call([...alice,...args],1).diagnostics[0].code,'mandate.refused');
  }
  assert.equal(call(['--operator','web','serve'],1).diagnostics[0].code,'mandate.refused');
  const bad = call(['--as','broken',...query],1);
  assert.equal(bad.diagnostics[0].code,'mandate.refused');
  assert(!JSON.stringify(bad).includes('private-policy-failure'));
  const queryPath = '/kb/queries/total';
  for (const [options,amount,count] of [[alice,5,1],[['--as','bob'],3,1],[['--as','manager'],8,2],[[],0,0]]) {
    await serve(options,async read => {
      const reply = JSON.parse(await read(queryPath+'?as=manager&operator=true',200,true));
      assert.equal(Number(reply.result),amount);
      assert.equal(reply.context.principal,options[1] ?? null);
      const html = await read('/queries/total?input=%7B%3D%7D');
      assert.match(html,/<h2>Result<\/h2>/);
      assert(!html.includes('module Queries'));
      const projection = await read('/projections/inventory');
      assert(projection.includes('Projected records ('+count+')'));
      const graph = await read('/entities/a/graph');
      assert.equal(graph.includes('private-target'),options[1] === 'manager' || options[1] === 'bob');
      if (options !== alice) return;
      await read(queryPath+'?evolution=draft',403,true);
      const home = await read('/');
      assert(home.includes('Visible to principal alice'));
      assert(!home.includes('href="/runs"'));
      assert(!(await read('/entities?as=manager')).includes('href="/entities/b"'));
      assert(!(await read('/entities/a')).includes('retained history'));
      assert((await read('/entities/b')).includes('no current assertions'));
      assert(!(await read('/attributes/links')).includes('private-target'));
      assert(!(await read('/records/links/a')).includes('private-target'));
      for (const route of ['/entities/a/history','/records/items/a/history','/records/items/b',
          '/entities?evolution=draft','/evolutions/draft','/tools/secret','/kb/views/private/',
          '/kb/kyyn.js','/runs','/flows','/outputs/private','/recipes/private','/plugins/private']) {
        await read(route,403);
      }
      write('kb.dhall','('+manifest+') // { mandates = Some "Access.policy" }');
      write('assertions.jsonl',facts('7'));
      commit();
      const refreshed = JSON.parse(await read(queryPath,200,true));
      assert.equal(Number(refreshed.result),7);
      assert.notEqual(refreshed.context.revision,reply.context.revision);
      write('kb.dhall','('+manifest+') // { mandates = True }');
      commit();
      await read('/entities',403);
      await read(queryPath,403,true);
      write('kb.dhall','('+manifest+') // { mandates = Some "Access.policy" }');
      write('assertions.jsonl',facts('5'));
      commit();
    });
  }
  await serve(['--as','broken'],async read => {
    await read('/entities',403);
    await read(queryPath,403,true);
  });
  console.log('Web principal binding, filtered graphs, projections, queries, refusals and accepted refresh passed.');
  write('kb.dhall','('+manifest+') // { mandates = None Text }');
  commit();
  assert.equal(Number(call([...alice,...query]).result),8);
  console.log('CLI mandate selection, visible queries, entity and projection reads, refusals and policy removal passed.');
} finally { fs.rmSync(kb,{recursive:true,force:true}); }
