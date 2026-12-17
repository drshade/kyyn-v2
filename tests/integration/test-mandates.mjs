// Disposable committed KB and real locked guest. Direct trusted-local reads
// only. No authentication, evolution authoring or external providers.
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';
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
  write('assertions.jsonl',row('a','5')+'\n'+row('b','3')+'\n');
  const manifest = fs.readFileSync(path.join(root,'kb.dhall'),'utf8');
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
    [...query,'--evolution','draft'],['secret','list'],['web','serve','--port','0']]) {
    assert.equal(call([...alice,...args],1).diagnostics[0].code,'mandate.refused');
  }
  assert.equal(call(['--operator','web','serve'],1).diagnostics[0].code,'mandate.refused');
  const bad = call(['--as','broken',...query],1);
  assert.equal(bad.diagnostics[0].code,'mandate.refused');
  assert(!JSON.stringify(bad).includes('private-policy-failure'));
  write('kb.dhall','('+manifest+') // { mandates = None Text }');
  commit();
  assert.equal(Number(call([...alice,...query]).result),8);
  console.log('CLI mandate selection, visible queries, entity and projection reads, refusals and policy removal passed.');
} finally { fs.rmSync(kb,{recursive:true,force:true}); }
