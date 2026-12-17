// Disposable committed KB and real locked guest. Direct trusted-local reads
// and assertion proposals. No authentication or external providers.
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
links :: AttributeDecl 'One EntityId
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
  "approver" -> Just mempty { knowledge = DataMandate universal universal universal, acceptEvolutions = True }
  "limited" -> Just mempty { knowledge = DataMandate (forEntities ((== "b") . entityKey)) universal universal, acceptEvolutions = True }
  "self" -> Just ((own "a") { acceptEvolutions = True })
  "blind" -> Just mempty { knowledge = DataMandate none universal universal, createEvolutions = True }
  "broken" -> error "private-policy-failure"
  _ -> Nothing
  where own key = let scope = forEntities ((== key) . entityKey) in mempty { knowledge = DataMandate scope scope scope, createEvolutions = True }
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
  const proposal = (...steps) => `let Edit = \\(t : Type) -> < Assert : { entity : Text, value : t } | Withdraw : { entity : Text, value : t } >
    let Item = { amount : Text }
    let RootEdit = < Edit_items : Edit Item | Edit_links : Edit Text | WithdrawOne_links : Text >
    let why = { explanation = "Update", evidence = [] : List { producer : Text, connector : Text, source : Text, externalReferences : List Text } }
    in { steps = [ ${steps.map(edits => '{ rationale = why, edits = [ '+edits.join(', ')+' ] }').join(', ')} ] }`;
  const link = (entity,target) => `RootEdit.Edit_links ((Edit Text).Assert { entity = "${entity}", value = "${target}" })`;
  const item = (action,entity,amount) => `RootEdit.Edit_items ((Edit Item).${action} { entity = "${entity}", value = { amount = "${amount}" } })`;
  const submit = (options,input,status) => call([...options,'evolution','propose','update','--input',input],status);
  const own = [item('Withdraw','a',5),item('Assert','a',7)];
  const other = [item('Withdraw','b',3),item('Assert','b',3)];
  const refusals = [
    submit(alice,proposal([item('Withdraw','a',9)]),1),
    submit(alice,proposal(other),1),
    submit(alice,proposal(own,other),1),
    submit(alice,proposal([...own,...other]),1),
    submit(alice,proposal([item('Assert','b',3)]),1),
    submit(['--as','blind'],proposal([link('b','elsewhere')]),1),
    submit(['--as','manager'],proposal(own),1),
    submit(['--as','approver'],proposal(own),1),
    submit(['--as','unknown'],proposal(own),1)
  ];
  for (const response of refusals) assert.deepEqual(response.diagnostics,[refusals[0].diagnostics[0]]);
  assert.equal(refusals[0].diagnostics[0].code,'mandate.refused');
  for (const options of [[],['--operator']])
    assert.equal(submit(options,proposal(own),1).diagnostics[0].code,'proposal.principal');
  assert.equal(submit(alice,'./private.dhall',1).diagnostics[0].code,'dhall.import');
  assert.equal(submit(alice,'{ steps = [ ',1).diagnostics[0].code,'dhall.parse');
  assert.equal(submit(alice,'{ steps = True }',1).diagnostics[0].code,'dhall.type');
  const directory = path.join(kb,'evolutions');
  assert(!fs.existsSync(directory) || !fs.readdirSync(directory).length);
  const offered = submit(alice,proposal(own,[link('a','new-target')]),0).result;
  assert.equal(offered.state,'Ready');
  const workspace = path.join(directory,offered.id);
  assert.deepEqual(fs.readdirSync(path.join(workspace,'change')),['proposal.dhall']);
  assert.match(fs.readFileSync(path.join(workspace,'manifest.dhall'),'utf8'),/alice/);
  assert.equal(Number(call([...alice,...query]).result),5);
  const review = (who,id,status=0) => call(['--as',who,'evolution','review',id],status);
  const accept = (who,id,status=0) => call(['--as',who,'evolution','accept',id],status);
  const refused = response => assert.deepEqual(response.diagnostics,refusals[0].diagnostics);
  const inspection = review('manager',offered.id).result;
  assert.equal(inspection.originator,'alice');
  assert.equal(inspection.rationaleOmitted,true);
  assert.equal(inspection.base,run('git',['rev-parse','HEAD']).trim());
  assert.equal(inspection.steps.length,2);
  assert.equal(inspection.steps[0].requests.length,2);
  assert.equal(inspection.steps[1].net.withdrawals[0].entity,'a');
  assert(!JSON.stringify(inspection).includes('private-target'));
  assert(!JSON.stringify(inspection).includes('Update'));
  refused(review('bob',offered.id,1));
  for (const who of ['alice','limited','manager','unknown']) refused(accept(who,offered.id,1));
  const captured = path.join(workspace,'change','proposal.dhall');
  const sourceText = fs.readFileSync(captured,'utf8');
  fs.writeFileSync(captured,sourceText+' ');
  refused(review('manager',offered.id,1));
  refused(accept('approver',offered.id,1));
  fs.writeFileSync(captured,sourceText);
  const extra = path.join(workspace,'change','Evolution.hs');
  fs.writeFileSync(extra,'untrusted input');
  refused(accept('approver',offered.id,1));
  fs.unlinkSync(extra);
  const cache = path.join(kb,'.kyyn','candidates');
  const saved = path.join(cache,fs.readFileSync(path.join(cache,'checked',offered.id),'utf8'));
  const material = path.join(saved,'root','assertions.jsonl');
  const original = fs.readFileSync(material,'utf8');
  assert(original.includes(row('a','7')));
  fs.writeFileSync(material,original.replace(row('a','7'),row('a','9')));
  refused(review('manager',offered.id,1));
  refused(accept('approver',offered.id,1));
  fs.writeFileSync(material,original);
  // Even with matching capture and workspace, the named originator must
  // have permission to submit. A read-only manager has no such grant.
  const manifests = [path.join(workspace,'manifest.dhall'),path.join(saved,'capture','manifest.dhall')];
  const originals = manifests.map(file => fs.readFileSync(file,'utf8'));
  manifests.forEach((file,n) => fs.writeFileSync(file,originals[n].replace('alice','manager')));
  assert.equal(review('manager',offered.id).result.originator,'manager');
  refused(accept('approver',offered.id,1));
  manifests.forEach((file,n) => fs.writeFileSync(file,originals[n]));
  const late = path.join(workspace,'notes','late.md');
  fs.mkdirSync(path.dirname(late),{recursive:true});
  fs.writeFileSync(late,'not reviewed');
  refused(accept('approver',offered.id,1));
  assert.equal(run('git',['rev-parse','HEAD']).trim(),inspection.base);
  fs.unlinkSync(late);
  const stale = submit(alice,proposal(own),0).result.id;
  assert.equal(accept('approver',offered.id).result.accepted,true);
  const archived = id => run('git',['show','HEAD:evolutions/'+id+'/manifest.dhall']);
  assert.match(archived(offered.id),/alice/);
  assert.match(archived(offered.id),/approver/);
  assert.equal(Number(call([...alice,...query]).result),7);
  assert.equal(Number(call(['--as','bob',...query]).result),3);
  refused(accept('approver',stale,1));
  const self = submit(['--as','self'],proposal(['RootEdit.WithdrawOne_links "a"']),0).result.id;
  assert.equal(accept('self',self).result.accepted,true);
  const operator = submit(alice,proposal([link('a','b')]),0).result.id;
  assert.equal(call(['--operator','evolution','accept',operator]).result.accepted,true);
  assert.match(archived(operator),/acceptedBy/);
  assert.match(archived(operator),/\.Operator/);
  console.log('Bounded review, separate grants, stale and changed captures, self and operator acceptance passed.');
  write('kb.dhall','('+manifest+') // { mandates = None Text }');
  commit();
  assert.equal(Number(call([...alice,...query]).result),10);
  console.log('CLI mandate selection, visible queries, entity and projection reads, refusals and policy removal passed.');
} finally { fs.rmSync(kb,{recursive:true,force:true}); }
