// Disposable committed KB and real locked guest. Direct and delegated reads
// and assertion, source and policy proposals with bounded review. A second KB
// verifies caller-relative queries, self-service skills and live Web refresh. No authentication or external providers.
import { withMcp } from './lib/mcp.mjs';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { once } from 'node:events';
import { spawn, spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const cli = fs.realpathSync(process.argv[2]);
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-mandates-'));
let kb = path.join(temporary,'sales');
fs.mkdirSync(kb);
let root = path.join(kb, 'root');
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
      // Synchronous CLI builds can outlast the server's idle timeout
      // while Node cannot process a pooled socket's close event.
      const headers = {Connection:'close'};
      const response = await fetch(url+route,post ? {
        method:'POST',headers:{...headers,'Content-Type':'application/json'},body:'{}'
      } : {headers});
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
  let manifest = fs.readFileSync(path.join(root,'kb.dhall'),'utf8')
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
  "author" -> Just fullAccess { acceptEvolutions = False }
  "reviewer" -> Just fullAccess { createEvolutions = False, acceptEvolutions = False, manageMandates = False }
  "publisher" -> Just fullAccess { createEvolutions = False }
  "no-query" -> Just fullAccess { structure = (/= Queries) }
  "no-source" -> Just fullAccess { structure = (/= Source) }
  "no-policy" -> Just fullAccess { manageMandates = False }
  "partial" -> Just fullAccess { knowledge = DataMandate (forEntities ((== "a") . entityKey)) universal universal }
  "broken" -> error "private-policy-failure"
  _ -> Nothing
  where own key = let scope = forEntities ((== key) . entityKey) in mempty { knowledge = DataMandate scope scope scope, createEvolutions = True }
policy (OnBehalfOf actor who) _
  | principalKey actor == "assistant" = case principalKey who of
      "manager" -> Just mempty { knowledge = DataMandate (forEntities ((== "b") . entityKey)) none none }
      "bob" -> Nothing
      _ -> Just fullAccess
  | otherwise = Nothing
limited :: Policy
limited _ _ = Nothing
`);
  commit();
  assert.equal(call(['kb','show']).result.manifesto,null);
  const purpose = 'Sales <script>alert(1)</script>\nRoot at forged\r\u001b[31m';
  manifest = '('+manifest+') // { manifesto = '+JSON.stringify(purpose)+' }';
  const op = (args,expected) => call(['--operator','evolution',...args],expected);
  const introduction = op(['new','introduce-kb']).result;
  fs.writeFileSync(path.join(introduction.path,'target','kb.dhall'),manifest);
  fs.writeFileSync(path.join(introduction.path,'change','Evolution.hs'),`module Evolution where
import Kyyn.Workspace.Evolution
import qualified Kyyn.Workspace.Target as Target
evolution :: Evolution Target.Root
evolution = prepare (pure ()) $ step (Rationale "Introduce sales" []) [Add Manifesto] (pure ())
`);
  op(['check',introduction.id]);
  await serve([],async read => {
    assert(!(await read('/')).includes('Sales &lt;script&gt;'));
    const home = await read('/?evolution='+introduction.id);
    assert(home.includes('Draft manifesto') && home.includes('Sales &lt;script&gt;'));
  });
  assert.equal(call(['kb','show']).result.manifesto,null);
  op(['ready',introduction.id]);
  assert.equal(op(['accept',introduction.id]).result.accepted,true);
  assert.match(JSON.stringify(op(['show',introduction.id]).result),/Manifesto/);
  assert.equal(call(['kb','show']).result.manifesto,purpose);
  const human = run(cli,['kb','show']);
  assert.match(human,/\n  Root at forged/);
  assert.doesNotMatch(human,/[\r\u001b]/);
  assert.equal(call([...alice,'mandate','show']).result.dataScope,'universal');
  const queryPath = '/kb/queries/total';
  const definition = binding => '('+manifest+') // { mandates = '+(binding ? 'Some "'+binding+'"' : 'None Text')+' }';
  function policyDraft(action,binding) {
    const draft = op(['new','policy-'+action.toLowerCase()]).result;
    fs.writeFileSync(path.join(draft.path,'target','kb.dhall'),definition(binding));
    fs.writeFileSync(path.join(draft.path,'change','Evolution.hs'),`module Evolution where
import Kyyn.Workspace.Evolution
import qualified Kyyn.Workspace.Target as Target
evolution :: Evolution Target.Root
evolution = prepare (pure ()) $ step (Rationale "Policy" []) [${action} MandateBinding] (pure ())
`);
    return draft.id;
  }
  function changePolicy(action,binding,governed=true) {
    const id = policyDraft(action,binding);
    op(['check',id]);
    op(['ready',id]);
    if (governed) {
      for (const command of ['check','review','accept'])
        assert.equal(call(['--as','approver','evolution',command,id],1).diagnostics[0].code,'mandate.refused');
    }
    assert.equal(op(['accept',id]).result.accepted,true);
    const retained = run('git',['show','HEAD:evolutions/'+id+'/manifest.dhall']);
    assert.match(retained,/proposedBy/);
    assert.match(retained,/acceptedBy/);
    assert.equal(retained.match(/\.Operator/g)?.length,2);
    const shown = op(['show',id]).result;
    assert.match(JSON.stringify(shown),/MandateBinding/);
    assert.deepEqual(shown.proposedBy,{mode:'operator'});
    assert.deepEqual(shown.acceptedBy,{mode:'operator'});
    const output = run(cli,['--operator','evolution','show',id]);
    assert.match(output,/Proposed by local operator/);
    assert.match(output,/Accepted by local operator/);
    return id;
  }
  const webTotal = async read => Number(JSON.parse(await read(queryPath,200,true)).result);
  assert.equal(run(cli,['--operator','--json','mcp','serve'],1),'');
  const total = {name:'total',input:{}};
  const delegation = who => ['--actor','assistant','--on-behalf-of',who];
  const delegated = (who,test) => withMcp(cli,kb,env,[],test,delegation(who));
  const refusedLaunch = (options=[]) =>
    assert.equal(run(cli,['--json',...options,'mcp','serve',...delegation('alice')],1),'');
  refusedLaunch(); // ungoverned

  await withMcp(cli,kb,env,alice,async mcp => {
    const before = await mcp('query_execute',total);
    assert.equal(Number(before.result.value),8);
    await serve(alice,async read => {
      assert.equal(await webTotal(read),8);
      const checkHome = html => {
        assert(html.includes('Sales &lt;script&gt;'));
        assert(!html.includes('<script>alert(1)</script>'));
      };
      checkHome(await read('/'));
      changePolicy('Add','Access.policy',false);
      checkHome(await read('/'));
      const publicKb = call(['kb','show']);
      assert.equal(publicKb.result.manifesto,purpose);
      assert.equal(publicKb.context.governed,true);
      assert(!JSON.stringify(publicKb).includes('private-target'));
      assert.equal(await webTotal(read),5);
    });
    const after = await mcp('query_execute',total);
    assert.equal(Number(after.result.value),5);
    assert.equal(after.context.principal,'alice');
    assert.notEqual(after.context.revision,before.context.revision);
    assert.equal((await mcp('kb_show')).result.manifesto,purpose);
    const [name] = (await mcp('schema_list')).result.types;
    assert.equal((await mcp('schema_show',{name})).result.type,name);
    assert((await mcp('attribute_list')).result.attributes.some(a=>a.id==='items'));
    await mcp('attribute_show',{name:'items'});
    await mcp('projection_list');
    await mcp('projection_show',{name:'inventory'});
    assert.equal((await mcp('query_list')).result.queries[0].name,'total');
    assert.equal((await mcp('query_show',{name:'total'})).result.name,'total');
    for (const bad of [{...total,principal:'manager'},{...total,evolution:'draft'},
        {...total,kb:'..'},{...total,input:false},{name:'total'}])
      await mcp('query_execute',bad,true);
    await mcp('run_tool',{},true);
  });
  await withMcp(cli,kb,env,[],async mcp => {
    assert.equal(Number((await mcp('query_execute',total)).result.value),0);
  });
  await withMcp(cli,kb,env,['--as','broken'],mcp => mcp('kb_show',{},true));
  refusedLaunch(alice);
  refusedLaunch(['--operator']);
  // Assistant has no direct grant. Its pair grant narrows manager, while
  // Alice's own grant narrows the assistant. Bob and unknown lack one side.
  for (const [who,expected] of [['manager',3],['alice',5],['bob',0],['unknown',0]]) {
    await delegated(who,async mcp => {
      const discovery = await mcp('kb_show');
      assert.equal(discovery.result.manifesto,purpose);
      await mcp('query_execute',{...total,actor:'manager'},true);
      await mcp('query_execute',{...total,principal:'manager'},true);
      const answer = await mcp('query_execute',total);
      for (const {context} of [discovery,answer]) {
        assert.equal(context.mode,'delegated');
        assert.equal(context.actor,'assistant');
        assert.equal(context.principal,who);
        assert.equal(context.governed,true);
        assert.equal(context.revision,run('git',['rev-parse','HEAD']).trim());
      }
      assert.equal(Number(answer.result.value),expected);
    });
  }
  console.log('Verified both grants, missing grants and delegated MCP response identities.');
  console.log('Installed a policy by evolution. The running server narrowed immediately.');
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
  for (const command of [['root','recipe','list'],['root','recipe','run','private'],
      ['evidence','list','private','source'],['flow','worker','--once']]) {
    for (const options of [[],alice,['--as','author']])
      assert.equal(call([...options,...command],1).diagnostics[0].code,'mandate.refused');
  }
  call(['--operator','root','recipe','list']);
  const evidence = call(['--operator','evidence','list','private','source'],1);
  assert.notEqual(evidence.diagnostics[0].code,'mandate.refused');
  const bad = call(['--as','broken',...query],1);
  assert.equal(bad.diagnostics[0].code,'mandate.refused');
  assert(!JSON.stringify(bad).includes('private-policy-failure'));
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
  const directory = path.join(kb,'evolutions');
  const existing = fs.readdirSync(directory).sort();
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
  assert.deepEqual(fs.readdirSync(directory).sort(),existing);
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
  const mixed = op(['show',operator]).result;
  assert.deepEqual(mixed.proposedBy,{mode:'principal',principal:'alice'});
  assert.deepEqual(mixed.acceptedBy,{mode:'operator'});
  await serve(alice,async read => { await read('/evolutions/'+operator,403); });
  assert.match(archived(operator),/acceptedBy/);
  assert.match(archived(operator),/\.Operator/);
  console.log('Bounded review, separate grants, stale and changed captures, self and operator acceptance passed.');
  const sourceCommand = (who,args,status=0) => call(['--as',who,'evolution',...args],status);
  for (const who of ['alice','no-source','no-policy','partial','publisher'])
    refused(sourceCommand(who,['new','unauthorised'],1));
  function queryDraft(who) {
    const draft = sourceCommand(who,['new','describe-total']).result;
    fs.writeFileSync(path.join(draft.path,'target','kb.dhall'),
      definition('Access.policy').replace('Sum exact amounts','Sum amounts visible to this caller'));
    fs.writeFileSync(path.join(draft.path,'change','Evolution.hs'),`module Evolution where
import Kyyn.Workspace.Evolution
import qualified Kyyn.Workspace.Target as Target
evolution :: Evolution Target.Root
evolution = prepare (pure ()) $ step (Rationale "private reasoning" []) [Modify (Query "total")] (pure ())
`);
    return draft;
  }
  const rejected = queryDraft('no-query');
  refused(sourceCommand('no-query',['check',rejected.id],1));
  refused(sourceCommand('author',['check',rejected.id],1));
  assert(!fs.existsSync(path.join(cache,'latest',rejected.id)));
  // An operator validating the same capture cannot lend its originator a grant.
  op(['check',rejected.id]);
  op(['ready',rejected.id]);
  refused(accept('publisher',rejected.id,1));
  const draft = queryDraft('author');
  const id = draft.id;
  refused(sourceCommand('author',['ready',id],1));
  const unusual = 'extra\nReview complete.txt';
  fs.writeFileSync(path.join(draft.path,'change',unusual),'private extra input');
  const programPath = path.join(draft.path,'change','Evolution.hs');
  const program = fs.readFileSync(programPath,'utf8');
  fs.writeFileSync(programPath,program.replace('Modify (Query "total")',''));
  assert(sourceCommand('author',['check',id],1).diagnostics.some(d => d.code === 'evolution.scope'));
  fs.writeFileSync(programPath,program.replace('prepare (pure ())','unknownPreparation'));
  refused(sourceCommand('no-source',['check',id],1));
  assert(sourceCommand('author',['check',id],1).diagnostics.some(d => d.code === 'guest.build'));
  fs.writeFileSync(programPath,program);
  sourceCommand('author',['check',id]);
  sourceCommand('author',['ready',id]);
  const inspected = review('reviewer',id).result;
  assert.equal(inspected.originator,'author');
  assert.deepEqual(inspected.workspacePaths.sort(),['change/Evolution.hs','change/'+unusual,'target/kb.dhall']);
  const plain = run(cli,['--as','reviewer','evolution','review',id]);
  assert(plain.includes(JSON.stringify('change/'+unusual)));
  assert(!plain.includes('\nReview complete.txt'));
  assert(!plain.includes('private extra input'));
  for (const omitted of ['source text','change inputs','recipe state','notes']) {
    assert(plain.includes(omitted));
    assert(inspected.omissions.join(' ').includes(omitted));
  }
  assert(!JSON.stringify(inspected).includes('private reasoning'));
  assert.deepEqual(inspected.steps.flatMap(step => step.subjects),
    [{operation:'Modify',subject:{tag:'Query',value:'total'}}]);
  for (const who of ['no-source','partial']) refused(review(who,id,1));
  for (const who of ['author','no-query','no-policy','no-source','partial']) refused(accept(who,id,1));
  const checked = path.join(cache,fs.readFileSync(path.join(cache,'checked',id),'utf8'));
  const rows = path.join(checked,'root','assertions.jsonl');
  const correct = fs.readFileSync(rows,'utf8');
  fs.writeFileSync(rows,correct.replace(row('a','7'),row('a','9')));
  refused(review('reviewer',id,1));
  refused(accept('publisher',id,1));
  fs.writeFileSync(rows,correct);
  assert.equal(accept('publisher',id).result.accepted,true);
  manifest = manifest.replace('Sum exact amounts','Sum amounts visible to this caller');
  assert.match(archived(id),/author/);
  assert.match(archived(id),/publisher/);
  // A governed capture with no originator requires a fresh submission.
  const unsigned = op(['new','unsigned']).result;
  const unsignedPath = path.join(unsigned.path,'manifest.dhall');
  fs.writeFileSync(unsignedPath,'('+fs.readFileSync(unsignedPath,'utf8')+').{before,name,explanation,state,kind}');
  op(['check',unsigned.id]);
  op(['ready',unsigned.id]);
  assert(op(['accept',unsigned.id],1).diagnostics.some(d => d.code === 'mandate.originator'));
  console.log('Source preflight, structural grants, independent review, saved chain and operator provenance passed.');
  await delegated('alice',mcp => serve(alice,async read => {
    assert.equal(Number((await mcp('query_execute',total)).result.value),7);
    assert.equal(await webTotal(read),7);
    const before = run('git',['rev-parse','HEAD']);
    const invalid = policyDraft('Modify','Access.missing');
    op(['check',invalid],1);
    op(['ready',invalid]);
    op(['accept',invalid],1);
    assert.equal(run('git',['rev-parse','HEAD']),before);
    assert.equal(await webTotal(read),7);
    changePolicy('Modify','Access.limited');
    assert.equal(Number((await mcp('query_execute',total)).result.value),0);
    assert.equal(await webTotal(read),0);
    // Simulate an out-of-band broken commit. The old policy cannot build.
    write('kb.dhall',definition('Access.missing'));
    commit();
    refusedLaunch();
    await mcp('kb_show',{},true);
    await mcp('query_execute',total,true);
    await read(queryPath,403,true);
    assert.equal(call([...alice,...query],1).diagnostics[0].code,'mandate.refused');
    changePolicy('Modify','Access.policy');
    assert.equal(await webTotal(read),7);
    assert.equal(Number((await mcp('query_execute',total)).result.value),7);
    const removal = changePolicy('Remove',null);
    await mcp('kb_show',{},true);
    await mcp('query_execute',total,true);
    assert.equal(await webTotal(read),10);
    const page = await read('/evolutions/'+removal);
    assert.match(page,/Proposed by local operator/);
    assert.match(page,/Accepted by local operator/);
    const mixed = await read('/evolutions/'+operator);
    assert.match(mixed,/Proposed by principal [^<]*alice/);
    assert.match(mixed,/Accepted by local operator/);
  }));
  console.log('Invalid target refused, policy replaced, broken base repaired and policy removed on a live server.');
  assert.equal(Number(call([...alice,...query]).result),10);
  console.log('CLI mandate selection, visible queries, entity and projection reads, refusals and policy removal passed.');

  // An independent directory KB uses the same guest toolchain. Everyone
  // can read titles and skills. Only the owner may change their skills.
  const sales = root;
  kb = path.join(temporary,'people');
  root = path.join(kb,'root');
  fs.mkdirSync(kb);
  run('git',['init','-q']);
  fs.cpSync(sales,root,{recursive:true});
  write('kb.dhall','('+manifest.replace('"Main.items", "Links.links"','"People.skills", "People.titles"')
    .replace('"inventory"','"directory"')
    .replace('name = "total"', 'name = "mySkills"')
    .replace(/description = "Sum [^"]+"/, 'description = "My skills"')
    .replace('Queries.total','Queries.mySkills').replace('Queries.Total','Queries.Skills')+') // { mandates = Some "Access.policy" }');
  write('src/People.hs',`{-# LANGUAGE DataKinds #-}
module People where
import Data.Text (Text)
import Kyyn.Schema
skills, titles :: AttributeDecl 'Many Text
skills = attribute "skills"
titles = attribute "titles"
`);
  write('src/Queries.hs',`module Queries where
import Data.Text (Text)
import Kyyn.Mandate (Caller(..), Acting(..), representedPrincipal, principalKey)
import Kyyn.Schema (entityKey)
import Kyyn.Root
type Args = ()
type Skills = [Text]
mySkills :: Caller -> Args -> Query Skills
mySkills Anonymous () = pure ["anonymous"]
mySkills Operator () = pure ["operator"]
mySkills caller () = do
  let service = case caller of
        Identified (OnBehalfOf actor _) -> [principalKey actor]
        _ -> []
  people <- entities skills
  case [key | key <- people, Just (entityKey key) == (principalKey <$> representedPrincipal caller)] of
    [person] -> (service <>) <$> values person skills
    _ -> pure []
inventory :: EntityProjection [Text]
inventory = select (with skills) (collectMany skills)
`);
  write('src/Access.hs',`module Access where
import Kyyn.Mandate
import Kyyn.Root (skills)
import Kyyn.Schema (entityKey)
policy :: Policy
policy (Direct who) _ | principalKey who \`elem\` ["alice","bob"] =
  let own = intersection (forAttribute skills) (forEntities ((== principalKey who) . entityKey))
  in Just mempty { knowledge = DataMandate universal own own, createEvolutions = True, acceptEvolutions = True }
policy (OnBehalfOf service _) _ | principalKey service == "assistant" = Just fullAccess
policy _ _ = Nothing
`);
  write('assertions.jsonl','["alice","skills","SQL"]\n["alice","titles","Engineer"]\n["bob","skills","Design"]\n');
  commit();
  // Same snapshot and visible data, different identities. No user arguments.
  const mine = ['root','query','execute','mySkills'];
  for (const [options,expected] of [[[],['anonymous']],[['--operator'],['operator']],[['--as','unknown'],[]]])
    assert.deepEqual(call([...options,...mine]).result,expected);
  for (const [person,skillName] of [['alice','SQL'],['bob','Design']]) {
    assert.deepEqual(call(['--as',person,...mine]).result,[skillName]);
    await delegated(person,async mcp => {
      const request = {name:'mySkills',input:{}};
      await mcp('query_execute',{...request,caller:'operator'},true);
      assert.deepEqual((await mcp('query_execute',request)).result.value,['assistant',skillName]);
    });
  }
  const skill = (action,entity,value,field='skills') =>
    'RootEdit.Edit_'+field+' ((Edit Text).'+action+' { entity = "'+entity+'", value = "'+value+'" })';
  const update = (...edits) => proposal(edits).replace(/let RootEdit = .*\n/,
    'let RootEdit = < Edit_skills : Edit Text | Edit_titles : Edit Text >\n');
  const learn = skill('Assert','alice','Haskell');
  await serve(alice,async read => {
    assert.deepEqual(JSON.parse(await read('/kb/queries/mySkills',200,true)).result,['SQL']);
    assert(!(await read('/entities/alice')).includes('Haskell'));
    refused(submit(alice,update(learn,skill('Assert','bob','Testing')),1));
    refused(submit(alice,update(skill('Assert','alice','Director','titles')),1));
    refused(submit(alice,update(skill('Withdraw','bob','Design')),1));
    const change = submit(alice,update(learn,skill('Withdraw','alice','SQL')),0).result.id;
    refused(accept('bob',change,1));
    assert.equal(accept('alice',change).result.accepted,true);
    const profile = await read('/entities/alice');
    assert(profile.includes('Haskell') && profile.includes('Engineer') && !profile.includes('SQL'));
    assert((await read('/entities/bob')).includes('Design'));
    assert((await read('/projections/directory')).includes('Haskell'));
  });
  console.log('People KB self-service skills, protected titles and live profiles passed.');
} finally { fs.rmSync(temporary,{recursive:true,force:true}); }
