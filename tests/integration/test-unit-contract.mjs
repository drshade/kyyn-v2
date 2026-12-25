// Installed unit contracts: tool input/output, identified unit facts, acceptance
// and assertion persistence. Also covers governed CLI and MCP discovery, invocation,
// nested blob refusal, source replacement and grant revocation. Uses disposable KBs, no provider calls or recipe runs.
import { withMcp } from './lib/mcp.mjs';
import { declareSources } from './lib/evolution.mjs';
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
import Kyyn.Mandate (Caller(..), principalKey)
import Kyyn.Plugin (FetchError)
type Unit = ()
echo :: Caller -> Unit -> Tool (Either FetchError Unit)
echo _ = pure . Right

type Output = Text
speaker :: Caller -> Unit -> Tool (Either FetchError Output)
speaker caller () = pure . Right $ case caller of
  Anonymous -> pack "anonymous"
  Operator -> pack "operator"
  Identified who -> principalKey who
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
  // Introduce policy and a tool whose result may contain local blob references.
  const source = path.join(kb,'root/src/Tools.hs');
  const current = fs.readFileSync(source,'utf8').replace('import Kyyn.Plugin (FetchError)', 'import Kyyn.Plugin (BlobRef, FetchError)') + `
type Files = [BlobRef]
attachments :: Caller -> Unit -> Tool (Either FetchError Files)
attachments _ () = pure (Right [])
`;
  fs.writeFileSync(source,current);
  const policyFile = path.join(kb,'root/src/Access.hs');
  const policy = `module Access where
import Kyyn.Mandate
policy :: Policy
policy who _ = case principalKey who of
  "alice" -> Just mempty { invokeTools = namedTools ["speaker"] }
  "bob" -> Just mempty { invokeTools = namedTools ["echo"] }
  "author" -> Just fullAccess
  "editor" -> Just fullAccess { structure = (== Tools), invokeTools = none }
  "reader" -> Just mempty { knowledge = DataMandate universal none none }
  _ -> Nothing
`;
  fs.writeFileSync(policyFile,policy);
  const accepted = path.join(kb,'root/kb.dhall');
  fs.writeFileSync(accepted,'('+fs.readFileSync(accepted,'utf8').replace('tools = [',
    'tools = [{ name = "attachments", description = "Files", implementation = "Tools.attachments", inputType = "Tools.Unit", resultType = "Tools.Files" }, ') +
    ') // { mandates = Some "Access.policy" }');
  function commit(cwd = kb) {
    for (const args of [['add','root'],['commit','-qm','Fixture policy']]) {
      const result = spawnSync('git',args,{cwd,env,encoding:'utf8'});
      assert.equal(result.status,0,result.stderr);
    }
  }
  commit();
  const as = who => who ? ['--as',who] : [];
  const tool = (who,args,status=0) => cli([...as(who),'root','tool',...args],status);
  const list = who => tool(who,['list']).result.tools.map(t=>t.name).sort();
  const execute = (who,name,status) => tool(who,['execute',name,'--input','{=}'],status);
  for (const who of [null,'nobody','reader','editor']) assert.deepEqual(list(who),[]);
  assert.deepEqual(list('alice'),['speaker']);
  assert.deepEqual(list('bob'),['echo']);
  assert.deepEqual(list('author'),['echo','speaker']);
  const description = tool('alice',['show','speaker']).result;
  assert.deepEqual(Object.keys(description).sort(),['description','inputType','name','resultType']);
  assert.equal(execute('alice','speaker').result,'alice');
  const echoed = execute('bob','echo');
  assert.deepEqual(echoed.result,{});
  assert.equal(echoed.context.principal,'bob');
  assert(echoed.context.revision);
  const refused = execute('alice','missing',1).diagnostics;
  assert.equal(refused[0].code,'mandate.refused');
  for (const [person,name] of [['bob','speaker'],['alice','echo'],['author','attachments'],['editor','speaker']]) {
    assert.deepEqual(execute(person,name,1).diagnostics,refused);
    assert.deepEqual(tool(person,['show',name],1).diagnostics,refused);
  }
  assert.deepEqual(cli(['--operator','root','tool','execute','attachments','--input','{=}']).result,[]);
  cli(['--as','alice',...speaker,'{ caller = "operator" }'],1);
  cli(['--as','editor','evolution','new','replace-body'],1);
  const required = ['--require-policy'];
  const allow = (...names) => required.concat(names.flatMap(name => ['--allow-tool',name]));
  const session = (dir,who,flags,test) => withMcp(executable,dir,env,['--as',who],test,flags);
  const review = {name:'speaker',revision:echoed.context.revision,input:{}};
  for (const flags of [['--allow-tool','speaker'],allow('speaker','speaker'),allow('*')]) {
    const attempt = spawnSync(executable,['--json','--as','alice','mcp','serve',...flags],
      {cwd:kb,env,encoding:'utf8',input:'',timeout:60000});
    assert.equal(attempt.status,flags.includes('*') ? 2 : 1);
    assert.equal(attempt.stdout,'');
  }
  for (const flags of [[],required]) await session(kb,'alice',flags,async call => {
    await call('tool_list',{},true);
    await call('tool_show',{name:'speaker'},true);
    await call('tool_execute',review,true);
  });
  await session(kb,'author',allow('attachments','missing'),async call => {
    assert.deepEqual((await call('tool_list')).result.tools,[]);
    for (const method of ['tool_show','tool_execute']) {
      const deny = name => call(method,method === 'tool_show' ? {name} : {...review,name},true);
      const unknown = await deny('missing');
      assert.deepEqual(await deny('attachments'),unknown);
      assert.deepEqual(await deny('speaker'),unknown);
    }
  });
  const second = path.join(temporary,'second');
  assert.equal(spawnSync('git',['clone','--local',kb,second],{env}).status,0);
  fs.writeFileSync(path.join(second,'root/src/Access.hs'),
    policy.replace('namedTools ["echo"]','namedTools ["speaker","echo"]'));
  commit(second);
  await session(kb,'alice',allow('speaker','echo'),async call => {
    const listing = await call('tool_list');
    assert.deepEqual(listing.result.tools,[{name:'speaker',description:'Identify caller'}]);
    const shown = await call('tool_show',{name:'speaker'});
    assert.deepEqual(shown.result,description);
    assert.equal(shown.context.revision,review.revision);
    const answer = await call('tool_execute',review);
    assert.deepEqual(answer.result,{value:'alice'});
    for (const {context} of [listing,shown,answer]) {
      assert.equal(context.mode,'principal');
      assert.equal(context.principal,'alice');
      assert.equal(context.governed,true);
      assert.equal(context.policyRequired,true);
      assert.equal(context.evolution,null);
      assert.equal(context.revision,review.revision);
    }
    assert.match(JSON.stringify(await call('tool_execute',{...review,input:'bad'},true)),/Invalid tool input/);
    await call('tool_list',{principal:'author'},true);
    await call('tool_show',{name:'echo'},true);
    await call('tool_execute',{name:'speaker',input:{}},true);
    for (const extra of [{name:'echo'},{principal:'author'},{kb:second},{plugin:'file'},
        {input:{caller:'author'}},{revision:'HEAD'}]) {
      await call('tool_execute',{...review,...extra},true);
    }
    await session(second,'bob',allow('speaker','echo'),async other => {
      const secondList = await other('tool_list');
      assert.deepEqual(secondList.result.tools.map(tool => tool.name).sort(),['echo','speaker']);
      const secondReview = {...review,revision:secondList.context.revision};
      assert.notEqual(secondReview.revision,review.revision);
      await other('tool_execute',review,true);
      await call('tool_execute',secondReview,true);
      assert.deepEqual((await other('tool_execute',secondReview)).result,{value:'bob'});
      const echo = await other('tool_execute',{...secondReview,name:'echo'});
      assert.equal(echo.context.principal,'bob');
      assert.deepEqual(echo.result,{value:{}});
    });
    // A revision is a precondition even if the contract and implementation are unchanged.
    fs.appendFileSync(policyFile,'\n-- Documentation only\n');
    commit();
    await call('tool_execute',review,true);
    const unchanged = await call('tool_show',{name:'speaker'});
    assert.deepEqual(unchanged.result,description);
    const beforeReplacement = {...review,revision:unchanged.context.revision};
    assert.deepEqual((await call('tool_execute',beforeReplacement)).result,{value:'alice'});
    const author = (...args) => cli(['--as','author','evolution',...args]).result;
    const replacement = author('new','replace-body');
    fs.writeFileSync(path.join(replacement.path,'target/src/Tools.hs'),
      current.replace('Identified who -> principalKey who','Identified who -> pack "updated:" <> principalKey who'));
    declareSources(replacement,'Update speaker',['Modify (Module "Tools")']);
    tool('author',['show','speaker','--evolution',replacement.id],1);
    assert.equal(execute('author','speaker').result,'author');
    for (const action of ['check','ready','accept']) author(action,replacement.id);
    assert.equal(execute('author','speaker').result,'updated:author');
    assert.equal(execute('alice','speaker').result,'updated:alice');

    await call('tool_execute',beforeReplacement,true);
    const changed = await call('tool_show',{name:'speaker'});
    const fresh = {...review,revision:changed.context.revision};
    assert.notEqual(fresh.revision,review.revision);
    assert.deepEqual((await call('tool_execute',fresh)).result,{value:'updated:alice'});
    fs.writeFileSync(policyFile,policy.replace('namedTools ["speaker"]','none'));
    commit();
    assert.deepEqual(list('alice'),[]);
    assert.deepEqual(execute('alice','speaker',1).diagnostics,refused);
    const revoked = await call('tool_list');
    assert.deepEqual(revoked.result.tools,[]);
    await call('tool_show',{name:'speaker'},true);
    await call('tool_execute',{...fresh,revision:revoked.context.revision},true);
  });
  console.log('Personal MCP tool limits, two KB bindings, revision checks and revocation passed.');
  console.log('Named tool grants, caller isolation, blob exclusion, self-accepted source replacement and revocation passed.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
