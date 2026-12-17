// Installed schema/attribute/assertion browsing: reachable types, roles/references,
// IDs/titles, Dhall payloads, accepted Git selection and draft source inspection.
// Checks corrupt-fact refusal and rejects --evolution on fact commands.

import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';

assert.equal(process.argv.length, 3, 'Usage: node tests/integration/test-root-browsing.mjs INSTALLED_EXECUTABLE');
const executable = path.resolve(process.argv[2]);
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-browsing-'));
const kb = path.join(temporary, 'kb');
const env = { ...process.env, GIT_CONFIG_COUNT: '2', GIT_CONFIG_KEY_0: 'user.name',
  GIT_CONFIG_VALUE_0: 'Browsing test', GIT_CONFIG_KEY_1: 'user.email', GIT_CONFIG_VALUE_1: 'test@example.invalid' };
function cli(args, expected = 0, json = true) {
  const result = spawnSync(executable, ['--kb', kb, ...(json ? ['--json'] : []), ...args],
    { cwd: temporary, env, encoding: 'utf8', timeout: 600000 });
  assert.equal(result.status, expected, JSON.stringify({ args, ...result }));
  return json ? JSON.parse(result.stdout) : result.stdout;
}
function git(...args) {
  const result = spawnSync('git', ['-C', kb, ...args], { env, encoding: 'utf8' });
  assert.equal(result.status, 0, result.stderr);
  return result.stdout;
}
try {
  cli(['kb', 'init']);
  const initial = cli(['evolution', 'new', 'tasks']).result;
  const target = path.join(initial.path, 'target');
  fs.unlinkSync(path.join(target, 'src/Schema.hs'));
  fs.writeFileSync(path.join(target, 'src/Tasks.hs'), `{-# LANGUAGE DataKinds, DeriveAnyClass, DeriveGeneric, DerivingStrategies, OverloadedStrings #-}
module Tasks where
import GHC.Generics (Generic)
import Data.Text (Text)
import Kyyn.Schema
data Todo = Todo { title :: Maybe Text, parent :: Maybe EntityId } deriving stock Generic deriving anyclass Contract
tasks :: AttributeDecl 'One Todo
tasks = attribute "tasks"
label :: AttributeDecl 'One Text
label = attribute "label"
data Unreachable = Unreachable String
metadata :: SchemaMetadata
metadata = SchemaMetadata [RoleDecl "label" "Task title" Title]
  [FieldRole "Tasks.Todo" "title" "label", AttributeRole "label" "label"]
`);
  for (const name of ['kb.dhall']) {
    const file = path.join(target, name);
    fs.writeFileSync(file, fs.readFileSync(file, 'utf8').replaceAll('Schema', 'Tasks')
      .replace('attributes = [] : List Text', 'attributes = [ "Tasks.tasks", "Tasks.label" ]'));
  }
  const manifest = path.join(target, 'kb.dhall');
  fs.writeFileSync(manifest, '(' + fs.readFileSync(manifest, 'utf8') +
    ') // { projections = [{ name = "named", implementation = "Reports.named" }, {name = "review", implementation = "Reports.review" }] }');
  fs.writeFileSync(path.join(target, 'src/Reports.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Reports where
import Data.Text (Text)
import Kyyn.Root
named :: EntityProjection Text
named = select (with tasks) (require label)
review :: EntityProjection Text
review = select (whereValue label "Review λ") (require label)
`);
  const validatePath = path.join(target, 'src/Validate.hs');
  const validator = fs.readFileSync(validatePath, 'utf8');
  fs.writeFileSync(validatePath, 'this is not valid Haskell');
  const selection = ['--evolution', initial.id];
  const schemas = cli(['root', 'schema', 'list', ...selection]).result;
  assert(schemas.types.includes('Tasks.Todo'));
  assert(!schemas.types.includes('Tasks.Root'));
  assert(!schemas.types.includes('Tasks.Unreachable'));
  assert.equal(schemas.context.evolution, initial.id);
  const schema = cli(['root', 'schema', 'show', 'Tasks.Todo', ...selection]).result;
  assert.match(schema.dhallType, /Optional Text/);
  assert.equal(schema.roles[0].affordance, 'Title');
  assert.equal(cli(['root', 'schema', 'show', 'Tasks.Unreachable', ...selection], 1).diagnostics[0].code, 'schema.type-unknown');
  assert.deepEqual(cli(['root','attribute','list',...selection]).result.attributes.map(a => a.id).sort(), ['label','tasks']);
  const reports = path.join(target,'src/Reports.hs');
  const source = fs.readFileSync(reports,'utf8');
  fs.writeFileSync(reports,'unfinished');
  const partial = cli(['root','attribute','show','tasks',...selection]);
  assert.equal(partial.result.attribute.id,'tasks');
  assert.equal(partial.result.projections,null);
  assert(partial.diagnostics.length);
  fs.writeFileSync(reports,source);
  assert.deepEqual(cli(['root','projection','show','review',...selection]).result.projections[0].description.selection,
    ['equals','label','Review λ']);
  const attribute = cli(['root','attribute','show','tasks',...selection]).result.attribute;
  assert.equal(attribute.binding, 'Tasks.tasks');
  assert.equal(attribute.type, 'Tasks.Todo');
  assert.equal(attribute.cardinality, 'One');
  assert.equal(cli(['root','projection','list',...selection]).result.projections[0].implementation, 'Reports.named');
  const shown = cli(['root','projection','show','named',...selection]).result.projections[0];
  assert.deepEqual(shown.resultContract,cli(['root','attribute','show','label',...selection]).result.attribute.element);
  assert.deepEqual(shown.description,
    {selection: ['present','tasks'], inputs: [['require','label']]});
  assert.equal(cli(['root','projection','show','missing',...selection],1).diagnostics[0].code,'projection.unknown');
  assert.equal(cli(['root','attribute','show','tasks',...selection]).result.projections[0].name, 'named');
  assert.equal(cli(['root','assertion','list','tasks',...selection],1).diagnostics[0].code,'evolution.no-candidate');
  cli(['root', 'assertion', 'show', 'tasks', 'id', ...selection], 1);
  fs.writeFileSync(validatePath, validator);
  fs.writeFileSync(path.join(initial.path, 'change/Evolution.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Evolution where
import Kyyn.Workspace.Evolution
import Kyyn.Schema
import qualified Tasks
import qualified Kyyn.Workspace.Target as After
evolution :: Evolution After.Root
evolution = prepare (pure ()) $ step (Rationale "Track tasks" []) [Add (Module "Tasks"), Add (Module "Reports"), Add (ProjectionBinding "named"), Add (ProjectionBinding "review"), Add (AttributeBinding "Tasks.tasks"), Add (AttributeBinding "Tasks.label"), Modify MetadataBinding, Remove (Module "Schema")] (zoom assertions (do
    let key = entityLiteral
    After.assert (key "some/♥ id") After.tasks (Tasks.Todo (Just "Review λ") Nothing)
    After.assert (key "some/♥ id") After.label "Review λ"
    After.assert (key "untitled") After.tasks (Tasks.Todo Nothing (Just (key "some/♥ id")))))
`);
  cli(['evolution', 'check', initial.id]);
  const coverage = cli(['root','projection','coverage','named',...selection]).result;
  assert.equal(coverage.opaqueInputs,0);
  assert.deepEqual(coverage.entities.map(e => e.status), ['complete','incomplete']);
  assert.deepEqual(coverage.entities[1].missing,[{entity:'untitled',attribute:'label'}]);
  assert.equal(cli(['root','entity','list',...selection]).result.entities.length,2);
  assert.equal(cli(['root','assertion','list','tasks',...selection]).result.assertions.length,2);
  fs.appendFileSync(validatePath,'\n-- changed');
  assert.equal(cli(['root','projection','coverage','named',...selection],1).diagnostics[0].code,'evolution.stale-candidate');
  fs.writeFileSync(validatePath,validator);
  cli(['evolution', 'ready', initial.id]);
  cli(['evolution', 'accept', initial.id]);
  const status = git('status', '--porcelain');
  const facts = cli(['root', 'assertion', 'list', 'tasks']).result;
  assert.deepEqual(facts.assertions.map(a => a.entity), ['some/♥ id', 'untitled']);
  assert.equal(cli(['root','entity','show','untitled']).result.title, null);
  assert.deepEqual(facts.assertions[1].references, ['some/♥ id']);
  assert.equal(facts.assertions[0].roles[0].affordance, 'Title');
  assert.equal(cli(['root','attribute','show','label']).result.roles[0].attribute, 'label');
  assert.equal(facts.context.revision, git('rev-parse', 'HEAD').trim());
  assert.equal(facts.context.evolution, null);
  assert.match(cli(['root', 'entity', 'show', 'some/♥ id'], 0, false), /some\/♥ id — Review λ/);
  assert.deepEqual(cli(['root', 'assertion', 'show', 'tasks', 'some/♥ id']).result.assertions[0].value,
    { title: { tag: 'Some', value: 'Review λ' }, parent: { tag: 'None' } });
  assert.equal(cli(['root', 'assertion', 'show', 'tasks', 'untitled']).result.assertions[0].entity, 'untitled');
  const entity = cli(['root','entity','show','untitled']).result;
  assert.equal(entity.projections[0].coverage.status,'incomplete');
  assert.equal(entity.outgoing[0].target,'some/♥ id');
  assert.deepEqual(entity.outgoing[0].path,[{field:'parent'},'Some']);
  assert.deepEqual(cli(['root','entity','show','some/♥ id']).result.incoming,entity.outgoing);
  const missing = cli(['root','assertion','show','tasks','missing'],1).diagnostics[0];
  assert.equal(missing.code, 'assertion.unknown');
  assert.match(missing.message, /tasks.*missing/);
  cli(['root','assertion','show','tasks',''], 2, false);
  assert.equal(cli(['root','entity','show','missing'],1).diagnostics[0].code, 'entity.unknown');
  assert.equal(cli(['root', 'assertion', 'list', 'missing'], 1).diagnostics[0].code, 'attribute.unknown');
  assert.equal(git('status', '--porcelain'), status, 'Browsing changed tracked/untracked KB files');
  fs.writeFileSync(path.join(kb, 'root/src/Tasks.hs'), 'bad working tree');
  assert(cli(['root', 'schema', 'list']).result.types.includes('Tasks.Todo'), 'Must inspect accepted Git source');
  git('restore', 'root/src/Tasks.hs');
  fs.writeFileSync(path.join(kb, 'root/assertions.jsonl'), 'False');
  git('add', 'root/assertions.jsonl');
  git('commit', '-m', 'Broken facts fixture');
  assert(cli(['root', 'schema', 'list']).result.types.includes('Tasks.Todo'));
  assert.equal(cli(['root', 'attribute', 'show', 'tasks']).result.attribute.id, 'tasks');
  assert.equal(cli(['root', 'assertion', 'list', 'tasks'], 1).outcome, 'Refused');
  console.log('Root browsing: source-only drafts, reachable schema, roles/references, validated facts, exact IDs, selection and refusals passed.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
