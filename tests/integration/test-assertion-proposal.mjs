// Captured Dhall assertion proposal through repeated checks, review and acceptance.
// Checks stale/malformed input preservation, citations, recipes and archive;
// no model invocation.

import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';

if (process.argv.length !== 3) throw new Error('Usage: node tests/integration/test-assertion-proposal.mjs INSTALLED_EXECUTABLE');
const executable = path.resolve(process.argv[2]);
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-proposal-'));
const kb = path.join(temporary, 'kb');
const env = { ...process.env, GIT_CONFIG_COUNT: '2', GIT_CONFIG_KEY_0: 'user.name',
  GIT_CONFIG_VALUE_0: 'Proposal test', GIT_CONFIG_KEY_1: 'user.email', GIT_CONFIG_VALUE_1: 'proposal@example.invalid' };
function cli(args, expected = 0) {
  console.error(`Proposal journey: ${args.join(" ")}`);
  const result = spawnSync(executable, ['--kb', kb, '--json', ...args],
    { cwd: temporary, env, encoding: 'utf8', timeout: 600000, maxBuffer: 16 * 1024 * 1024 });
  assert.equal(result.status, expected, JSON.stringify(result));
  return JSON.parse(result.stdout);
}
function accept(id) { cli(['evolution', 'ready', id]); return cli(['evolution', 'accept', id]); }
try {
  cli(['kb', 'init']);
  const initial = cli(['evolution', 'new', 'schema']).result;
  const target = path.join(initial.path, 'target');
  fs.unlinkSync(path.join(target, 'src/Schema.hs'));
  fs.writeFileSync(path.join(target, 'src/RootV2.hs'), `{-# LANGUAGE DeriveAnyClass, DeriveGeneric, DerivingStrategies, OverloadedStrings #-}
{-# LANGUAGE DataKinds #-}
module RootV2 where
import GHC.Generics (Generic)
import Data.Text (Text)
import Kyyn.Schema
data Todo = Todo { title :: Text } deriving stock Generic deriving anyclass Contract
todos :: AttributeDecl 'One Todo
todos = attribute "todos"

metadata :: SchemaMetadata
metadata = SchemaMetadata [] []
`);
  for (const name of ['kb.dhall']) {
    const file = path.join(target, name);
    fs.writeFileSync(file, fs.readFileSync(file, 'utf8').replaceAll('Schema', 'RootV2')
      .replace('attributes = [] : List Text', 'attributes = [ "RootV2.todos" ]'));
  }
  fs.writeFileSync(path.join(target, 'src/Tasks.hs'), `module Tasks where
import Kyyn.Agentic (Flow)
import Kyyn.Recipe
import Kyyn.Workspace.AssertionEdits (RootEdit)
import qualified Agentic as A
import qualified KyynQueryBindings as QRoot
sync :: Flow (RecipeInput QRoot.Root () ()) (RecipeProposal RootEdit ())
sync = A.act (\\_ -> error "Manual frozen proposal must not execute the flow")
`);
  fs.writeFileSync(path.join(initial.path, 'change/Evolution.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Evolution where
import Kyyn.Workspace.Evolution
import Kyyn.Schema
import qualified Kyyn.Workspace.Target.RecipeFlows.Tasks as Tasks
import qualified Kyyn.Workspace.Target as After
evolution :: Evolution After.Root
evolution = prepare (pure ()) $ step (Rationale "Teach recipe" []) [Add (Module "RootV2"), Add (AttributeBinding "RootV2.todos"), Modify MetadataBinding, Remove (Module "Schema"), Add (Module "Tasks")] (createRecipe (RecipeId "sync") Tasks.sync ())
`);
  cli(['evolution', 'check', initial.id]);
  accept(initial.id);
  const beforeSchema = fs.readFileSync(path.join(kb, 'root/src/RootV2.hs'), 'utf8');
  const beforeRecipes = fs.readFileSync(path.join(kb, 'root/recipes.dhall'), 'utf8');
  const draft = cli(['evolution', 'new', 'frozen-proposal', '--recipe', 'sync']).result;
  const dataPath = path.join(draft.path, 'change/proposal.dhall');
  const proposal = `let Change = { subject : Text, value : { title : Text } }
let Edit = < Assert : Change | Retract : Change >
let RootEdit = < Edit_todos : Edit | Withdraw_todos : Text >
in { steps = [ { rationale = { explanation = "Record useful work", evidence =
       [ { producer = "notes", connector = "inbox", source = "file:///tasks", externalReferences = [ "todo-1" ] } ] }
     , edits = [ RootEdit.Edit_todos (Edit.Assert { subject = "todo-1", value = { title = "Do this" } }) ] } ]
   , state = {=} }
`;
  fs.writeFileSync(dataPath, proposal);
  fs.writeFileSync(path.join(draft.path, 'change/Evolution.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Evolution where
import Kyyn.Workspace.Evolution
import KyynFrozenProposal (frozen)
import qualified KyynQueryBindings as QRoot
evolution :: RecipeEvolution QRoot.Root ()
evolution = frozen
`);
  cli(['evolution', 'check', draft.id]);
  const reviewed = cli(['evolution', 'show', draft.id]);
  assert.match(JSON.stringify(reviewed), /Record useful work/);
  assert.match(JSON.stringify(reviewed), /file:\/\/\/tasks/);
  cli(['evolution', 'check', draft.id]);
  assert.deepEqual(cli(['evolution', 'show', draft.id]), reviewed);
  cli(['evolution', 'ready', draft.id]);
  fs.writeFileSync(dataPath, proposal.replace('Do this', 'Do something else'));
  cli(['evolution', 'accept', draft.id], 1);
  fs.writeFileSync(dataPath, 'True');
  cli(['evolution', 'check', draft.id], 1);
  const retained = cli(['evolution', 'show', draft.id]);
  assert.deepEqual(retained.result.report, reviewed.result.report);
  assert.equal(retained.result.revision, reviewed.result.revision);
  fs.writeFileSync(dataPath, proposal);
  cli(['evolution', 'check', draft.id]);
  accept(draft.id);
  assert.deepEqual(cli(['root', 'show']).result.value, [['todo-1','todos',['record',[['title','Do this']]]]]);
  assert.equal(fs.readFileSync(path.join(kb, 'root/src/RootV2.hs'), 'utf8'), beforeSchema);
  assert.equal(fs.readFileSync(path.join(kb, 'root/recipes.dhall'), 'utf8'), beforeRecipes);
  assert.equal(fs.readFileSync(dataPath, 'utf8'), proposal);
  assert.match(JSON.stringify(cli(['evolution', 'show', draft.id])), /Record useful work/);
  console.log('Frozen Dhall proposal: repeated checking, rationale/citations, stale-input refusal, failed-check preservation and ordinary acceptance passed.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
