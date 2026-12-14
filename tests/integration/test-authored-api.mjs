// Installed authored API discovery: accepted/draft sources, private exports, docs,
// origins, nested symbols, derived Contract and checked explicit instances.
// Checks CPP/qualified/constrained instance-only modules and ill-typed refusal.

import { declareSources } from './lib/evolution.mjs';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';

assert.equal(process.argv.length, 3, 'Usage: node tests/integration/test-authored-api.mjs INSTALLED_EXECUTABLE');
const executable = path.resolve(process.argv[2]);
const repository = process.cwd();
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-authored-api-'));
const kb = path.join(temporary, 'kb');
const env = { ...process.env, GIT_CONFIG_COUNT: '2', GIT_CONFIG_KEY_0: 'user.name',
  GIT_CONFIG_VALUE_0: 'API test', GIT_CONFIG_KEY_1: 'user.email', GIT_CONFIG_VALUE_1: 'test@example.invalid' };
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
  const draft = cli(['evolution', 'new', 'helpers']).result;
  cli(['plugin', 'install', '--evolution', draft.id, '--from', repository, '--path', 'plugins/local-file']);
  const source = path.join(draft.path, 'target/src');
  fs.writeFileSync(path.join(source, 'Queries.hs'), `{-# LANGUAGE OverloadedStrings #-}
module Queries where
import Data.Text (Text)
import KyynQueryBindings
answer :: Query Text
answer = pure "Hello"
`);
  fs.mkdirSync(path.join(source, 'Helpers'));
  const helpers = `{-# LANGUAGE DeriveAnyClass, DeriveGeneric, DerivingStrategies, OverloadedStrings #-}
module Helpers (Greeting(..), Priority(..), greet) where
import GHC.Generics (Generic)
import Agentic.Contract (Contract)
import Data.Text (Text)
data Priority = Low | High deriving stock Generic deriving anyclass Contract
-- | A greeting for a person.
data Greeting = Greeting { message :: Text } deriving stock Generic deriving anyclass Contract
-- | Build a friendly greeting without running any host capability.
greet :: Text -> Greeting
greet name = Greeting (privatePrefix <> name)
privatePrefix :: Text
privatePrefix = "Hello "
`;
  fs.writeFileSync(path.join(source, 'Helpers.hs'), helpers);
  fs.writeFileSync(path.join(source, 'Instances.hs'), `{-# LANGUAGE CPP #-}
module Instances () where
import qualified Helpers as H
import qualified Data.Text as Text
data Box a = Box a
instance Eq a => Eq (Box a) where
  Box a == Box b = a == b
#ifdef __GLASGOW_HASKELL__
instance Show H.Greeting where
  show (H.Greeting message) = Text.unpack message
#else
instance Show H.Priority where
  show _ = "wrong compiler branch"
#endif
`);
  fs.writeFileSync(path.join(source, 'ContractUser.hs'), `module ContractUser () where
import Helpers ()
import Instances ()
`);
  fs.writeFileSync(path.join(source, 'Helpers/Nested.hs'), `module Helpers.Nested where
import Helpers
import Data.Text (Text)
-- | Greet twice.
twice :: Text -> [Greeting]
twice name = [greet name, greet name]
`);
  fs.writeFileSync(path.join(source, 'Broken.hs'), 'module Broken where\nbad :: Bool\nbad = "not a boolean"\n');
  const selection = ['--evolution', draft.id];
  const listing = cli(['guest', 'module', 'list', ...selection]).result;
  for (const name of ['Helpers', 'Helpers.Nested', 'Broken', 'Schema', 'Validate', 'Queries']) {
    assert(listing.modules.includes(name), name);
    assert.equal(listing.origins[name], 'kb');
  }
  assert.equal(listing.origins['Kyyn.Evolution'], 'sdk');
  assert.equal(listing.origins['Kyyn.Connectors'], 'generated');
  assert.equal(listing.origins['Kyyn.Workspace.Target'], 'generated');
  assert.equal(listing.origins['KyynQueryBindings'], 'generated');
  assert.equal(listing.origins['LocalFile.Types'], 'plugin');
  assert(!listing.modules.includes('KyynToolCalls'));
  const queryBindings = cli(['guest', 'module', 'show', 'KyynQueryBindings', ...selection]).result;
  assert(queryBindings.symbols.some(s => s.name === 'Query'));
  assert(cli(['guest', 'module', 'show', 'Queries', ...selection]).result.symbols.some(s => s.name === 'answer'));
  const pluginTypes = cli(['guest', 'module', 'show', 'LocalFile.Types', ...selection]).result;
  assert.equal(pluginTypes.origin, 'plugin');
  assert(pluginTypes.symbols.some(s => s.name === 'FolderConfig' && s.kind === 'type'));
  const pluginSymbol = cli(['guest', 'symbol', 'show', 'LocalFile.Types.Document', ...selection]).result;
  assert.equal(pluginSymbol.origin, 'plugin');
  const shown = cli(['guest', 'module', 'show', 'Helpers', ...selection]).result;
  assert.equal(shown.origin, 'kb');
  assert(shown.symbols.some(s => s.name === 'Greeting' && s.kind === 'type'));
  assert(!shown.symbols.some(s => s.name === 'privatePrefix'));
  assert.match(shown.symbols.find(s => s.name === 'greet').documentation.value, /friendly greeting/);
  const instances = cli(['guest', 'module', 'show', 'Instances', ...selection]).result;
  assert.deepEqual(instances.symbols, [], 'instance-only module has no named exports');
  assert(instances.instances.some(s => /Eq a.*Eq.*Box a/s.test(s)), JSON.stringify(instances));
  assert(instances.instances.some(s => /Show.*Greeting/.test(s)), JSON.stringify(instances));
  assert.deepEqual(cli(['guest', 'module', 'show', 'ContractUser', ...selection]).result.instances, [],
    'imported instances are not claimed as local declarations');
  assert(shown.instances.some(s => /Contract.*Priority/.test(s)), JSON.stringify(shown));
  const humanContracts = cli(['guest', 'module', 'show', 'Helpers', ...selection], 0, false);
  assert.match(humanContracts, /-- Module instances/);
  assert.match(humanContracts, /Contract.*Priority/);
  fs.writeFileSync(path.join(source, 'BadInstance.hs'), `module BadInstance () where
data Bad = Bad
instance Show Bad where
  show _ = True
`);
  assert(cli(['guest', 'module', 'show', 'BadInstance', ...selection], 1).diagnostics
    .some(d => d.code === 'guest.build'));
  fs.unlinkSync(path.join(source, 'BadInstance.hs'));
  const symbol = cli(['guest', 'symbol', 'show', 'Helpers.Nested.twice', ...selection]).result;
  assert.equal(symbol.module, 'Helpers.Nested');
  assert.equal(symbol.origin, 'kb');
  assert.match(symbol.symbols[0].signature, /Greeting/);
  assert.match(cli(['guest', 'module', 'show', 'Helpers', ...selection], 0, false), /-- \[kb\]/);
  assert.equal(cli(['guest', 'symbol', 'show', 'Helpers.privatePrefix', ...selection], 1).diagnostics[0].code, 'guest.symbol-not-found');
  const broken = cli(['guest', 'module', 'show', 'Broken', ...selection], 1);
  assert(broken.diagnostics.some(d => d.code === 'guest.build'));
  assert.equal(cli(['guest', 'module', 'show', 'Kyyn.Connectors', ...selection]).result.origin, 'generated');
  assert.equal(cli(['guest', 'module', 'show', 'Kyyn.Evolution']).result.origin, 'sdk');
  fs.unlinkSync(path.join(source, 'Broken.hs'));
  declareSources(draft, 'Inspect authored helper modules', ['Add (PluginPackage "local-file")', 'Add (Module "Queries")', 'Add (Module "Helpers")', 'Add (Module "Instances")', 'Add (Module "ContractUser")', 'Add (Module "Helpers.Nested")']);
  cli(['evolution', 'check', draft.id]);
  cli(['evolution', 'ready', draft.id]);
  cli(['evolution', 'accept', draft.id]);
  const status = git('status', '--porcelain');
  const accepted = cli(['guest', 'module', 'show', 'Helpers']).result;
  assert.equal(cli(['guest', 'module', 'show', 'LocalFile.Types']).result.origin, 'plugin');
  assert(cli(['guest', 'module', 'show', 'KyynQueryBindings']).result.symbols.some(s => s.name === 'Query'));
  assert.equal(accepted.context.revision, git('rev-parse', 'HEAD').trim());
  assert.equal(accepted.context.evolution, null);
  assert.equal(accepted.origin, 'kb');
  fs.writeFileSync(path.join(kb, 'root/src/Helpers.hs'), 'invalid uncommitted edit');
  assert.deepEqual(cli(['guest', 'module', 'show', 'Helpers']).result, accepted);
  git('restore', 'root/src/Helpers.hs');
  assert.equal(git('status', '--porcelain'), status);
  console.log('Authored API discovery: exports/docs, checked explicit instance headers, derived Contract, private hiding, origins, selected checking and accepted/draft source passed.');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
