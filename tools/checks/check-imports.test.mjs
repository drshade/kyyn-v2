import assert from 'node:assert/strict';
import { test } from 'node:test';
import { checkImports } from './check-imports.mjs';

test('pure dependencies are permitted', () => {
  assert.deepEqual(checkImports('kyyn-domain', 'import Data.List (nub)'), []);
  assert.deepEqual(checkImports('kyyn-plumbing', 'import Kyyn.Domain.DataType'), []);
});
test('CLI adapters cannot acquire native IO or interpreter dependencies', () => {
  assert.deepEqual(checkImports('kyyn-surfaces', 'import Options.Applicative'), []);
  for (const name of ['System.IO', 'System.Directory', 'Kyyn.Plumbing.Capability.Git',
    'Kyyn.Porcelain.Interpreter.EvolutionStore', 'Kyyn.Build.Inspection',
    'Kyyn.Porcelain.Operation.Validation', 'Kyyn.Porcelain.Capability.RootOpening',
    'Kyyn.Porcelain.Capability.EvolutionExecution', 'Effectful']) {
    assert.deepEqual(checkImports('kyyn-surfaces', `import ${name}`), [name]);
  }
  assert.deepEqual(checkImports('kyyn-surfaces', 'import Effectful (Eff, IOE)'), ['Effectful']);
});
test('evolution SDK stays pure and independent of private transport and native host', () => {
  for (const name of ['System.IO', 'Kyyn.Runtime.Json', 'Effectful', 'Kyyn.Domain.Root']) {
    assert.deepEqual(checkImports('kyyn-sdk', `import ${name}`), [name]);
  }
  assert.deepEqual(checkImports('kyyn-sdk', 'import Kyyn.Types.Evolution'), []);
  assert.deepEqual(checkImports('kyyn-domain', 'import Kyyn.Evolution.Internal'), ['Kyyn.Evolution.Internal']);
});
test('Git reads lower through process plumbing rather than native IO', () => {
  const module = 'module Kyyn.Plumbing.Interpreter.Git where\n';
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', module + 'import Kyyn.Plumbing.Capability.ProcessExecution'), []);
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', module + 'import System.Process.Typed'), ['System.Process.Typed']);
  assert.match(checkImports('kyyn-plumbing-interpreters', module + 'import Effectful (Eff, IOE)').join(), /API-only/);
});
test('RootStore API cannot depend on plumbing and its interpreter cannot acquire IO', () => {
  assert.deepEqual(checkImports('kyyn-porcelain', 'import Kyyn.Plumbing.Capability.DhallHandling'),
    ['Kyyn.Plumbing.Capability.DhallHandling']);
  for (const packageName of ['kyyn-porcelain', 'kyyn-porcelain-interpreters']) {
    for (const name of ['System.IO', 'Dhall.Core', 'Kyyn.Plumbing.Interpreter.DhallHandling']) {
      assert.deepEqual(checkImports(packageName, `import ${name}`), [name]);
    }
    assert.match(checkImports(packageName, 'import Effectful (Eff, IOE)').join(), /API-only/);
  }
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', 'import Kyyn.Plumbing.Capability.DhallHandling'), []);
});
test('Dhall library stays behind its interpreter', () => {
  const api = 'module Kyyn.Plumbing.Capability.DhallHandling where\n';
  const implementation = 'module Kyyn.Plumbing.Interpreter.DhallHandling where\n';
  for (const name of ['Dhall.Core', 'Dhall.Parser', 'Dhall.TypeCheck']) {
    assert.deepEqual(checkImports('kyyn-plumbing', api + `import ${name}`), [name]);
    assert.deepEqual(checkImports('kyyn-plumbing-interpreters', implementation + `import ${name}`), []);
  }
});

test('evidence semantics cannot acquire IO and document persistence cannot know evidence', () => {
  const semantic = 'module Kyyn.Porcelain.Interpreter.EvidenceStore where\n';
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', semantic + 'import Kyyn.Plumbing.Capability.DocumentPersistence'), []);
  for (const name of ['System.Directory', 'System.FileLock', 'Kyyn.Plumbing.Interpreter.DocumentPersistence']) {
    assert.deepEqual(checkImports('kyyn-porcelain-interpreters', semantic + `import ${name}`), [name]);
  }
  assert.match(checkImports('kyyn-porcelain-interpreters', semantic + 'import Effectful (Eff, IOE)').join(), /API-only/);
  const native = 'module Kyyn.Plumbing.Interpreter.DocumentPersistence where\n';
  for (const name of ['Kyyn.Domain.Evidence', 'Kyyn.Porcelain.Capability.EvidenceStore']) {
    assert.deepEqual(checkImports('kyyn-plumbing-interpreters', native + `import ${name}`), [name]);
  }
  assert.deepEqual(checkImports('kyyn-plumbing', 'import Kyyn.Porcelain.Capability.EvidenceStore'), ['Kyyn.Porcelain.Capability.EvidenceStore']);
});
test('publication cannot import validation, source loading or native effects', () => {
  const header = 'module Kyyn.Porcelain.Interpreter.RootPublication where\n';
  for (const name of ['Kyyn.Porcelain.Operation.Validation', 'Kyyn.Porcelain.Capability.RootOpening',
    'Kyyn.Porcelain.Capability.RootExecution', 'Kyyn.Porcelain.Capability.EvolutionExecution',
    'Kyyn.Plumbing.Capability.FileSystem', 'Effectful.Error.Static', 'System.IO']) {
    assert.deepEqual(checkImports('kyyn-porcelain-interpreters', header + `import ${name}`), [name]);
  }
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', header + 'import Kyyn.Plumbing.Capability.Git'), []);
});
test('native compiler and IO cannot enter pure generation', () => {
  for (const name of ['GHC.Types.TyThing', 'Kyyn.Build.Inspection', 'System.IO', 'System.IO.Unsafe', 'Data.Text.IO']) {
    assert.deepEqual(checkImports('kyyn-plumbing', `import qualified ${name} as X`), [name]);
  }
});
test('domain cannot depend on effects or higher layers', () => {
  for (const name of ['Effectful', 'Kyyn.Plumbing.Capability.SchemaInspection.Codecs', 'Control.Exception']) {
    assert.deepEqual(checkImports('kyyn-domain', `import ${name}`), [name]);
  }
});

test('only validation can import the private Validated constructor', () => {
  const privateImport = 'import Kyyn.Porcelain.Validation.Types';
  assert.deepEqual(checkImports('kyyn-porcelain',
    'module Kyyn.Porcelain.Operation.Validation where\n' + privateImport), []);
  for (const pkg of ['kyyn-domain', 'kyyn-porcelain', 'kyyn-porcelain-interpreters']) {
    assert.deepEqual(checkImports(pkg, 'module Other where\n' + privateImport), ['Kyyn.Porcelain.Validation.Types']);
  }
  const facade = 'module Kyyn.Porcelain.Validated where\n';
  assert.deepEqual(checkImports('kyyn-porcelain', facade + privateImport + ' (Validated, validatedValue)'), []);
  assert.match(checkImports('kyyn-porcelain', facade + privateImport + ' (Validated(..))').join(), /abstract type/);
});

test('indented imports are checked and unrecognized syntax fails closed', () => {
  assert.deepEqual(checkImports('kyyn-domain', '  import System.IO'), ['System.IO']);
  for (const source of ['import {-# SOURCE #-} System.IO', 'import "base" System.IO', 'import\n  System.IO']) {
    assert.match(checkImports('kyyn-domain', source).join('\n'), /unsupported import syntax/);
  }
});

test('prepared root constructors stay behind the capability', () => {
  const internal = 'import Kyyn.Porcelain.RootExecution.Types';
  for (const pkg of ['kyyn-porcelain', 'kyyn-surfaces', 'kyyn-domain', 'kyyn-plumbing']) {
    assert.deepEqual(checkImports(pkg, 'module Other where\n' + internal), ['Kyyn.Porcelain.RootExecution.Types']);
  }
  assert.deepEqual(checkImports('kyyn-porcelain', 'module Kyyn.Porcelain.Capability.RootExecution where\n' + internal), []);
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', 'module Kyyn.Porcelain.Interpreter.RootExecution where\n' + internal), []);
});

test('compiler internals stay in the guest builder and transport stays private', () => {
  assert.deepEqual(checkImports('kyyn-guest-build', 'import GHC'), []);
  assert.deepEqual(checkImports('kyyn-runtime', 'import Data.Aeson'), []);
  assert.deepEqual(checkImports('kyyn-runtime', 'import GHC'), ['GHC']);
  assert.deepEqual(checkImports('kyyn-guest-build', 'import Kyyn.Porcelain.Capability.RootStore'), ['Kyyn.Porcelain.Capability.RootStore']);
});

test('effect APIs do not grant IO to capabilities or pure codec generation', () => {
  const header = 'module Kyyn.Plumbing.Capability.ProcessExecution where\n';
  assert.deepEqual(checkImports('kyyn-plumbing', header + 'import Effectful (Eff, (:>))'), []);
  for (const clause of ['Effectful', 'Effectful (Eff, liftIO)', 'qualified Effectful as E']) {
    assert.match(checkImports('kyyn-plumbing', header + `import ${clause}`).join(), /API-only/);
  }
  assert.deepEqual(checkImports('kyyn-plumbing', 'import Effectful (Eff)'), ['Effectful']);
  assert.deepEqual(checkImports('kyyn-plumbing', header + 'import System.Process.Typed'), ['System.Process.Typed']);
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', 'import System.Process.Typed'), []);
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', 'import GHC.Types.TyThing'), ['GHC.Types.TyThing']);
});

test('guest compilation and execution use only process and filesystem capabilities', () => {
  for (const module of ['GuestCompilation', 'GuestExecution']) {
    const header = `module Kyyn.Plumbing.Interpreter.${module} where\n`;
    for (const name of ['System.IO', 'System.Process', 'GHC', 'Control.Exception']) {
      assert.deepEqual(checkImports('kyyn-plumbing-interpreters', header + `import ${name}`), [name]);
    }
    assert.match(checkImports('kyyn-plumbing-interpreters', header + 'import Effectful (Eff, IOE)').join(), /API-only/);
    assert.deepEqual(checkImports('kyyn-plumbing-interpreters', header + 'import Kyyn.Plumbing.Capability.FileSystem'), []);
  }
  const types = 'module Kyyn.Plumbing.Capability.GuestCompilation.Types where\n';
  assert.deepEqual(checkImports('kyyn-plumbing', types + 'import Effectful'), ['Effectful']);
  const compilation = 'module Kyyn.Plumbing.Capability.GuestCompilation where\n';
  assert.deepEqual(checkImports('kyyn-plumbing', compilation + 'import Kyyn.Plumbing.Capability.GuestExecution'),
    ['Kyyn.Plumbing.Capability.GuestExecution']);
  const execution = 'module Kyyn.Plumbing.Capability.GuestExecution where\n';
  assert.deepEqual(checkImports('kyyn-plumbing', execution + 'import Kyyn.Plumbing.Capability.GuestCompilation'),
    ['Kyyn.Plumbing.Capability.GuestCompilation']);
});

test('layer defaults admit pure libraries without a per-module entry', () => {
  for (const pkg of ['kyyn-domain', 'kyyn-plumbing', 'kyyn-porcelain', 'kyyn-porcelain-interpreters', 'kyyn-surfaces']) {
    assert.deepEqual(checkImports(pkg, 'module Kyyn.New.Module where\nimport qualified Data.Aeson.Key as Key'), []);
  }
  const lowered = 'module Kyyn.Plumbing.Interpreter.GuestCompilation where\n';
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', lowered + 'import qualified Data.Aeson.Key as Key'), []);
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', lowered + 'import Data.IORef'), ['Data.IORef']);
});

test('layers do not reach upward or sideways', () => {
  assert.deepEqual(checkImports('kyyn-domain', 'import Kyyn.Plumbing.Protocol.Frame'), ['Kyyn.Plumbing.Protocol.Frame']);
  assert.deepEqual(checkImports('kyyn-porcelain', 'import Kyyn.Porcelain.Interpreter.RootStore'), ['Kyyn.Porcelain.Interpreter.RootStore']);
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', 'import Kyyn.Porcelain.Operation.Connector'), ['Kyyn.Porcelain.Operation.Connector']);
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', 'import Kyyn.Surfaces.Result'), ['Kyyn.Surfaces.Result']);
  assert.deepEqual(checkImports('kyyn-surfaces', 'import Kyyn.Composition.Runtime'), ['Kyyn.Composition.Runtime']);
  assert.deepEqual(checkImports('kyyn', 'import Kyyn.Evolution.Internal'), ['Kyyn.Evolution.Internal']);
  assert.throws(() => checkImports('kyyn-unknown', 'import Data.List'), /No import policy/);
});

test('plumbing sees domain values, not domain decisions', () => {
  assert.deepEqual(checkImports('kyyn-plumbing', 'import Kyyn.Domain.Path'), []);
  for (const name of ['Kyyn.Domain.FlowDispatch', 'Kyyn.Domain.Publication', 'Kyyn.Domain.Workspace']) {
    assert.deepEqual(checkImports('kyyn-plumbing', `import ${name}`), [name]);
  }
});

test('libraries that also export IO give only their pure names below the native layer', () => {
  const domain = 'module Kyyn.Domain.GuestApi where\n';
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.ByteString (ByteString)'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = Bytes.length'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.Time (UTCTime, addUTCTime)'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.ByteString (readFile)'),
    ['Data.ByteString.readFile: IO is not available in this layer']);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = Bytes.readFile path'),
    ['Data.ByteString.readFile: IO is not available in this layer']);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.ByteString qualified as Bytes\nx = Bytes.hPut h'),
    ['Data.ByteString.hPut: IO is not available in this layer']);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString\nx = Data.ByteString.readFile path'),
    ['Data.ByteString.readFile: IO is not available in this layer']);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.Time.Clock (getCurrentTime)'),
    ['Data.Time.Clock.getCurrentTime: IO is not available in this layer']);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.Time.Clock as Clock\nnow = Clock.getCurrentTime'),
    ['Data.Time.Clock.getCurrentTime: IO is not available in this layer']);
  assert.deepEqual(checkImports('kyyn-surfaces', 'module Kyyn.Surfaces.Cli where\nimport qualified Data.Aeson as Json\nx = Json.decodeFileStrict path'),
    ['Data.Aeson.decodeFileStrict: IO is not available in this layer']);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.ByteString'), ['Data.ByteString: import by name or qualified']);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.ByteString hiding (readFile)'), ['Data.ByteString: import by name or qualified']);
  const native = 'module Kyyn.Plumbing.Interpreter.FileSystem where\n';
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', native + 'import qualified Data.ByteString as Bytes\nx = Bytes.readFile path'), []);
  const lowered = 'module Kyyn.Plumbing.Interpreter.GuestCompilation where\n';
  assert.deepEqual(checkImports('kyyn-plumbing-interpreters', lowered + 'import qualified Data.ByteString as Bytes\nx = Bytes.readFile path'),
    ['Data.ByteString.readFile: IO is not available in this layer']);
});

test('lowered interpreters do not import a native interpreter', () => {
  for (const name of ['Git', 'GuestCompilation', 'GuestExecution']) {
    const lowered = `module Kyyn.Plumbing.Interpreter.${name} where\n`;
    assert.deepEqual(checkImports('kyyn-plumbing-interpreters', lowered + 'import Kyyn.Plumbing.Capability.ProcessExecution (ProcessExecution)'), []);
    assert.deepEqual(checkImports('kyyn-plumbing-interpreters', lowered + 'import Kyyn.Plumbing.Interpreter.ProcessExecution (runProcessExecution)'),
      ['Kyyn.Plumbing.Interpreter.ProcessExecution']);
    assert.deepEqual(checkImports('kyyn-plumbing-interpreters', lowered + 'import qualified Kyyn.Plumbing.Interpreter.FileSystem as Files'),
      ['Kyyn.Plumbing.Interpreter.FileSystem']);
  }
});

test('fixed-contract semantic interpreters hold only their named plumbing capabilities', () => {
  const publication = 'module Kyyn.Porcelain.Interpreter.RootPublication where\n';
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', publication + 'import Kyyn.Plumbing.Capability.Git (Git)'), []);
  for (const name of ['GuestExecution', 'GuestCompilation', 'HttpTransport', 'ProcessExecution', 'FileSystem']) {
    assert.deepEqual(checkImports('kyyn-porcelain-interpreters', publication + `import Kyyn.Plumbing.Capability.${name} (${name})`),
      [`Kyyn.Plumbing.Capability.${name}`]);
  }
  const read = 'module Kyyn.Porcelain.Interpreter.PluginRead where\n';
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', read + 'import Kyyn.Plumbing.Capability.GuestExecution (GuestExecution)'), []);
  assert.deepEqual(checkImports('kyyn-porcelain-interpreters', read + 'import qualified Kyyn.Plumbing.Capability.BlobStorage as Blobs'), []);
  for (const name of ['HttpTransport', 'SecretStore', 'PluginInteraction', 'ProcessExecution', 'FileSystem']) {
    assert.deepEqual(checkImports('kyyn-porcelain-interpreters', read + `import qualified Kyyn.Plumbing.Capability.${name} as Capability`),
      [`Kyyn.Plumbing.Capability.${name}`]);
  }
});

test('primed IO names are refused and line comments are not read as code', () => {
  const domain = 'module Kyyn.Domain.GuestApi where\n';
  const refusal = name => [`${name}: IO is not available in this layer`];
  assert.deepEqual(checkImports('kyyn-domain', domain + "import Data.Aeson (decodeFileStrict')"), refusal("Data.Aeson.decodeFileStrict'"));
  assert.deepEqual(checkImports('kyyn-domain', domain + "import qualified Data.Aeson as Json\nx = Json.decodeFileStrict' path"),
    refusal("Data.Aeson.decodeFileStrict'"));
  assert.deepEqual(checkImports('kyyn-domain', domain + "import qualified Data.Aeson as Json\nx = Json.eitherDecodeFileStrict' path"),
    refusal("Data.Aeson.eitherDecodeFileStrict'"));
  assert.deepEqual(checkImports('kyyn-domain', domain + "import Data.Aeson (encode, eitherDecodeStrict')"), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import Data.ByteString (ByteString) -- bytes as stored'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes -- strict'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\n-- The caller uses Bytes.readFile.\nx = Bytes.length -- not Bytes.hPut'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\n  -- | Unlike Bytes.readFile, this is pure.'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = Bytes.readFile path -- load'),
    refusal('Data.ByteString.readFile'));
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = f " -- " (Bytes.readFile path)'),
    refusal('Data.ByteString.readFile'));
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = a --> Bytes.readFile path'),
    refusal('Data.ByteString.readFile'));
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = a ---> Bytes.readFile path'),
    refusal('Data.ByteString.readFile'));
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = a ----|> Bytes.readFile path'),
    refusal('Data.ByteString.readFile'));
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes\nx = Bytes.length --- not Bytes.readFile'), []);
  assert.deepEqual(checkImports('kyyn-domain', domain + 'import qualified Data.ByteString as Bytes --- strict'), []);
});

test('MCP protocol types reach surfaces while the server stays in composition', () => {
  assert.deepEqual(checkImports('kyyn', 'import MCP.Server'), []);
  assert.deepEqual(checkImports('kyyn-surfaces', 'import MCP.Protocol.Types'), []);
  assert.deepEqual(checkImports('kyyn-surfaces', 'import MCP.Server'), ['MCP.Server']);
  assert.deepEqual(checkImports('kyyn-domain', 'import MCP.Protocol.Types'), ['MCP.Protocol.Types']);
});
