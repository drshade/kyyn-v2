import fs from 'node:fs';
import path from 'node:path';
import { fileURLToPath } from 'node:url';

// Host packages are checked by layer. A module may import the ordinary pure
// libraries, the layers its package is allowed to see, and the few extra
// modules its package names. Authority boundaries are stated once, below, as
// exceptions to those defaults. Guest packages keep explicit lists.

// Libraries any host package may import. Those in `mixed` also export IO;
// below the native layer only their pure names may be used (see ioName).
const pure = ['Control.Applicative', 'Control.Monad', 'Control.Monad.Trans.Class', 'Control.Monad.Trans.Except',
  'Control.Monad.Trans.State.Strict', 'Data.Aeson', 'Data.Aeson.Key', 'Data.Aeson.KeyMap', 'Data.Aeson.Types',
  'Data.Bifunctor', 'Data.ByteString', 'Data.ByteString.Builder', 'Data.ByteString.Char8', 'Data.ByteString.Lazy',
  'Data.Char', 'Data.Coerce', 'Data.Foldable', 'Data.List', 'Data.Map.Strict', 'Data.Maybe', 'Data.Ord',
  'Data.Sequence', 'Data.Set', 'Data.String', 'Data.Text', 'Data.Text.Encoding', 'Data.Text.Encoding.Error',
  'Data.Time', 'Data.Time.Clock', 'Data.Time.Format.ISO8601', 'Data.Void', 'Data.Word', 'GHC.Records', 'Numeric',
  'Numeric.Natural', 'System.FilePath'];

const mixed = ['Data.Aeson', 'Data.ByteString', 'Data.ByteString.Builder', 'Data.ByteString.Char8',
  'Data.ByteString.Lazy', 'Data.Time', 'Data.Time.Clock'];

// The IO these libraries export: handle and file access, standard streams,
// C strings, the clock and time zone, and decoders that throw.
const ioName = /^(h(Get|Put)\w*|get\w+|put\w*|interact|\w*File\w*|\w*CString\w*|throwDecode\w*|utcToLocalZonedTime)'*$/;

// A line without its trailing line comment. A line holding a string literal is
// left whole, so text after a quoted "--" is still scanned.
const uncommented = line => line.includes('"') ? line :
  line.replace(/(^|[\s\w)\]'])-{2,}(?![-!#$%&*+.\/<=>?@\\^|~:]).*$/, '$1');


// Effect declaration and handler APIs. They grant no IO by themselves; the
// import form is restricted further below.
const effects = ['Effectful', 'Effectful.Dispatch.Dynamic', 'Effectful.Error.Static'];

// What the generated guest protocol shares with the host.
const agentic = ['Agentic.Aeson', 'Agentic.Codec', 'Agentic.Journal', 'Agentic.Questions', 'Agentic.Runtime',
  'Agentic.Value', 'Agentic.Wait'];

const hostPackages = {
  'kyyn-domain': {
    layers: ['Kyyn.Domain.', 'Kyyn.Types.'],
    modules: ['Control.DeepSeq', 'Crypto.Hash.SHA256', 'Data.List.NonEmpty', 'GHC.Generics'] },
  // Effect modules are added per module in plumbingPermitted. Plumbing sees the
  // named domain value modules, not flow, publication or workspace decisions (ADR 0006).
  'kyyn-plumbing': {
    layers: ['Kyyn.Types.', 'Kyyn.Plumbing.Protocol.'],
    modules: [...agentic, 'Crypto.Hash.SHA256', 'Data.ByteString.Base64', 'Data.List.NonEmpty', 'Kyyn.Plumbing.Capability.GuestCompilation.Types',
      'Kyyn.Runtime.Json', 'Kyyn.Runtime.ModelWire', 'Kyyn.Runtime.JudgementWire',
      ...['Blob', 'CompiledEntry', 'CompiledProgram', 'Contract', 'DataType', 'Diagnostic', 'Evidence', 'Evolution',
        'EvolutionReport', 'EvolutionScope', 'AssertionProposal', 'Failure', 'FileTree', 'FlowInstance', 'Git', 'Guest', 'GuestApi', 'Mandate', 'Model',
        'Path', 'Plugin', 'Recipe', 'RecipeRun', 'Root', 'Secret', 'SnapshotReport', 'StoredSnapshot', 'Tap', 'Value',
        'View', 'Vocabulary'].map(name => `Kyyn.Domain.${name}`)] },
  // The native layer: this is where IO libraries enter.
  'kyyn-plumbing-interpreters': {
    layers: ['Kyyn.Domain.', 'Kyyn.Types.', 'Kyyn.Plumbing.Capability.', 'Kyyn.Plumbing.Protocol.',
      'Kyyn.Plumbing.Interpreter.'],
    modules: [...effects, 'Effectful.Exception', 'Agentic.Anthropic', 'Agentic.Contract', 'Agentic.Jev',
      'Agentic.OpenAI', 'Agentic.Runtime', 'Agentic.Settings', 'Agentic.Value', 'Control.Concurrent',
      'Control.Concurrent.Async', 'Control.Concurrent.MVar', 'Control.Exception', 'Crypto.Hash.SHA256',
      'Data.CaseInsensitive', 'Data.IORef', 'Foreign.Ptr', 'GHC.Clock', 'Network.HTTP.Client',
      'Network.HTTP.Client.TLS', 'Network.HTTP.Types.Status', 'System.Directory', 'System.FileLock', 'System.IO',
      'System.IO.Error', 'System.IO.Temp', 'System.Posix.IO', 'System.Posix.Types', 'System.Process.Typed',
      'System.Random', 'System.Timeout'] },
  'kyyn-porcelain': {
    layers: ['Kyyn.Domain.', 'Kyyn.Types.', 'Kyyn.Porcelain.Capability.', 'Kyyn.Porcelain.Operation.'],
    modules: ['Effectful', 'Effectful.Dispatch.Dynamic', 'Kyyn.Porcelain.Validated'] },
  // Semantic interpreters reach the world only through plumbing capabilities.
  'kyyn-porcelain-interpreters': {
    layers: ['Kyyn.Domain.', 'Kyyn.Types.', 'Kyyn.Plumbing.Capability.', 'Kyyn.Plumbing.Protocol.',
      'Kyyn.Porcelain.Capability.', 'Kyyn.Porcelain.Protocol.', 'Kyyn.Porcelain.Interpreter.'],
    modules: [...effects, 'Data.List.NonEmpty', 'Effectful.State.Static.Local', 'Agentic.Aeson', 'Kyyn.Porcelain.Validated'] },
  // Surfaces translate requests and responses. No effects, no capabilities.
  'kyyn-surfaces': {
    layers: ['Kyyn.Domain.', 'Kyyn.Types.', 'Kyyn.Surfaces.'],
    modules: ['MCP.Protocol.Types', 'Data.Algorithm.Diff', 'Lucid', 'Lucid.Base', 'Network.HTTP.Types', 'Options.Applicative',
      'Kyyn.Porcelain.Validated'] },
  // The composition root assembles every layer and owns process-level IO.
  'kyyn': {
    layers: ['Kyyn.Domain.', 'Kyyn.Types.', 'Kyyn.Plumbing.', 'Kyyn.Porcelain.', 'Kyyn.Surfaces.',
      'Kyyn.Composition.', 'Kyyn.Web.'],
    modules: [...effects, 'Effectful.Exception', 'Control.Concurrent', 'Control.Exception', 'Control.Monad.IO.Class',
      'Data.FileEmbed', 'Data.IORef', 'Data.Time.Clock.POSIX', 'GHC.Clock', 'Language.Haskell.TH.Syntax', 'Lucid',
      'Network.HTTP.Types', 'Network.HTTP.Types.Header', 'Network.Mime', 'Network.Socket', 'Network.Wai',
      'MCP.Server', 'Network.Wai.Handler.Warp', 'System.Directory', 'System.Environment', 'System.IO', 'Text.Printf',
      'Kyyn.Build', 'Kyyn.Composition', 'Kyyn.Configuration', 'Kyyn.Guide', 'Kyyn.Web'] },
};

// Imports reserved for the named modules, in every host package.
const reserved = [
  // The Validated constructor stays with checking; the facade re-exports the abstract type.
  { match: name => name === 'Kyyn.Porcelain.Validation.Types',
    importers: ['Kyyn.Porcelain.Operation.Validation', 'Kyyn.Porcelain.Validated'] },
  // Prepared root constructors stay behind the capability, its interpreter and output binding.
  { match: name => name === 'Kyyn.Porcelain.RootExecution.Types',
    importers: ['Kyyn.Porcelain.Capability.RootExecution', 'Kyyn.Porcelain.Interpreter.RootExecution',
      'Kyyn.Porcelain.Protocol.OutputBindings'] },
  // The Dhall library stays behind its interpreter.
  { match: name => name.startsWith('Dhall.') || name.startsWith('Prettyprinter'),
    importers: ['Kyyn.Plumbing.Interpreter.DhallHandling'] },
];

// Imports refused for one module although its package allows them.
const refused = {
  // Compiling and running a guest are separate authorities.
  'Kyyn.Plumbing.Capability.GuestCompilation': name => name === 'Kyyn.Plumbing.Capability.GuestExecution',
  'Kyyn.Plumbing.Capability.GuestExecution': name => name.startsWith('Kyyn.Plumbing.Capability.GuestCompilation'),
  // Document persistence does not know what the documents mean.
  'Kyyn.Plumbing.Interpreter.DocumentPersistence': name => name.startsWith('Kyyn.Domain.Evidence'),
  // Publication does not validate, load source or execute, and has no file or error authority.
  'Kyyn.Porcelain.Interpreter.RootPublication': name => ['Kyyn.Porcelain.Capability.RootOpening',
    'Kyyn.Porcelain.Capability.RootExecution', 'Kyyn.Porcelain.Capability.EvolutionExecution',
    'Kyyn.Plumbing.Capability.FileSystem', 'Effectful.Error.Static'].includes(name),
};

// Semantic interpreters with a fixed contract hold exactly these plumbing capabilities.
const plumbingAuthority = {
  // Publication writes a fixed tree through Git and nothing else.
  'Kyyn.Porcelain.Interpreter.RootPublication': ['Git'],
  // A captured read runs the guest over stored blobs; it has no network, secret or interaction authority.
  'Kyyn.Porcelain.Interpreter.PluginRead': ['BlobStorage', 'DhallHandling', 'Failure', 'GuestExecution'],
};

// Native interpreters that must reach the world through other capabilities:
// they get the pure libraries, the effect APIs, and the domain, capability and
// protocol layers. They get no IO library and no other native interpreter.
const lowered = ['Kyyn.Plumbing.Interpreter.Git', 'Kyyn.Plumbing.Interpreter.GuestCompilation',
  'Kyyn.Plumbing.Interpreter.GuestExecution'];

// In kyyn-plumbing only capability and protocol modules may declare or use
// effects. Pure helpers below a capability, and anything unnamed, may not.
function plumbingPermitted(moduleName) {
  const declaresEffects = /^Kyyn\.Plumbing\.(Capability\.\w+|Protocol\.[\w.]+)$/.test(moduleName || '');
  return name => declaresEffects && (effects.includes(name) || name.startsWith('Kyyn.Plumbing.Capability.'));
}

// Guest packages: explicit lists, unchanged by the host layer rules.
const guestPackages = {
  'kyyn-guest-build': [
    'Kyyn.Build.Attributes', 'Kyyn.Types.Contract', 'Kyyn.Types.Assertion', 'Kyyn.Types.Vocabulary',
    'Agentic', 'Agentic.Contract', 'Agentic.Questions', 'Agentic.Runtime', 'Control.Monad', 'Control.Monad.IO.Class',
    'Data.Aeson', 'Data.Bifunctor', 'Data.ByteString', 'Data.ByteString.Lazy', 'Data.Char', 'Data.Foldable',
    'Data.List', 'Data.Maybe', 'Data.Text', 'Data.Text.Encoding', 'Data.Text.IO', 'Data.Void', 'Dhall.Core',
    'Dhall.Map', 'Dhall.Parser', 'Dhall.TypeCheck', 'GHC', 'GHC.Core.InstEnv', 'GHC.Data.StringBuffer',
    'GHC.Driver.Config.Parser', 'GHC.Driver.Env', 'GHC.Driver.Make', 'GHC.Driver.Ppr', 'GHC.Driver.Session',
    'GHC.Generics', 'GHC.Iface.Type', 'GHC.Parser.Header', 'GHC.Platform', 'GHC.Tc.Types', 'GHC.Types.Error',
    'GHC.Types.Name', 'GHC.Types.Name.Ppr', 'GHC.Types.TyThing.Ppr', 'GHC.Unit.External', 'GHC.Unit.Info',
    'GHC.Unit.State', 'GHC.Unit.Types', 'GHC.Utils.Outputable', 'Kyyn.Build.FrozenProposal', 'Kyyn.Build.Inspection',
    'Kyyn.Build.Language', 'Kyyn.Build.Manifest', 'Kyyn.Build.OutputBindings', 'Kyyn.Build.Plugins',
    'Kyyn.Build.RecipeBindings', 'Kyyn.Build.RecipeHandles', 'Kyyn.Build.Reification', 'Kyyn.Build.Sources',
    'Kyyn.Build.ToolBindings', 'Kyyn.Types.Blob', 'Kyyn.Types.Evidence', 'Kyyn.Types.FlowControl',
    'Kyyn.Types.FlowJournal', 'Kyyn.Types.FlowObservation', 'Kyyn.Types.Guest', 'Kyyn.Types.GuestBuild',
    'Kyyn.Types.LiveQuery', 'Kyyn.Types.Plugin', 'Kyyn.Types.Program', 'Kyyn.Types.SchemaMetadata',
    'Language.Haskell.TH', 'System.Directory', 'System.FilePath', 'System.Process'],
  'kyyn-types': [
    'Kyyn.Types.Caller', 'Kyyn.Types.Mandate', 'Kyyn.Types.Projection', 'Control.Applicative', 'Agentic.Aeson', 'Kyyn.Types.Assertion.Snapshot', 'Data.Map.Strict', 'Kyyn.Types.Vocabulary', 'Kyyn.Types.Assertion',
    'Data.ByteString.Builder', 'Data.Set', 'Kyyn.Types.Assertion.Value', 'Kyyn.Types.Blob', 'Kyyn.Types.Wire',
    'Agentic.Codec', 'Agentic.Contract', 'Agentic.Journal', 'Agentic.Questions', 'Agentic.Schema', 'Agentic.Value',
    'Control.DeepSeq', 'Control.Monad', 'Crypto.Hash.SHA256', 'Data.Aeson', 'Data.Aeson.Key', 'Data.Aeson.KeyMap',
    'Data.Aeson.Parser', 'Data.Aeson.Types', 'Data.Attoparsec.ByteString.Char8', 'Data.ByteString',
    'Data.ByteString.Lazy', 'Data.Fixed', 'Data.Foldable', 'Data.List', 'Data.List.NonEmpty', 'Data.Proxy', 'Data.Text',
    'Data.Text.Encoding', 'Data.Time', 'GHC.Generics', 'Kyyn.Types.Contract', 'Kyyn.Types.Contract.ScalarKind',
    'Kyyn.Types.Diagnostic', 'Kyyn.Types.EventIdentity', 'Kyyn.Types.Evidence',
    'Kyyn.Types.FlowStatus', 'Kyyn.Types.GuestBuild', 'Kyyn.Types.Json', 'Kyyn.Types.KnowledgeBase',
    'Kyyn.Types.Plugin', 'Kyyn.Types.PluginHost', 'Kyyn.Types.Program', 'Kyyn.Types.Scalar',
    'Kyyn.Types.SchemaMetadata', 'Kyyn.Types.StoredShape', 'Numeric', 'Numeric.Natural', 'Text.Read',
    'Type.Reflection'],
  'kyyn-sdk': [
    'Kyyn.Types.Caller', 'Kyyn.Types.Mandate',
    'Kyyn.AssertionEdit', 'Kyyn.AssertionQuery', 'Kyyn.Types.Projection', 'Data.Map.Strict', 'Data.List.NonEmpty', 'Kyyn.Types.Vocabulary', 'Kyyn.Types.Assertion.Snapshot', 'Kyyn.Attribute', 'Kyyn.Types.Assertion', 'Kyyn.Types.Assertion.Value',
    'Agentic', 'Agentic.Aeson', 'Agentic.Codec', 'Agentic.Contract', 'Agentic.Questions', 'Agentic.Schema',
    'Agentic.Value', 'Control.Lens', 'Control.Monad', 'Control.Monad.Trans.Class', 'Control.Monad.Trans.Except',
    'Control.Monad.Trans.Reader', 'Control.Monad.Trans.State.Strict', 'Data.Aeson', 'Data.Aeson.Key',
    'Data.Aeson.KeyMap', 'Data.ByteString', 'Data.ByteString.Lazy', 'Data.Fixed', 'Data.Foldable',
    'Data.Functor.Const', 'Data.Functor.Identity', 'Data.Generics.Product.Fields', 'Data.Kind', 'Data.List',
    'Data.Proxy', 'Data.Text', 'Data.Text.Encoding', 'Data.Time', 'GHC.Generics', 'GHC.Stack', 'Kyyn.Contract',
    'Kyyn.Contract.Scalars', 'Kyyn.Contract.Wire', 'Kyyn.Edit', 'Kyyn.Edit.Internal', 'Kyyn.Evolution',
    'Kyyn.Evolution.KnowledgeBase', 'Kyyn.Evolution.Preparation', 'Kyyn.Evolution.Stored',
    'Kyyn.Evolution.Target', 'Kyyn.Interactive.Control', 'Kyyn.Interactive.Event', 'Kyyn.Interactive.Internal',
    'Kyyn.Interactive.Query', 'Kyyn.Optics', 'Kyyn.Plugin.Event', 'Kyyn.Plugin.Live', 'Kyyn.Recipe.Edit',
    'Kyyn.Recipe.Evolution', 'Kyyn.Recipe.Internal', 'Kyyn.Types.Blob', 'Kyyn.Types.ChildWait', 'Kyyn.Types.Contract',
    'Kyyn.Types.Diagnostic', 'Kyyn.Types.EventIdentity', 'Kyyn.Types.EventWait', 'Kyyn.Types.Evidence',
    'Kyyn.Types.Evolution', 'Kyyn.Types.FlowControl', 'Kyyn.Types.FlowStatus',
    'Kyyn.Types.KnowledgeBase', 'Kyyn.Types.LiveQuery', 'Kyyn.Types.Plugin', 'Kyyn.Types.PluginHost',
    'Kyyn.Types.Program', 'Kyyn.Types.Query', 'Kyyn.Types.Scalar', 'Kyyn.Types.SchemaMetadata', 'Kyyn.Types.Sink',
    'Kyyn.Types.StoredShape', 'Numeric.Natural', 'Text.Read', 'Type.Reflection'],
  'kyyn-runtime': [
    'Control.DeepSeq', 'Control.Exception',
    'Kyyn.AssertionEdit', 'Kyyn.AssertionQuery', 'Kyyn.Types.Vocabulary', 'Kyyn.Types.Assertion.Snapshot', 'Kyyn.Types.Assertion',
    'Kyyn.Attribute',
    'Agentic.Aeson', 'Agentic.Contract', 'Agentic.Describe', 'Agentic.Journal', 'Agentic.Runtime', 'Agentic.Value',
    'Control.Monad', 'Control.Monad.Trans.State.Strict', 'Data.Aeson', 'Data.Aeson.Key', 'Data.Aeson.KeyMap',
    'Data.Aeson.Types', 'Data.ByteString', 'Data.ByteString.Lazy', 'Data.Foldable', 'Data.Functor.Identity',
    'Data.List', 'Data.Text', 'Data.Text.Encoding', 'Kyyn.Contract', 'Kyyn.Contract.Wire', 'Kyyn.Edit',
    'Kyyn.Edit.Internal', 'Kyyn.Evolution', 'Kyyn.Evolution.Preparation',
    'Kyyn.Evolution.Stored', 'Kyyn.Evolution.Target', 'Kyyn.Interactive.Event', 'Kyyn.Interactive.Internal',
    'Kyyn.Interactive.Query', 'Kyyn.Optics', 'Kyyn.Plugin.Event', 'Kyyn.Recipe', 'Kyyn.Recipe.Evolution',
    'Kyyn.Recipe.Internal', 'Kyyn.Runtime.Bindings', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry',
    'Kyyn.Runtime.Evolution', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.ModelWire', 'Kyyn.Runtime.Plugin',
    'Kyyn.Runtime.Proposal', 'Kyyn.Runtime.AssertionQuery', 'Kyyn.Runtime.AssertionEvolution', 'Kyyn.Runtime.RecipeEntry', 'Kyyn.Runtime.Snapshot',
    'Kyyn.Runtime.TargetEvolution', 'Kyyn.Runtime.Transport', 'Kyyn.Runtime.Validation', 'Kyyn.Types.Contract',
    'Kyyn.Types.Diagnostic', 'Kyyn.Types.Evidence', 'Kyyn.Types.Evolution',
    'Kyyn.Types.FlowObservation', 'Kyyn.Types.Guest', 'Kyyn.Types.GuestBuild', 'Kyyn.Types.KnowledgeBase',
    'Kyyn.Types.Plugin', 'Kyyn.Types.Program', 'Kyyn.Types.Query', 'Kyyn.Types.SchemaMetadata',
    'Kyyn.Types.SnapshotWire', 'Kyyn.Types.StoredShape', 'Kyyn.Types.Wire'],
};

// Runtime modules with a narrower list than their package.
const guestModules = {
  'Kyyn.Runtime.AcquisitionEntry': [
    'Agentic.Aeson', 'Control.Monad', 'Data.Aeson', 'Data.Aeson.Types', 'Data.Text', 'Kyyn.Contract',
    'Kyyn.Plugin.Host', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.Plugin',
    'Kyyn.Runtime.PluginHost', 'Kyyn.Types.Evidence', 'Kyyn.Types.Guest', 'Kyyn.Types.Plugin',
    'Kyyn.Types.SchemaMetadata'],
  'Kyyn.Runtime.AgenticContract': [
    'Agentic.Contract', 'Agentic.Schema', 'Agentic.Value', 'Data.Aeson', 'Data.Text', 'Kyyn.Contract.Wire',
    'Kyyn.Runtime.Json'],
  'Kyyn.Runtime.Concurrent': [
    'Data.Aeson', 'Data.ByteString', 'Data.Text', 'Data.Text.Encoding', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.Transport',
    'Kyyn.Types.Plugin', 'Kyyn.Types.Program'],
  'Kyyn.Runtime.Entry': [
    'Kyyn.Mandate',
    'Agentic.Aeson', 'Data.Aeson', 'Data.Text', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Json',
    'Kyyn.Runtime.Transport', 'Kyyn.Types.Guest'],
  'Kyyn.Runtime.Event': [
    'Kyyn.Plugin.Event', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.PluginHost',
    'Kyyn.Runtime.Transport', 'Kyyn.Types.Plugin', 'Kyyn.Types.PluginHost', 'Kyyn.Types.Program'],
  'Kyyn.Runtime.EventEntry': [
    'Data.Text', 'Kyyn.Contract', 'Kyyn.Plugin.Event', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry',
    'Kyyn.Runtime.Event', 'Kyyn.Runtime.Json', 'Kyyn.Types.Guest', 'Kyyn.Types.Plugin', 'Kyyn.Types.SchemaMetadata'],
  'Kyyn.Runtime.FlowControl': [
    'Agentic.Aeson', 'Agentic.Journal', 'Data.Aeson', 'Data.Text', 'Kyyn.Contract.Wire', 'Kyyn.Runtime.Json',
    'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.Transport', 'Kyyn.Types.FlowControl', 'Kyyn.Types.FlowStatus',
    'Kyyn.Types.KnowledgeBase'],
  'Kyyn.Runtime.FlowJournal': [
    'Agentic.Journal', 'Control.Monad.Trans.Class', 'Control.Monad.Trans.Except', 'Kyyn.Runtime.Json',
    'Kyyn.Runtime.ModelWire', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.Transport', 'Kyyn.Types.FlowJournal',
    'Kyyn.Types.Program'],
  'Kyyn.Runtime.Guest': [
    'Kyyn.Mandate', 'Kyyn.Types.Mandate', 'Kyyn.AssertionQuery', 'Kyyn.Types.Assertion', 'Kyyn.Types.Assertion.Snapshot',
    'Kyyn.Types.Projection',
    'Agentic.Aeson', 'Control.Monad', 'Data.Aeson', 'Data.Aeson.KeyMap', 'Data.Aeson.Types', 'Data.ByteString',
    'Data.ByteString.Lazy', 'Data.List', 'Data.Text', 'Data.Text.Encoding', 'Kyyn.Contract', 'Kyyn.Evolution',
    'Kyyn.Plugin', 'Kyyn.Runtime.AcquisitionEntry', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry',
    'Kyyn.Runtime.EventEntry', 'Kyyn.Runtime.EvolutionEntry', 'Kyyn.Runtime.InteractiveEntry', 'Kyyn.Runtime.Plugin',
    'Kyyn.Runtime.PluginEntry', 'Kyyn.Runtime.AssertionQuery', 'Kyyn.Runtime.RecipeEntry', 'Kyyn.Runtime.AssertionEvolution',
    'Kyyn.Runtime.ToolEntry', 'Kyyn.Runtime.Transport', 'Kyyn.Runtime.Validation', 'Kyyn.Types.Diagnostic',
    'Kyyn.Types.Guest', 'Kyyn.Types.Plugin', 'Kyyn.Types.Query', 'Kyyn.Types.SchemaMetadata', 'Kyyn.Types.Wire'],
  'Kyyn.Runtime.InteractiveEntry': [
    'Kyyn.Mandate',
    'Agentic', 'Agentic.Aeson', 'Agentic.Describe', 'Agentic.Journal', 'Agentic.Runtime', 'Agentic.Wait',
    'Control.Monad.Trans.Except', 'Data.Aeson', 'Data.Aeson.Types', 'Data.List.NonEmpty', 'Data.Text',
    'Kyyn.Contract', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry', 'Kyyn.Runtime.FlowJournal', 'Kyyn.Runtime.Json',
    'Kyyn.Runtime.ModelWire', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.Transport', 'Kyyn.Types.FlowJournal',
    'Kyyn.Types.Guest', 'Kyyn.Types.Plugin', 'Kyyn.Types.Program', 'Kyyn.Types.SchemaMetadata'],
  'Kyyn.Runtime.Judgement': [
    'Agentic.Questions', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.JudgementWire', 'Kyyn.Runtime.Plugin',
    'Kyyn.Runtime.Transport'],
  'Kyyn.Runtime.JudgementWire': [
    'Agentic.Questions', 'Data.Text', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.ModelWire'],
  'Kyyn.Runtime.LiveQuery': [
    'Agentic.Aeson', 'Data.Aeson', 'Kyyn.Contract.Wire', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.Plugin',
    'Kyyn.Runtime.Transport', 'Kyyn.Types.LiveQuery'],
  'Kyyn.Runtime.Model': [
    'Agentic.Runtime', 'Kyyn.Runtime.Json', 'Kyyn.Runtime.ModelWire', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.Transport'],
  'Kyyn.Runtime.ModelWire': [
    'Agentic.Core', 'Agentic.Runtime', 'Agentic.Schema', 'Agentic.Value', 'Data.Aeson', 'Data.Text',
    'Kyyn.Runtime.Json'],
  'Kyyn.Runtime.Plugin': [
    'Data.Aeson', 'Data.ByteString', 'Data.IORef', 'Data.Text', 'Data.Text.Encoding', 'Kyyn.Runtime.Concurrent',
    'Kyyn.Runtime.Json', 'Kyyn.Runtime.Transport', 'Kyyn.Types.Blob', 'Kyyn.Types.Evidence', 'Kyyn.Types.Plugin',
    'Kyyn.Types.Program', 'System.IO'],
  'Kyyn.Runtime.PluginEntry': [
    'Agentic.Aeson', 'Data.Aeson', 'Data.Aeson.Types', 'Data.Text', 'Kyyn.Contract', 'Kyyn.Plugin.Host',
    'Kyyn.Plugin.Live', 'Kyyn.Plugin.Sink', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry', 'Kyyn.Runtime.Event',
    'Kyyn.Runtime.Json', 'Kyyn.Runtime.PluginHost', 'Kyyn.Runtime.Sink', 'Kyyn.Runtime.Validation',
    'Kyyn.Types.Diagnostic', 'Kyyn.Types.Guest', 'Kyyn.Types.Plugin', 'Kyyn.Types.SchemaMetadata'],
  'Kyyn.Runtime.PluginHost': [
    'Data.ByteString', 'Data.Text', 'Data.Text.Encoding', 'Kyyn.Plugin.Host', 'Kyyn.Runtime.Concurrent',
    'Kyyn.Runtime.Json', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.Transport', 'Kyyn.Types.Blob', 'Kyyn.Types.Evidence',
    'Kyyn.Types.Plugin', 'Kyyn.Types.PluginHost', 'Kyyn.Types.Program'],
  'Kyyn.Runtime.PluginRegistration': [
    'Agentic.Aeson', 'Data.Aeson', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Json', 'Kyyn.Types.Plugin'],
  'Kyyn.Runtime.Probability': [
    'Agentic.Contract', 'Agentic.Questions', 'Agentic.Schema', 'Agentic.Value', 'Data.Aeson', 'Data.Text',
    'Kyyn.Runtime.Json'],
  'Kyyn.Runtime.RecipeEntry': [
    'Agentic', 'Agentic.Aeson', 'Agentic.Describe', 'Agentic.Journal', 'Agentic.Runtime', 'Agentic.Wait',
    'Control.Monad.Trans.Except', 'Data.Aeson', 'Data.Aeson.Types', 'Data.List.NonEmpty', 'Data.Text',
    'Kyyn.Contract', 'Kyyn.Recipe', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry', 'Kyyn.Runtime.FlowJournal',
    'Kyyn.Runtime.Json', 'Kyyn.Runtime.ModelWire', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.AssertionQuery',
    'Kyyn.Runtime.Transport', 'Kyyn.Types.FlowJournal', 'Kyyn.Types.Guest', 'Kyyn.Types.Plugin', 'Kyyn.Types.Program',
    'Kyyn.Types.SchemaMetadata'],
  'Kyyn.Runtime.Sink': [
    'Kyyn.Runtime.Json', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.Transport', 'Kyyn.Types.Program', 'Kyyn.Types.Sink'],
  'Kyyn.Runtime.ToolEntry': [
    'Kyyn.Mandate',
    'Agentic.Aeson', 'Data.Aeson', 'Data.Text', 'Kyyn.Contract', 'Kyyn.Runtime.Contract', 'Kyyn.Runtime.Entry',
    'Kyyn.Runtime.Json', 'Kyyn.Runtime.Plugin', 'Kyyn.Runtime.Transport', 'Kyyn.Types.Evidence', 'Kyyn.Types.Guest',
    'Kyyn.Types.Plugin', 'Kyyn.Types.Program', 'Kyyn.Types.SchemaMetadata'],
  'Kyyn.Runtime.Transport': [
    'Control.Exception', 'Data.Aeson', 'Data.ByteString', 'Data.ByteString.Char8', 'Data.Text', 'Data.Text.Encoding',
    'Kyyn.Runtime.Json', 'System.IO'],
};

function hostPermitted(packageName, moduleName) {
  const rule = hostPackages[packageName];
  const base = name => pure.includes(name) || rule.modules.includes(name) || rule.layers.some(layer => name.startsWith(layer));
  const extra = packageName === 'kyyn-plumbing' ? plumbingPermitted(moduleName) : () => false;
  const native = name => !pure.includes(name) && !effects.includes(name) && !name.startsWith('Kyyn.');
  return name => {
    const owner = reserved.find(entry => entry.match(name));
    if (owner) return owner.importers.includes(moduleName);
    if (refused[moduleName]?.(name)) return false;
    if (lowered.includes(moduleName) && (native(name) || name.startsWith('Kyyn.Plumbing.Interpreter.'))) return false;
    const held = plumbingAuthority[moduleName];
    if (held && name.startsWith('Kyyn.Plumbing.Capability.') && !held.includes(name.slice(25))) return false;
    return base(name) || extra(name);
  };
}

export function checkImports(packageName, source) {
  const moduleName = /^module\s+([\w.]+)/m.exec(source)?.[1];
  let permitted;
  if (hostPackages[packageName]) permitted = hostPermitted(packageName, moduleName);
  else if (guestPackages[packageName]) {
    const names = (packageName === 'kyyn-runtime' && guestModules[moduleName]) || guestPackages[packageName];
    permitted = name => names.includes(name);
  } else throw new Error(`No import policy for ${packageName}`);
  return source.split('\n').filter(line => /^\s*import\b/.test(line)).flatMap(line => {
    const match = /^\s*import\s+(?:qualified\s+)?([A-Z][\w.]*)(?:\s|$)/.exec(line);
    if (!match) return ['unsupported import syntax; use a plain single-line module import'];
    if (!permitted(match[1])) return [match[1]];
    const nativeModule = packageName === 'kyyn' || (packageName === 'kyyn-plumbing-interpreters' && !lowered.includes(moduleName));
    if (hostPackages[packageName] && !nativeModule && mixed.includes(match[1])) {
      const form = /^\s*import\s+(qualified\s+)?[\w.]+(\s+qualified)?(?:\s+as\s+([\w.]+))?\s*(?:\((.*)\))?\s*$/.exec(uncommented(line));
      const listed = form?.[4]?.split(',').map(name => name.trim().replace(/\(\.\.\)$/, ''));
      const alias = form && (form[1] || form[2]) ? form[3] || match[1] : undefined;
      if (!form || (!listed && !alias)) return [`${match[1]}: import by name or qualified`];
      const used = listed || [...source.split('\n').map(uncommented).join('\n').matchAll(new RegExp(`\\b${alias.replaceAll('.', '\\.')}\\.([a-z_][\\w']*)`, 'g'))].map(use => use[1]);
      const io = used.find(name => ioName.test(name));
      if (io) return [`${match[1]}.${io}: IO is not available in this layer`];
    }
    if (moduleName === 'Kyyn.Porcelain.Validated' && match[1] === 'Kyyn.Porcelain.Validation.Types' &&
        line.trim() !== 'import Kyyn.Porcelain.Validation.Types (Validated, validatedValue)') {
      return ['Validated facade must import only the abstract type and accessor'];
    }
    // Below the native layer and the composition root, Effectful is imported
    // by name and never for IO.
    if ((['kyyn-plumbing', 'kyyn-porcelain', 'kyyn-porcelain-interpreters', 'kyyn-surfaces'].includes(packageName) || lowered.includes(moduleName)) && match[1] === 'Effectful') {
      const explicit = /^\s*import Effectful \((.*)\)\s*$/.exec(line);
      const names = explicit?.[1].split(',').map(name => name.trim());
      const pureNames = ['Effect', 'Eff', 'DispatchOf', 'Dispatch(..)', '(:>)',
        ...(['Kyyn.Porcelain.Protocol.ToolBroker', 'Kyyn.Porcelain.Protocol.PluginBroker', 'Kyyn.Plumbing.Interpreter.GuestExecution', 'Kyyn.Porcelain.Interpreter.FlowStore', 'Kyyn.Porcelain.Interpreter.FlowEvents'].includes(moduleName) ? ['raise'] : [])];
      if (!names || names.some(name => !pureNames.includes(name))) return ['Effectful: explicit API-only imports required'];
    }
    return [];
  });
}

function files(directory) {
  return fs.readdirSync(directory, { withFileTypes: true }).flatMap(entry => {
    const file = path.join(directory, entry.name);
    return entry.isDirectory() ? files(file) : file.endsWith('.hs') ? [file] : [];
  });
}

if (process.argv[1] && path.resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const root = process.argv[2] || process.cwd();
  const errors = [...Object.keys(hostPackages), ...Object.keys(guestPackages)].flatMap(pkg =>
    files(path.join(root, pkg === 'kyyn-types' ? 'shared' : ['kyyn-runtime', 'kyyn-sdk', 'kyyn-guest-build'].includes(pkg) ? 'guest' : 'host', pkg === 'kyyn-guest-build' ? 'kyyn-build' : pkg, 'src')).flatMap(file =>
      checkImports(pkg, fs.readFileSync(file, 'utf8')).map(name => `${file}: forbidden import ${name}`)));
  if (errors.length) {
    console.error(errors.join('\n'));
    process.exitCode = 1;
  } else console.log('Owned host/guest source imports match their import policy.');
}
