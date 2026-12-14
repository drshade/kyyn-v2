// Install actual Graph source, discover contracts, accept configuration and check
// RSVP/Mail/Meetings/Files/Directory/blob payload discovery, shared delegated scope validation and missing-secret
// failures. No live provider requests.

import { declareSources } from './lib/evolution.mjs';
import assert from 'node:assert/strict';
import fs from 'node:fs';
import os from 'node:os';
import path from 'node:path';
import { spawnSync } from 'node:child_process';
import { fileURLToPath } from 'node:url';

const executable = path.resolve(process.argv[2]);
const repository = path.resolve(path.dirname(fileURLToPath(import.meta.url)), '../..');
const temporary = fs.mkdtempSync(path.join(os.tmpdir(), 'kyyn-graph-install-'));
const kb = path.join(temporary, 'kb');
const home = path.join(temporary, 'home');
fs.mkdirSync(home);
const env = { ...process.env, HOME: home, GIT_CONFIG_NOSYSTEM: '1', GIT_CONFIG_GLOBAL: path.join(home, '.gitconfig') };
function git(cwd, ...args) {
  const result = spawnSync('git', args, { cwd, env, encoding: 'utf8' });
  assert.equal(result.status, 0, result.stderr);
  return result.stdout.trim();
}
function cli(args, expected = 0) {
  const result = spawnSync(executable, ['--kb', kb, '--json', ...args], { cwd: temporary, env, encoding: 'utf8', timeout: 600000 });
  assert.equal(result.status, expected, JSON.stringify({ args, ...result }));
  return JSON.parse(result.stdout);
}
try {
  git(temporary, 'config', '--global', 'user.name', 'Graph fixture');
  git(temporary, 'config', '--global', 'user.email', 'fixture@example.invalid');
  const source = path.join(temporary, 'source');
  fs.cpSync(path.join(repository, 'plugins/microsoft-graph'), source, { recursive: true });
  git(source, 'init', '-qb', 'main');
  git(source, 'add', '.');
  git(source, '-c', 'commit.gpgsign=false', 'commit', '-qm', 'Graph fixture');
  cli(['kb', 'init']);
  const draft = cli(['evolution', 'new', 'graph']).result;
  cli(['plugin', 'install', '--evolution', draft.id, '--from', source]);
  const schema = cli(['plugin', 'connector', 'schema', 'show', 'microsoft-graph', '--evolution', draft.id]).result.schema;
  assert.match(schema, /ClientSecret/);
  assert.match(schema, /DeviceCode/);
  assert.match(schema, /Teams/);
  assert.match(schema, /respondentId/);
  assert(!schema.includes("userId"), "Meetings must derive its user scope from the credential");
  const configPath = path.join(draft.path, 'target/plugins/config/microsoft-graph.dhall');
  fs.mkdirSync(path.dirname(configPath), { recursive: true });
  fs.writeFileSync(configPath, `(let Auth = < ClientSecret : { tenant : Text, clientId : Text, secretKey : Text }
    | DeviceCode : { tenant : Text, clientId : Text, tokenKey : Text, scopes : List Text } >
    let Scope = < SiteLibrary : { site : Text, library : Text } | OneDrive : { user : Text } | SharedUrl : { url : Text } >
    let Connector = < Calendar : { auth : Auth, mailbox : Text, calendarId : Optional Text, sharedCalendar : Bool, windowStart : Text, windowEnd : Text }
      | Mail : { auth : Auth, mailbox : Text, folders : List < WellKnownFolder : Text | FolderPath : Text >, retentionDays : Integer }
      | Meetings : { auth : Auth, retentionDays : Integer }
      | Directory : { auth : Auth }
      | Teams : { auth : Auth, chatId : Text, respondentId : Text }
      | Files : { auth : Auth, scope : Scope, itemPath : Text, includeGlobs : List Text } >
    in [ { name = "test", binding = "calendar", connector = Connector.Calendar
      { auth = Auth.ClientSecret { tenant = "fixture", clientId = "fixture", secretKey = "missing-graph-secret" }
      , mailbox = "user@example.test", calendarId = None Text, sharedCalendar = False
      , windowStart = "2026-01-01T00:00:00Z", windowEnd = "2027-01-01T00:00:00Z" } }
      , { name = "sent", binding = "sentMail", connector = Connector.Mail
          { auth = Auth.ClientSecret { tenant = "fixture", clientId = "fixture", secretKey = "missing-graph-secret" }
          , mailbox = "user@example.test"
          , folders = [ < WellKnownFolder : Text | FolderPath : Text >.WellKnownFolder "sentitems" ]
          , retentionDays = +90 } }
      , { name = "meetings", binding = "meetingArtifacts", connector = Connector.Meetings
          { auth = Auth.ClientSecret { tenant = "fixture", clientId = "fixture", secretKey = "missing-graph-secret" }
          , retentionDays = +90 } }
      , { name = "directory", binding = "directory", connector = Connector.Directory
          { auth = Auth.ClientSecret { tenant = "fixture", clientId = "fixture", secretKey = "missing-graph-secret" } } }
      , { name = "teams", binding = "teams", connector = Connector.Teams
          { auth = Auth.DeviceCode { tenant = "fixture", clientId = "fixture", tokenKey = "missing-teams-secret", scopes = [ "Chat.Read", "ChatMessage.Send" ] }
          , chatId = "fixture-chat", respondentId = "fixture-person" } }
      , { name = "files", binding = "files", connector = Connector.Files
          { auth = Auth.ClientSecret { tenant = "fixture", clientId = "fixture", secretKey = "missing-graph-secret" }
          , scope = Scope.SiteLibrary { site = "site", library = "Documents" }
          , itemPath = "Reports", includeGlobs = [ "**/*.pdf" ] } } ]) : (${schema})`);
  declareSources(draft, 'Configure the connector', ['Add (PluginPackage "microsoft-graph")', 'Add (PluginConfiguration "microsoft-graph")']);
  cli(['evolution', 'check', draft.id]);
  cli(['evolution', 'ready', draft.id]);
  cli(['evolution', 'accept', draft.id]);
  const head = git(kb, 'rev-parse', 'HEAD');
  const configured = cli(['plugin', 'connector', 'list', 'microsoft-graph']).result.connectors;
  assert(configured.some(connector => connector.name === 'teams' && connector.type === 'Teams'));
  const descriptor = cli(['plugin', 'connector', 'show', 'microsoft-graph', 'test']).result;
  assert.equal(descriptor.fetchOptionsType, null);
  assert.equal(descriptor.reportType.trim(), "{}");
  const method = cli(['plugin', 'connector', 'method', 'show', 'microsoft-graph', 'test', 'event']).result;
  assert.match(method.resultType, /bodyPreview/);
  assert.match(method.resultType, /responseStatus\s*:\s*Optional/);
  assert.match(method.resultType, /\bstatus\s*:\s*Optional/);
  assert.match(method.resultType, /\bresponse\s*:\s*Text/);
  assert.match(method.resultType, /\btime\s*:\s*Optional Text/);
  const mail = cli(['plugin', 'connector', 'show', 'microsoft-graph', 'sent']).result;
  assert.equal(mail.reportType.trim(), "{}");
  assert.match(mail.fetchOptionsType, /since\s*:\s*Optional Text/);
  const mailMethod = cli(['plugin', 'connector', 'method', 'show', 'microsoft-graph', 'sent', 'message']).result;
  assert.match(mailMethod.resultType, /body\s*:\s*Text/);
  assert.match(mailMethod.resultType, /attachments/);
  assert.match(mailMethod.resultType, /sha256/);
  assert.match(mailMethod.resultType, /Link\s*:\s*Text/);
  for (const args of [['plugin', 'connector', 'login', 'microsoft-graph', 'test'], ['evidence', 'fetch', 'microsoft-graph', 'test']]) {
    const result = cli(args, 1);
    assert(result.diagnostics.some(d => d.message.includes('Missing secret missing-graph-secret')), JSON.stringify(result));
  }
  for (const args of [['plugin', 'connector', 'login', 'microsoft-graph', 'sent'], ['evidence', 'fetch', 'microsoft-graph', 'sent']]) {
    const result = cli(args, 1);
    assert(result.diagnostics.some(d => d.message.includes('Missing secret missing-graph-secret')), JSON.stringify(result));
  }
  const meetings = cli(['plugin', 'connector', 'show', 'microsoft-graph', 'meetings']).result;
  assert.match(meetings.fetchOptionsType, /since\s*:\s*Optional Text/);
  for (const field of ['since', 'until', 'scope', 'examinedUserIds', 'deniedRequests', 'unavailableUsers', 'skippedMeetings', 'coverageLimits']) {
    assert(meetings.reportType.includes(field), meetings.reportType);
  }
  assert(!meetings.reportType.includes('lastSuccessfulFetch'));
  const transcript = cli(['plugin', 'connector', 'method', 'show', 'microsoft-graph', 'meetings', 'transcript']).result;
  assert.equal(transcript.inputType.trim(), 'Text');
  assert.equal(transcript.resultType.trim(), 'Text');
  const artifact = cli(['plugin', 'connector', 'method', 'show', 'microsoft-graph', 'meetings', 'artifact']).result;
  for (const field of ['Transcript', 'Attendance', 'created', 'started', 'ended', 'attendanceIntervals', 'identity', 'sha256']) {
    assert(artifact.resultType.includes(field), artifact.resultType);
  }
  for (const args of [['plugin', 'connector', 'login', 'microsoft-graph', 'meetings'], ['evidence', 'fetch', 'microsoft-graph', 'meetings']]) {
    const result = cli(args, 1);
    assert(result.diagnostics.some(d => d.message.includes('Missing secret missing-graph-secret')), JSON.stringify(result));
  }
  const files = cli(['plugin', 'connector', 'show', 'microsoft-graph', 'files']).result;
  assert.equal(files.fetchOptionsType, null);
  const fileMethod = cli(['plugin', 'connector', 'method', 'show', 'microsoft-graph', 'files', 'file']).result;
  for (const field of ['name', 'path', 'webUrl', 'mediaType', 'size', 'modified', 'modifiedBy', 'cTag', 'content', 'sha256']) {
    assert(fileMethod.resultType.includes(field), fileMethod.resultType);
  }
  for (const operation of [['plugin', 'connector', 'login'], ['evidence', 'fetch']]) {
    const result = cli([...operation, 'microsoft-graph', 'files'], 1);
    assert(result.diagnostics.some(d => d.message.includes('Missing secret missing-graph-secret')));
  }
  const directory = cli(['plugin', 'connector', 'show', 'microsoft-graph', 'directory']).result;
  assert.equal(directory.fetchOptionsType, null);
  assert.equal(directory.reportType, null);
  const directoryMethod = cli(['plugin', 'connector', 'method', 'show', 'microsoft-graph', 'directory', 'directory']).result;
  for (const field of ['users', 'displayName', 'givenName', 'surname', 'mail', 'userPrincipalName', 'accountEnabled', 'userType']) {
    assert(directoryMethod.resultType.includes(field), directoryMethod.resultType);
  }
  for (const operation of [['plugin', 'connector', 'login'], ['evidence', 'fetch']]) {
    const result = cli([...operation, 'microsoft-graph', 'directory'], 1);
    assert(result.diagnostics.some(d => d.message.includes('Missing secret missing-graph-secret')));
  }
  const delegated = cli(['evolution', 'new', 'delegated-scopes']).result;
  const delegatedPath = path.join(delegated.path, 'target/plugins/config/microsoft-graph.dhall');
  const applicationConfig = fs.readFileSync(delegatedPath, 'utf8');
  function delegatedConfig(scopes) {
    return applicationConfig.replace(
      'Auth.ClientSecret { tenant = "fixture", clientId = "fixture", secretKey = "missing-graph-secret" }',
      `Auth.DeviceCode { tenant = "fixture", clientId = "fixture", tokenKey = "missing-graph-secret", scopes = ${scopes} }`
    ).replace('sharedCalendar = False', 'sharedCalendar = True');
  }
  fs.writeFileSync(delegatedPath, delegatedConfig('[ "Calendars.Read", "Mail.Read" ]'));
  declareSources(delegated, 'Configure delegated scopes', ['Modify (PluginConfiguration "microsoft-graph")']);
  const missingScope = cli(['evolution', 'check', delegated.id], 1);
  assert.match(JSON.stringify(missingScope), /Calendars.Read.Shared/);
  fs.writeFileSync(delegatedPath, delegatedConfig('[ "https://graph.microsoft.com/Calendars.Read.Shared", "Mail.Read" ]'));
  cli(['evolution', 'check', delegated.id]);
  fs.writeFileSync(delegatedPath, delegatedConfig('[ "https://graph.microsoft.com/calendars.readwrite.shared" ]'));
  cli(['evolution', 'check', delegated.id]);
  fs.writeFileSync(delegatedPath, delegatedConfig('[ "Calendars.Read.Shared" ]').replace('sharedCalendar = True', 'sharedCalendar = False'));
  cli(['evolution', 'check', delegated.id]);
  const meetingConfig = applicationConfig.replace(/(connector = Connector.Meetings[\s\S]*?retentionDays = )\+90/, '$1-1');
  fs.writeFileSync(delegatedPath, meetingConfig);
  assert.match(JSON.stringify(cli(['evolution', 'check', delegated.id], 1)), /retentionDays must be nonnegative/);
  const meetingAuth = 'Auth.ClientSecret { tenant = "fixture", clientId = "fixture", secretKey = "missing-graph-secret" }\n          , retentionDays';
  function meetingScopes(scopes) {
    return applicationConfig.replace(meetingAuth,
      `Auth.DeviceCode { tenant = "fixture", clientId = "fixture", tokenKey = "missing-graph-secret", scopes = ${scopes} }\n          , retentionDays`);
  }
  fs.writeFileSync(delegatedPath, meetingScopes('[ "Calendars.Read" ]'));
  assert.match(JSON.stringify(cli(['evolution', 'check', delegated.id], 1)), /OnlineMeetingTranscript.Read.All/);
  fs.writeFileSync(delegatedPath, meetingScopes('[ "Calendars.Read", "OnlineMeetings.Read", "OnlineMeetingTranscript.Read.All", "OnlineMeetingArtifact.Read.All" ]'));
  cli(['evolution', 'check', delegated.id]);
  fs.writeFileSync(delegatedPath, applicationConfig.replace('itemPath = "Reports"', 'itemPath = "../Reports"'));
  assert.match(JSON.stringify(cli(['evolution', 'check', delegated.id], 1)), /relative slash-separated/);
  for (const scope of ['Scope.OneDrive { user = "me" }', 'Scope.SharedUrl { url = "https://example.sharepoint.com/:f:/share" }']) {
    fs.writeFileSync(delegatedPath, applicationConfig.replace('Scope.SiteLibrary { site = "site", library = "Documents" }', scope));
    cli(['evolution', 'check', delegated.id]);
  }
  for (const [scope, status] of [['User.ReadBasic.All', 1], ['User.Read.All', 0]]) {
    fs.writeFileSync(delegatedPath, applicationConfig.replace(
      /(connector = Connector.Directory\s*\{ auth = )Auth.ClientSecret \{[^}]*\}/,
      `$1Auth.DeviceCode { tenant = "fixture", clientId = "fixture", tokenKey = "missing-graph-secret", scopes = [ "${scope}" ] }`));
    const checked = cli(['evolution', 'check', delegated.id], status);
    if (status) assert.match(JSON.stringify(checked), /Directory requires User.Read.All/);
  }
  assert.equal(git(kb, 'rev-parse', 'HEAD'), head);
  console.log('Installed Graph plugin: schema, validation, acceptance, method discovery and missing-secret paths passed (no provider calls).');
} finally {
  fs.rmSync(temporary, { recursive: true, force: true });
}
