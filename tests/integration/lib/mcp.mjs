// One request at a time, checking all stdout including the EOF boundary.
import assert from 'node:assert/strict';
import { spawn } from 'node:child_process';
import { once } from 'node:events';
import { createInterface } from 'node:readline';

export async function withMcp(cli,cwd,env,options,test,serveOptions=[]) {
  const child = spawn(cli,['--json',...options,'mcp','serve',...serveOptions],{cwd,env,timeout:600000});
  const exit = once(child,'close');
  let stderr = '';
  child.stderr.on('data',data => stderr += data);
  const lines = createInterface({input:child.stdout})[Symbol.asyncIterator]();
  let id = 0;
  const send = body => child.stdin.write(JSON.stringify({jsonrpc:'2.0',...body})+'\n');
  async function request(method,params) {
    send({id:++id,method,params});
    const line = await lines.next();
    assert(!line.done,stderr);
    const reply = JSON.parse(line.value);
    assert.equal(reply.id,id,line.value);
    assert.equal(reply.jsonrpc,'2.0');
    assert(!reply.error,line.value);
    return reply.result;
  }
  async function call(name,args={},failure=false) {
    const reply = await request('tools/call',{name,arguments:args});
    assert.equal(Boolean(reply.isError),failure,JSON.stringify(reply));
    assert(!JSON.stringify(reply).includes('private-policy-failure'));
    if (failure) {
      assert(!reply.structuredContent);
      return reply.content;
    }
    assert.deepEqual(JSON.parse(reply.content[0].text),reply.structuredContent);
    return reply.structuredContent;
  }
  try {
    const init = await request('initialize',{protocolVersion:'2025-11-25',capabilities:{},
      clientInfo:{name:'kyyn-tests',version:'1'}});
    assert(init.capabilities.tools);
    send({method:'notifications/initialized'});
    const {tools} = await request('tools/list',{});
    assert.deepEqual(tools.map(t=>t.name).sort(),['attribute_list','attribute_show','kb_show',
      'projection_list','projection_show','query_execute','query_list','query_show','schema_list','schema_show',
      ...(serveOptions.includes('--allow-tool') ? ['tool_execute','tool_list','tool_show'] : [])]);
    for (const t of tools) {
      assert.equal(t.inputSchema.additionalProperties,false);
      assert.equal(t.annotations.readOnlyHint,t.name !== 'tool_execute');
    }
    await test(call);
    child.stdin.end();
    assert.equal((await exit)[0],0,stderr);
    assert((await lines.next()).done,'Unexpected output after EOF');
  } finally {
    child.kill();
    await exit;
  }
}
