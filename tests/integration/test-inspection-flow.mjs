// Entity graph expansion and web-only compaction of agentic Mermaid labels: preserve topology/full text,
// compact multiline prompts and keep punctuation/markup/directives inside labels.
import assert from 'node:assert/strict';
import {compactFlow, neighbourhood} from '../../host/kyyn/web/inspection.mjs';
const label = 'draft @Text<br/>Named step<br/>#quot;Read <script>alert(1)</script> & `code` [brackets]\nclick n1 call evil()\n' + 'Long prompt '.repeat(100) + '#quot;';
const input = `flowchart TD\n  input(["input"])\n  subgraph n0["Group<br/>Description"]\n    n1["${label}"]\n    n2[/"tool lookup"/]\n  end\n  input --> n1\n  n1 -.- n2\n`;
const result = compactFlow(input);
assert.equal(result.steps.length,4);
assert.equal(result.steps[2].text,label.replaceAll('<br/>','\n').replaceAll('#quot;','"'));
assert(result.diagram.endsWith('  input --> n1\n  n1 -.- n2\n'));
assert(!result.diagram.includes('<script>'));
assert(!result.diagram.includes('click n1'));
assert(!result.diagram.includes('Long prompt'));
assert.equal(result.steps[2].title,'draft @Text · Named step');
assert(compactFlow('flowchart TD\n  n1["'+'x'.repeat(200)+'"]\n').steps[0].title.length <= 100);
assert.equal(compactFlow('flowchart TD\n  input --> output\n').diagram,'flowchart TD\n  input --> output\n');
const addressed = input.replaceAll('n0', 'n_flow_seq_0').replaceAll('n1', 'n_flow_seq_1_note_0').replaceAll('n2', 'n_flow_seq_2_call_0');
const compact = compactFlow(addressed);
assert.equal(compact.steps[2].id, 'n_flow_seq_1_note_0');
assert.equal(compact.steps[2].text, result.steps[2].text.replaceAll('n1', 'n_flow_seq_1_note_0'));
assert.equal(compact.diagram, result.diagram.replaceAll('n0', 'n_flow_seq_0').replaceAll('n1', 'n_flow_seq_1_note_0').replaceAll('n2', 'n_flow_seq_2_call_0'));
console.log('Inspection flow compaction passed.');

const decision = compactFlow('flowchart TD\n  n_flow_choose_0{"' + 'Long decision '.repeat(100) + '"}\n');
assert.equal(decision.steps.length, 1);
assert(decision.steps[0].title.length <= 100);
assert(decision.diagram.includes('n_flow_choose_0{'));
assert.equal(decision.steps[0].text, 'Long decision '.repeat(100));

const links = [
  ['a','/a','owner','b','/b',true],
  ['a','/a','other[0]','b','/b',true],
  ['b','/b','peer','a','/a',true],
  ['a','/a','self','a','/a',true],
  ['b','/b','manager','c','/c',false]
];
const local = neighbourhood(links, new Set(['a']));
assert.equal(local.nodes.size, 2);
assert.deepEqual(local.links, links.slice(0,4));
const expanded = neighbourhood(links, new Set(['a','b']));
assert.deepEqual(expanded.links, links);
assert.equal(expanded.nodes.get('c').present, false);
assert.deepEqual(neighbourhood(links, new Set(['c'])).links, links.slice(-1));

const hub = Array.from({length: 605}, (_,i) => [String(i),'/'+i,'parent','hub','/hub',true]);
const first = neighbourhood(hub, new Set(['hub']));
assert.equal(first.total, 605);
assert.equal(first.links.length, 20);
assert.equal(first.nodes.size, 21);
assert.deepEqual(neighbourhood(hub, new Set(['hub']), 600).links, hub.slice(600));
