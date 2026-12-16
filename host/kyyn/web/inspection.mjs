// Agentic's Mermaid renderer emits quoted nodes and subgraphs with stable IDs.
// Keep its topology, but move full labels out of the diagram into step details.
export function compactFlow(source) {
  const steps = [];
  const diagram = source.replace(/^(\s*(?:subgraph )?)([A-Za-z_][A-Za-z_0-9]*)(\(\["|\[\/"|\["|\{")([\s\S]*?)("\]\)|"\/\]|"\]|"\})$/gm,
    (_, prefix, id, opening, label, closing) => {
      const text = label.replaceAll('<br/>', '\n').replaceAll('#quot;', '"');
      const lines = text.split('\n');
      const title = lines.slice(0, 2).join(' · ');
      const short = title.length > 100 ? title.slice(0, 97) + '…' : title;
      steps.push({id, title: short, text});
      // Encode label characters so quotes, markup and Mermaid punctuation are text.
      const encoded = [...short].map(c => `#${c.codePointAt(0)};`).join('');
      return prefix + id + opening + encoded + closing;
    });
  return {diagram, steps};
}

function element(tag, text, className) {
  const node = document.createElement(tag);
  if (text !== undefined) node.textContent = text;
  if (className) node.className = className;
  return node;
}

async function loadDiagramRenderer() {
  await new Promise((resolve, reject) => {
    const script = element('script');
    script.src = '/_inspection/vendor/mermaid.js';
    script.onload = resolve;
    script.onerror = reject;
    document.head.append(script);
  });
  mermaid.initialize({startOnLoad: false, securityLevel: 'strict',
    suppressErrorRendering: true, flowchart: {htmlLabels: true, useMaxWidth: false}});
}

async function showFlow(source, container) {
  const {diagram, steps} = compactFlow(source.textContent);
  const viewport = element('div', undefined, 'flow-viewport');
  const toolbar = element('div', undefined, 'flow-toolbar');
  const list = element('section');
  list.append(element('h3', 'Steps'));
  const details = new Map();
  for (const step of steps) {
    const detail = element('details', undefined, 'flow-step');
    detail.id = 'step-' + step.id;
    detail.append(element('summary', step.title), element('pre', step.text));
    list.append(detail);
    details.set(step.id, detail);
  }
  container.append(toolbar, viewport, list);
  const status = element('p', 'Loading diagram…');
  viewport.append(status);
  try {
    await loadDiagramRenderer();
    const {svg} = await mermaid.render('recipe-diagram', diagram);
    viewport.innerHTML = svg;
    const drawing = viewport.querySelector('svg');
    const bounds = drawing.viewBox.baseVal;
    let scale = 1;
    const resize = () => {
      drawing.style.width = bounds.width * scale + 'px';
      drawing.style.height = bounds.height * scale + 'px';
    };
    const fit = () => {
      scale = Math.min(1, (viewport.clientWidth - 8) / bounds.width, window.innerHeight * .6 / bounds.height);
      resize();
    };
    for (const [label, action] of [
      ['Fit', fit], ['Zoom in', () => {scale = Math.min(4, scale * 1.4); resize();}],
      ['Zoom out', () => {scale = Math.max(.05, scale / 1.4); resize();}]
    ]) {
      const button = element('button', label);
      button.type = 'button'; button.addEventListener('click', action); toolbar.append(button);
    }
    for (const node of drawing.querySelectorAll('.node, .cluster')) {
      const localId = node.id.replace(/^recipe-diagram-/, '');
      const id = node.classList.contains('cluster') ? localId : localId.replace(/^flowchart-/, '').replace(/-\d+$/, '');
      const detail = details.get(id);
      if (!detail) continue;
      node.setAttribute('tabindex', '0'); node.setAttribute('role', 'button');
      node.setAttribute('aria-label', detail.querySelector('summary').textContent);
      const select = event => {
        event.stopPropagation();
        detail.open = true;
        detail.scrollIntoView({block: 'nearest'});
        detail.querySelector('summary').focus();
      };
      node.addEventListener('click', select);
      node.addEventListener('keydown', event => {
        if (event.key === 'Enter' || event.key === ' ') {event.preventDefault(); select(event);}
      });
    }
    scale = Math.min(1, (viewport.clientWidth - 8) / bounds.width);
    resize();
    document.querySelector('#flow-source').open = false;
  } catch {
    viewport.replaceChildren(element('p', 'Diagram unavailable.'));
    document.querySelector('#flow-source').open = true;
  }
}

// Even 40 distinct endpoints and 20 paths of 64 encoded code points
// fit comfortably below Mermaid's 50,000-character input limit.
const pageSize = 20;
export function neighbourhood(edges, expanded, offset = 0) {
  const all = edges.filter(([from,,,to]) => expanded.has(from) || expanded.has(to));
  const links = all.slice(offset, offset + pageSize);
  const nodes = new Map();
  for (const [from, source, ,to, target, present] of links) {
    nodes.set(from, {url: source, present: true});
    nodes.set(to, {url: target, present});
  }
  return {links, nodes, total: all.length};
}

async function showGraph(container, edges) {
  const focus = container.dataset.focus;
  const expanded = new Set([focus]);
  if (!neighbourhood(edges, expanded).links.length) return;
  const drawing = element('div');
  const controls = element('div');
  container.append(element('p', 'Expand a connected entity to see its other links.'), controls, drawing);
  // Only generated IDs and encoded text enter Mermaid syntax.
  const label = text => {
    const chars = [...text];
    if (chars.length > 64) chars.splice(30, chars.length - 63, '…');
    return chars.map(c => '#' + c.codePointAt(0) + ';').join('');
  };
  let offset = 0;
  async function draw() {
    const {links, nodes, total} = neighbourhood(edges, expanded, offset);
    const ids = new Map([...nodes.keys()].map((key,i) => [key, 'v' + i]));
    const lines = ['flowchart LR'];
    controls.replaceChildren();
    if (total > pageSize) {
      const status = element('div', 'Links ' + (offset+1) + '–' + (offset+links.length) + ' of ' + total + ' ');
      status.style.width = '100%';
      for (const [title, next] of [['Previous',offset-pageSize], ['Next',offset+pageSize]]) {
        const button = element('button', title);
        button.disabled = next < 0 || next >= total;
        button.onclick = () => { offset = next; draw(); };
        status.append(button);
      }
      controls.append(status);
    }
    for (const [key, {url, present}] of nodes) {
      const id = ids.get(key);
      lines.push(id + '["' + label(key + (present ? '' : ' (absent)')) + '"]');
      const entry = element('span');
      const link = element('a', key);
      link.href = url;
      entry.append(link);
      if (!expanded.has(key) && edges.some(([a,,,b]) =>
        (a === key || b === key) && !expanded.has(a) && !expanded.has(b))) {
        const button = element('button', 'Expand');
        button.setAttribute('aria-label', 'Expand ' + key);
        button.onclick = () => {
          const first = edges.find(edge => (edge[0] === key || edge[3] === key) &&
            !expanded.has(edge[0]) && !expanded.has(edge[3]));
          expanded.add(key);
          const index = edges.filter(([a,,,b]) => expanded.has(a) || expanded.has(b)).indexOf(first);
          offset = Math.floor(index / pageSize) * pageSize;
          draw();
        };
        entry.append(' ', button);
      }
      controls.append(entry);
    }
    for (const [a,,path,b] of links) lines.push(ids.get(a) + ' -->|"' + label(path) + '"| ' + ids.get(b));
    if (ids.has(focus)) lines.push('style ' + ids.get(focus) + ' fill:#d6efeb,stroke:#167166,stroke-width:2px');
    try {
      const {svg} = await mermaid.render('entity-diagram', lines.join('\n'));
      drawing.innerHTML = svg;
    } catch {
      drawing.textContent = 'Diagram unavailable. Follow the links below.';
    }
  }
  controls.style.cssText = 'display:flex;flex-wrap:wrap;gap:1rem;margin-bottom:1rem';
  try {
    await loadDiagramRenderer();
    await draw();
  } catch {
    drawing.textContent = 'Diagram unavailable. Follow the links below.';
  }
}

if (typeof document !== 'undefined') {
  const search = document.querySelector('#entity-search');
  if (search) {
    search.hidden = false;
    const subjects = [...document.querySelectorAll('#subjects tr')].map(row =>
      [row, [...row.cells].map(cell => cell.textContent).join(' ').toLowerCase()]);
    search.oninput = () => {
      const term = search.value.trim().toLowerCase();
      let count = 0;
      for (const [row, text] of subjects) {
        row.hidden = !text.includes(term);
        if (!row.hidden) count++;
      }
      document.querySelector('#entity-count').textContent = count + ' of ' + subjects.length + ' entities';
    };
  }
  const graph = document.querySelector('#graph');
  if (graph) showGraph(graph, JSON.parse(document.querySelector('#graph-data').textContent));
  const source = document.querySelector('#flow-mermaid');
  const container = document.querySelector('#recipe-flow');
  if (source && container) showFlow(source, container);
}
