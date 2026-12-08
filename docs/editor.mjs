const toolNames = ['adder', 'read_file', 'write_file', 'ls', 'python_run'];
const directoryFields = [
  ['쓰기 디렉터리', 'writable_directory'],
  ['목록 조회 디렉터리', 'listing_directory'],
  ['실행 디렉터리', 'executable_directory'],
];
const inputType = kind => kind === 'model' || kind === 'directory' ? kind : 'tool';
const portTypeLabel = { model: '모델', tool: '도구', directory: '디렉터리 설정' };
const defaultModel = {
  endpoint: 'https://generativelanguage.googleapis.com/v1beta/openai/chat/completions',
  model: 'gemini-3.5-flash-lite',
};

export function connectionError(nodes, edges, from, to) {
  const source = nodes.find(node => node.id === from);
  const target = nodes.find(node => node.id === to);
  if (source?.kind !== 'agent' || !target) return '에이전트에서 연결을 시작하세요.';
  if (from === to) return '에이전트는 자신을 호출할 수 없어요.';
  if (edges.some(edge => edge.from === from && edge.to === to)) return '이미 연결되어 있어요.';
  if (['model', 'directory'].includes(target.kind) &&
      edges.some(edge => edge.from === from && nodes.some(node => node.id === edge.to && node.kind === target.kind))) {
    return target.kind === 'model' ? '에이전트에는 모델을 하나만 연결할 수 있어요.'
      : '에이전트에는 디렉터리 설정을 하나만 연결할 수 있어요.';
  }
  if (target.kind === 'agent') {
    const isAgent = id => nodes.some(node => node.id === id && node.kind === 'agent');
    if (edges.some(edge => edge.to === from || (edge.from === to && isAgent(edge.to)))) {
      return '다른 에이전트를 도구로 호출하는 연결은 한 단계만 가능해요.';
    }
  }
  return null;
}

export function toCoreConfig(nodes, edges, entryId) {
  const byId = new Map(nodes.map(node => [node.id, node]));
  const callName = id => `call_${id}`;
  const unique = names => [...new Set(names)];
  const agents = nodes.filter(node => node.kind === 'agent');
  const models = nodes.filter(node => node.kind === 'model');
  for (const group of [agents, models]) {
    const names = group.map(node => node.name.trim());
    if (names.includes('') || unique(names).length !== names.length) throw new Error('에이전트와 모델 ID는 비워 두거나 같은 종류 안에서 중복할 수 없어요.');
  }
  const targetIds = unique(edges.filter(edge => byId.get(edge.to).kind === 'agent').map(edge => edge.to));
  return {
    entry_agent: agents.find(node => node.id === entryId)?.name.trim() ?? '',
    models: models.map(node => ({ id: node.name.trim(), endpoint: (node.endpoint ?? '').trim(), model: (node.model ?? '').trim() })),
    tools: unique(nodes.filter(node => node.kind === 'tool').map(node => node.name)),
    agents: agents.map(node => {
      const targets = edges.filter(edge => edge.from === node.id).map(edge => byId.get(edge.to));
      const model = targets.find(target => target.kind === 'model');
      const directory = targets.find(target => target.kind === 'directory');
      const agent = { name: node.name.trim(), model_id: model?.name.trim() ?? '',
        system_prompt: node.system_prompt ?? '', allowed_tools: unique(targets
          .filter(target => target.kind === 'tool' || target.kind === 'agent')
          .map(target => target.kind === 'tool' ? target.name : callName(target.id))) };
      if (directory) {
        agent.working_directory = '.';
        for (const [, field] of directoryFields) {
          if (directory[field]?.trim()) agent[field] = directory[field].trim();
        }
      }
      if (directory?.readable_paths?.trim()) {
        let paths;
        try { paths = JSON.parse(directory.readable_paths); } catch { /* handled below */ }
        if (!paths || typeof paths !== 'object' || Array.isArray(paths) ||
            Object.values(paths).some(level => !['public', 'private', 'secret'].includes(level))) {
          throw new Error(`${directory.name}: 읽기 경로는 {"경로": "public|private|secret"} 형태로 입력하세요.`);
        }
        agent.readable_paths = paths;
      }
      return agent;
    }),
    chat_tools: targetIds.map(id => {
      const node = byId.get(id);
      return { name: callName(id), description: node.description.trim() || `${node.name.trim()} 에이전트 호출`,
        agent: node.name.trim(), system_prompt: node.system_prompt };
    }),
  };
}

export function portConnectionError(nodes, edges, from, to) {
  if (from?.direction !== 'out' || to?.direction !== 'in') return '출력 점에서 입력 점으로 연결하세요.';
  if (from.portType !== to.portType) return '같은 색상의 점끼리만 연결할 수 있어요.';
  return connectionError(nodes, edges, from.nodeId, to.nodeId);
}

export function createDefaultGraph() {
  const node = (id, kind, x, y, props = {}) => ({ id, kind, name: id, x, y, ...props });
  const nodes = [
    node('main', 'agent', 32, 202, {
      description: 'Main chat agent',
      system_prompt: 'Answer the user directly and use adder for arithmetic. Delegate file requests to call_writer and Python checks to call_tester. If the user wants a Python check written and run, first ask call_writer to create files/check.py, then ask call_tester to run it after the write succeeds. Summarize what actually happened.',
    }),
    node('tester', 'agent', 244, 72, {
      description: 'Run the prepared files/check.py in the sandbox and report its exit code and output. Does not write files.',
      system_prompt: 'Run files/check.py with python_run and report the actual exit status and output. Never claim a check passed without an exit code of zero. If the file is missing, report that it must be prepared by the writer.',
    }),
    node('writer', 'agent', 244, 371, {
      description: 'Create and replace files in files/, list that directory, and read the allowed files. Does not execute code.',
      system_prompt: 'Use your file tools to handle the requested task. For the default Python check, write the complete standard-library-only script to files/check.py. Report the path and write result; do not claim to have executed the script.',
    }),
    node('public_model', 'model', 456, 16, defaultModel),
    node('adder', 'tool', 244, 239),
    node('python_run', 'tool', 456, 232),
    node('read_file', 'tool', 456, 342),
    node('write_file', 'tool', 456, 452),
    node('ls', 'tool', 668, 342),
    node('tester_directory', 'directory', 668, 232, {
      name: 'tester 경로', executable_directory: 'files', readable_paths: '{"files/check.py":"public"}',
    }),
    node('writer_directory', 'directory', 668, 452, {
      name: 'writer 경로', writable_directory: 'files', listing_directory: 'files',
      readable_paths: '{"welcome.txt":"public","files/check.py":"public"}',
    }),
  ];
  const links = [
    ['main', 'public_model'], ['main', 'adder'], ['main', 'tester'], ['main', 'writer'],
    ['tester', 'public_model'], ['tester', 'python_run'], ['tester', 'tester_directory'],
    ['writer', 'public_model'], ['writer', 'read_file'], ['writer', 'write_file'], ['writer', 'ls'], ['writer', 'writer_directory'],
  ];
  return { nodes, edges: links.map(([from, to]) => ({ from, to })), entryId: 'main' };
}

export function initEditor({ onApply }) {
  const byId = id => document.getElementById(id);
  const editor = byId('workflow-editor');
  const canvas = byId('editor-canvas');
  const cards = byId('editor-nodes');
  const wires = byId('editor-wires');
  const preview = byId('editor-wire-preview');
  const inspector = byId('editor-inspector');
  const status = byId('editor-status');
  const json = byId('editor-json');
  const entry = byId('entry-agent');
  const applyStatus = byId('apply-status');
  const catalog = [{ kind: 'agent', name: '채팅 에이전트' }, { kind: 'model', name: '모델' },
    ...toolNames.map(name => ({ kind: 'tool', name })), { kind: 'directory', name: '디렉터리 설정' }];
  const titles = { agent: 'AGENT', model: 'MODEL', tool: 'TOOL', directory: 'DIRECTORY CONFIG' };
  const { nodes, edges: defaultEdges, entryId } = createDefaultGraph();
  const modelKeys = new Map();
  const toolInfo = { adder: '정수 덧셈', read_file: '허용된 텍스트 읽기', write_file: '텍스트 파일 생성 · 교체',
    ls: '디렉터리 목록', python_run: 'Python 실행' };
  let edges = defaultEdges;
  let serial = 0;
  let selected = entryId;
  let source;
  let gesture;
  const find = id => nodes.find(node => node.id === id);
  const setStatus = (text = '') => { status.textContent = text; };
  const make = (tag, text) => {
    const element = document.createElement(tag);
    if (text !== undefined) element.textContent = text;
    return element;
  };
  const button = (text, click) => {
    const element = make('button', text);
    element.type = 'button';
    element.addEventListener('click', click);
    return element;
  };
  function addNode(item, x, y) {
    const id = `${item.kind}_${++serial}`;
    const node = { id, kind: item.kind, name: item.kind === 'tool' ? item.name : id, x, y };
    if (item.kind === 'model') Object.assign(node, defaultModel);
    if (item.kind === 'agent') Object.assign(node, { description: '', system_prompt: '' });
    if (item.kind === 'directory') Object.assign(node, {
      name: `디렉터리 설정 ${serial}`, readable_paths: '{"welcome.txt":"public","scripts/hello.py":"public"}',
    });
    nodes.push(node);
    return node;
  }

  const config = () => toCoreConfig(nodes, edges, entry.value);
  function refreshEntry(preferred = entry.value || entryId) {
    const agents = nodes.filter(node => node.kind === 'agent');
    entry.replaceChildren(...agents.map(node => new Option(node.name, node.id)));
    if (agents.some(node => node.id === preferred)) entry.value = preferred;
  }
  function refreshJson() {
    try {
      json.textContent = JSON.stringify(config(), null, 2);
      json.classList.remove('invalid');
    } catch (error) {
      json.textContent = error.message;
      json.classList.add('invalid');
    }
  }
  const portFor = ({ nodeId, direction, portType }) => cards.querySelector(
    `.editor-port[data-node-id="${nodeId}"][data-direction="${direction}"][data-port-type="${portType}"]`);
  function point(clientX, clientY) {
    const bounds = canvas.getBoundingClientRect();
    return [clientX - bounds.left, clientY - bounds.top];
  }
  function portPoint(port) {
    const { left, top, width, height } = port.getBoundingClientRect();
    return point(left + width / 2, top + height / 2);
  }
  function curve([x1, y1], [x2, y2]) {
    const bend = Math.max(28, Math.abs(x2 - x1) / 2);
    return `M ${x1} ${y1} C ${x1 + bend} ${y1}, ${x2 - bend} ${y2}, ${x2} ${y2}`;
  }
  function drawWires() {
    const ns = 'http://www.w3.org/2000/svg';
    const paths = edges.map(({ from, to }) => {
      const portType = inputType(find(to).kind);
      const output = portFor({ nodeId: from, direction: 'out', portType });
      const input = portFor({ nodeId: to, direction: 'in', portType });
      const path = document.createElementNS(ns, 'path');
      path.setAttribute('class', 'wire editor-wire');
      path.dataset.portType = portType;
      path.setAttribute('d', curve(portPoint(output), portPoint(input)));
      path.setAttribute('marker-end', `url(#editor-arrow-${portType})`);
      return path;
    });
    wires.replaceChildren(...paths);
  }
  function highlightPorts() {
    const sourcePort = source && portFor(source);
    for (const port of cards.querySelectorAll('.editor-port')) {
      const active = port === sourcePort;
      port.classList.toggle('is-source', Boolean(active));
      port.classList.toggle('is-target', Boolean(source && !portConnectionError(nodes, edges, source, port.dataset)));
      if (port.dataset.direction === 'out') port.setAttribute('aria-pressed', String(Boolean(active)));
    }
  }
  function clearConnection() {
    source = gesture = undefined;
    preview.removeAttribute('d');
    highlightPorts();
  }
  function finishConnection(target) {
    const from = source;
    const error = portConnectionError(nodes, edges, from, target);
    clearConnection();
    if (error) { setStatus(error); return; }
    edges.push({ from: from.nodeId, to: target.nodeId });
    setStatus(`${find(from.nodeId).name} → ${find(target.nodeId).name} 연결됨`);
    selected = target.nodeId;
    render();
    portFor(target)?.focus({ preventScroll: true });
  }
  function createPort(node, direction, portType) {
    const label = `${node.name}: ${portTypeLabel[portType]} ${direction === 'out' ? '출력' : '입력'}`;
    let dragged = false;
    const port = button('', event => {
      event.stopPropagation();
      if (dragged && event.detail > 0) { dragged = false; return; }
      if (direction === 'in') {
        if (source) finishConnection(port.dataset);
        else setStatus('먼저 연결을 시작할 출력 점을 선택하세요.');
      } else if (source && portFor(source) === port) {
        clearConnection();
        setStatus();
      } else {
        source = port.dataset;
        setStatus();
        highlightPorts();
      }
    });
    port.className = 'editor-port';
    Object.assign(port.dataset, { nodeId: node.id, direction, portType });
    port.title = label;
    port.setAttribute('aria-label', label);
    if (direction === 'out') {
      port.addEventListener('pointerdown', event => {
        if (event.button !== 0 || gesture) return;
        dragged = false;
        gesture = { id: event.pointerId, x: event.clientX, y: event.clientY };
        port.setPointerCapture(event.pointerId);
      });
      port.addEventListener('pointermove', event => {
        if (gesture?.id !== event.pointerId) return;
        if (!dragged) {
          if (Math.hypot(event.clientX - gesture.x, event.clientY - gesture.y) < 4) return;
          dragged = true;
          source = port.dataset;
          preview.dataset.portType = portType;
          setStatus();
          highlightPorts();
        }
        preview.setAttribute('d', curve(portPoint(port), point(event.clientX, event.clientY)));
      });
      port.addEventListener('pointerup', event => {
        if (gesture?.id !== event.pointerId) return;
        gesture = undefined;
        if (!dragged) return;
        const target = document.elementFromPoint(event.clientX, event.clientY)?.closest('.editor-port');
        finishConnection(target?.dataset);
      });
      const cancel = event => {
        if (gesture?.id === event.pointerId) { clearConnection(); setStatus(); }
      };
      port.addEventListener('pointercancel', cancel);
      port.addEventListener('lostpointercapture', cancel);
    }
    return port;
  }
  function activate(id) {
    selected = id;
    render();
    cards.querySelector(`[data-editor-id="${id}"]`)?.focus({ preventScroll: true });
  }
  function renderInline(card, node) {
    const fields = make('div');
    fields.className = 'node-fields';
    const field = (title, value, type, update, placeholder = '') => {
      const label = make('label', title);
      const input = make(type === 'textarea' ? 'textarea' : 'input');
      if (type === 'textarea') input.rows = 3;
      else input.type = type;
      if (type === 'password') input.autocomplete = 'off';
      input.value = value ?? '';
      input.placeholder = placeholder;
      input.addEventListener('input', () => { update(input.value); refreshJson(); });
      label.append(input);
      fields.append(label);
    };
    if (node.kind === 'model') {
      field('HTTPS 엔드포인트', node.endpoint, 'url', value => { node.endpoint = value; }, 'https://…/v1/chat/completions');
      field('모델 이름', node.model, 'text', value => { node.model = value; });
      field('Bearer API 키', modelKeys.get(node.id), 'password', value => { modelKeys.set(node.id, value); });
    } else if (node.kind === 'agent') {
      field('시스템 프롬프트', node.system_prompt, 'textarea', value => { node.system_prompt = value; });
    } else if (node.kind === 'tool') {
      card.append(make('p', toolInfo[node.name]));
    } else {
      const info = make('p', directoryInfo(node));
      info.className = 'node-directory-info';
      card.append(info);
    }
    if (fields.childElementCount) card.append(fields);
  }
  function directoryInfo(node) {
    return directoryFields.filter(([, key]) => node[key]).map(([label, key]) =>
      `${label.split(' ')[0]}: ${node[key]}`).join(' · ') || '디렉터리 설정 없음';
  }
  function renderCards() {
    cards.replaceChildren(...nodes.map(node => {
      const card = make('article');
      card.className = 'node editor-node';
      card.classList.toggle('active', node.id === selected);
      card.dataset.editorId = node.id;
      card.tabIndex = 0;
      const place = () => {
        card.style.setProperty('--x', `${node.x}px`);
        card.style.setProperty('--y', `${node.y}px`);
      };
      place();
      const kind = make('span', titles[node.kind]);
      kind.className = 'node-kind';
      card.append(kind, make('h3', node.name));
      renderInline(card, node);
      card.append(createPort(node, 'in', inputType(node.kind)));
      if (node.kind === 'agent') {
        for (const portType of ['model', 'tool', 'directory']) card.append(createPort(node, 'out', portType));
      }
      let drag;
      let moved = false;
      card.addEventListener('pointerdown', event => {
        if (event.button !== 0 || event.target.closest('button, .node-fields')) return;
        moved = false;
        drag = { id: event.pointerId, x: event.clientX - node.x, y: event.clientY - node.y };
        card.setPointerCapture(event.pointerId);
      });
      card.addEventListener('pointermove', event => {
        if (drag?.id !== event.pointerId) return;
        const x = event.clientX - drag.x, y = event.clientY - drag.y;
        if (!moved && Math.hypot(x - node.x, y - node.y) < 4) return;
        moved = true;
        node.x = Math.max(12, Math.min(canvas.clientWidth - card.offsetWidth - 12, x));
        node.y = Math.max(0, Math.min(canvas.clientHeight - card.offsetHeight, y));
        place();
        drawWires();
      });
      card.addEventListener('lostpointercapture', () => { drag = undefined; });
      card.addEventListener('click', event => {
        if (!moved && !event.target.closest('.node-fields')) activate(node.id);
        moved = false;
      });
      card.addEventListener('keydown', event => {
        if (event.target === card && ['Enter', ' '].includes(event.key)) {
          event.preventDefault();
          activate(node.id);
        }
      });
      return card;
    }));
    drawWires();
  }
  function renderInspector() {
    inspector.replaceChildren(make('h3', '노드 설정'));
    const node = find(selected);
    if (!node) return;
    const field = (title, key, kind = 'input') => {
      const label = make('label', title);
      const input = make(kind);
      if (kind === 'select') {
        input.append(new Option('없음', ''), new Option('files', 'files'));
        if (key === 'executable_directory') input.append(new Option('scripts', 'scripts'));
      }
      input.value = node[key] ?? '';
      input.addEventListener('input', () => {
        node[key] = input.value;
        if (key === 'name') {
          cards.querySelector(`[data-editor-id="${node.id}"] h3`).textContent = input.value;
          refreshEntry();
        }
        if (node.kind === 'directory') {
          cards.querySelector(`[data-editor-id="${node.id}"] .node-directory-info`).textContent = directoryInfo(node);
        }
        refreshJson();
      });
      label.append(input);
      inspector.append(label);
    };
    if (node.kind !== 'tool') field(node.kind === 'directory' ? '설정 이름' : 'ID', 'name');
    else inspector.append(make('p', node.name));
    if (node.kind === 'agent') field('도구로 호출될 때 설명', 'description');
    if (node.kind === 'directory') {
      inspector.append(make('p', '작업 디렉터리: .'));
      for (const [title, key] of directoryFields) field(title, key, 'select');
      field('읽기 경로와 실행 결과 등급 (JSON)', 'readable_paths', 'textarea');
    }
    for (const edge of edges.filter(edge => edge.from === node.id || edge.to === node.id)) {
      const row = make('div');
      row.className = 'editor-edge';
      row.append(make('span', `${find(edge.from).name} → ${find(edge.to).name}`), button('연결 삭제', () => {
        edges = edges.filter(item => item !== edge);
        setStatus();
        render();
      }));
      inspector.append(row);
    }
    inspector.append(button('노드 삭제', () => {
      edges = edges.filter(edge => edge.from !== node.id && edge.to !== node.id);
      nodes.splice(nodes.indexOf(node), 1);
      modelKeys.delete(node.id);
      selected = undefined;
      if (source?.nodeId === node.id) clearConnection();
      setStatus();
      render();
    }));
  }
  function render() { renderCards(); highlightPorts(); renderInspector(); refreshEntry(); refreshJson(); }
  function place(item, x, y) {
    const height = item.kind === 'model' ? 220 : item.kind === 'agent' ? 152 : 100;
    const node = addNode(item, Math.max(12, Math.min(canvas.clientWidth - 202, x)),
      Math.max(0, Math.min(canvas.clientHeight - height, y)));
    selected = node.id;
    setStatus();
    render();
    cards.querySelector(`[data-editor-id="${node.id}"]`)?.focus({ preventScroll: true });
  }
  catalog.forEach((item, index) => {
    const tile = button(item.name, () => {
      const scroller = canvas.parentElement;
      const shift = (nodes.length % 7) * 30;
      place(item, scroller.scrollLeft + 20 + shift, scroller.scrollTop + 20 + shift);
    });
    tile.draggable = true;
    tile.addEventListener('dragstart', event => {
      event.dataTransfer.setData('application/x-taskt-catalog', String(index));
      event.dataTransfer.effectAllowed = 'copy';
    });
    byId('editor-catalog-items').append(tile);
  });
  canvas.addEventListener('dragover', event => {
    if (event.dataTransfer.types.includes('application/x-taskt-catalog')) event.preventDefault();
  });
  canvas.addEventListener('drop', event => {
    const index = event.dataTransfer.getData('application/x-taskt-catalog');
    if (!/^\d+$/.test(index) || !catalog[Number(index)]) return;
    event.preventDefault();
    const bounds = canvas.getBoundingClientRect();
    place(catalog[Number(index)], event.clientX - bounds.left, event.clientY - bounds.top);
  });
  editor.addEventListener('keydown', event => {
    if (event.key === 'Escape' && source) { clearConnection(); setStatus(); }
  });
  entry.addEventListener('change', refreshJson);
  byId('apply-workflow').addEventListener('click', async () => {
    applyStatus.classList.remove('error');
    try {
      const draft = config();
      if (!draft.entry_agent) throw new Error('채팅을 시작할 에이전트를 선택하세요.');
      if (draft.agents.some(agent => !agent.model_id)) throw new Error('모든 에이전트에 모델을 연결하세요.');
      if (draft.models.some(model => !model.endpoint || !model.model)) throw new Error('모델 노드에 HTTPS 엔드포인트와 모델 이름을 입력하세요.');
      const credentials = Object.fromEntries(nodes.filter(node => node.kind === 'model')
        .map(node => [node.name.trim(), (modelKeys.get(node.id) ?? '').trim()]));
      if (Object.values(credentials).some(key => !key)) throw new Error('모델 노드에 Bearer API 키를 입력하세요.');
      applyStatus.textContent = '설정 적용 중…';
      await onApply(draft, credentials);
      applyStatus.textContent = `${draft.entry_agent} · 적용됨`;
    } catch (error) {
      applyStatus.textContent = error.message;
      applyStatus.classList.add('error');
    }
  });
  setStatus();
  render();
}
