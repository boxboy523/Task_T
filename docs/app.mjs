import { sendTurn } from './api.mjs';

const byId = id => document.getElementById(id);
const prompt = byId('prompt');
const trace = byId('trace');
const messages = byId('messages');
const status = byId('status');
const canvas = byId('canvas');
const svg = byId('wires');
const ns = 'http://www.w3.org/2000/svg';
const nodes = Object.fromEntries([...canvas.querySelectorAll('[data-node]')]
  .map(node => [node.dataset.node, node]));
const ports = Object.fromEntries([...canvas.querySelectorAll('[data-port]')].map(port => [port.id, port]));
const edges = {
  input: { from: 'chat-out', to: 'agent-in' },
  output: { from: 'agent-out', to: 'chat-in' },
  local: { from: 'agent-model', to: 'local-in', link: true },
  tool: { from: 'agent-tool', to: 'tool-in', link: true },
};
const defs = document.createElementNS(ns, 'defs');
for (const [id, color] of Object.entries({ arrow: '#619d97', link: '#9483c2', active: '#77ecd1', blocked: '#ff9ca8' })) {
  const marker = document.createElementNS(ns, 'marker');
  for (const [key, value] of Object.entries({ id, viewBox: '0 0 10 10', refX: 10, refY: 5, markerWidth: 5, markerHeight: 5, orient: 'auto' })) {
    marker.setAttribute(key, value);
  }
  const tip = document.createElementNS(ns, 'path');
  tip.setAttribute('d', 'M 0 0 L 10 5 L 0 10 Z');
  tip.setAttribute('fill', color);
  marker.append(tip);
  defs.append(marker);
}
svg.append(defs);
for (const edge of Object.values(edges)) {
  edge.path = document.createElementNS(ns, 'path');
  edge.path.classList.add('wire');
  if (edge.link) edge.path.classList.add('link');
  svg.append(edge.path);
}

function point(port) {
  const rect = port.getBoundingClientRect();
  const bounds = canvas.getBoundingClientRect();
  return [rect.left + rect.width / 2 - bounds.left, rect.top + rect.height / 2 - bounds.top];
}

function curve([x1, y1], [x2, y2], a, b) {
  const bend = Math.max(28, Math.abs(x2 - x1) * .5);
  return `M ${x1} ${y1} C ${x1 + a * bend} ${y1}, ${x2 + b * bend} ${y2}, ${x2} ${y2}`;
}
const side = port => port.classList.contains('right') ? 1 : -1;

function draw() {
  for (const { from, to, path } of Object.values(edges)) {
    const a = ports[from], b = ports[to];
    path.setAttribute('d', curve(point(a), point(b), side(a), side(b)));
  }
}

function showEdge(name, blocked = false) {
  for (const [key, { path, link, from, to }] of Object.entries(edges)) {
    const active = key === name;
    const state = active ? (blocked ? 'blocked' : 'active') : (link ? 'link' : 'arrow');
    path.classList.toggle('active', active && !blocked);
    path.classList.toggle('blocked', active && blocked);
    path.setAttribute('marker-end', `url(#${state})`);
    if (active) {
      ports[from].closest('.node').classList.add(state);
      if (!blocked) ports[to].closest('.node').classList.add(state);
    }
  }
}

function highlight(name, blocked) {
  for (const node of Object.values(nodes)) node.classList.remove('active', 'blocked');
  showEdge(name, blocked);
}

for (const node of Object.values(nodes)) {
  let drag;
  node.addEventListener('pointerdown', event => {
    if (event.button !== 0 || drag || event.target.closest('[data-port]')) return;
    drag = { id: event.pointerId, x: event.clientX - node.offsetLeft, y: event.clientY - node.offsetTop };
    node.setPointerCapture(event.pointerId);
  });
  node.addEventListener('pointermove', event => {
    if (drag?.id !== event.pointerId) return;
    const x = Math.max(0, Math.min(canvas.clientWidth - node.offsetWidth, event.clientX - drag.x));
    const y = Math.max(0, Math.min(canvas.clientHeight - node.offsetHeight, event.clientY - drag.y));
    node.style.setProperty('--x', `${x}px`);
    node.style.setProperty('--y', `${y}px`);
    draw();
  });
  node.addEventListener('lostpointercapture', () => { drag = undefined; });
}

window.addEventListener('resize', draw);
const chatPanel = byId('chat-panel');
const chatWorkspace = chatPanel.parentElement;
const chatResize = byId('chat-resize');
const graphHead = document.querySelector('.graph-head');
const clamp = (value, min, max) => Math.max(min, Math.min(value, max));
let chatLayout;

function readChatLayout() {
  const workspace = chatWorkspace.getBoundingClientRect();
  const panel = chatPanel.getBoundingClientRect();
  return { x: panel.left - workspace.left, y: panel.top - workspace.top, width: panel.width, height: panel.height };
}

function placeChat({ x, y, width, height }, resizing = false) {
  const availableWidth = chatWorkspace.clientWidth;
  const availableHeight = chatWorkspace.clientHeight;
  const top = graphHead.offsetHeight;
  const minWidth = Math.min(270, availableWidth);
  const minHeight = Math.min(250, Math.max(0, availableHeight - top));
  if (resizing) {
    width = clamp(width, Math.min(minWidth, availableWidth - x), availableWidth - x);
    height = clamp(height, Math.min(minHeight, availableHeight - y), availableHeight - y);
  } else {
    width = Math.min(width, availableWidth);
    height = Math.min(height, Math.max(0, availableHeight - top));
    x = clamp(x, 0, availableWidth - width);
    y = clamp(y, top, availableHeight - height);
  }
  chatLayout = { x, y, width, height };
  Object.assign(chatPanel.style, {
    left: `${x}px`, top: `${y}px`, right: 'auto', bottom: 'auto',
    width: `${width}px`, height: `${height}px`, maxHeight: 'none',
  });
}

function chatGesture(handle, resizing) {
  let gesture;
  handle.addEventListener('pointerdown', event => {
    if (event.button !== 0 || gesture || (!resizing && event.target.closest('button'))) return;
    gesture = { id: event.pointerId, x: event.clientX, y: event.clientY, initial: readChatLayout() };
    handle.setPointerCapture(event.pointerId);
  });
  handle.addEventListener('pointermove', event => {
    if (gesture?.id !== event.pointerId) return;
    const { initial } = gesture;
    const dx = event.clientX - gesture.x;
    const dy = event.clientY - gesture.y;
    placeChat(resizing
      ? { ...initial, width: initial.width + dx, height: initial.height + dy }
      : { ...initial, x: initial.x + dx, y: initial.y + dy }, resizing);
  });
  handle.addEventListener('lostpointercapture', () => { gesture = undefined; });
}

chatGesture(byId('chat-drag'), false);
chatGesture(chatResize, true);
chatResize.addEventListener('keydown', event => {
  const delta = { ArrowLeft: [-16, 0], ArrowRight: [16, 0], ArrowUp: [0, -16], ArrowDown: [0, 16] }[event.key];
  if (!delta) return;
  event.preventDefault();
  const initial = readChatLayout();
  placeChat({ ...initial, width: initial.width + delta[0], height: initial.height + delta[1] }, true);
});
window.addEventListener('resize', () => { if (chatLayout) placeChat(chatLayout); });
byId('toggle-chat').addEventListener('click', event => {
  chatPanel.hidden = !chatPanel.hidden;
  event.currentTarget.setAttribute('aria-expanded', String(!chatPanel.hidden));
});

const idle = '메시지를 보내면 실행 단계가 여기에 표시됩니다.';
let busy = false;
const pause = () => new Promise(resolve => setTimeout(resolve, 220));

function setStatus(text, error = false) {
  status.textContent = text;
  status.classList.toggle('error', error);
}

function addTrace(text, blocked = false) {
  const item = document.createElement('li');
  item.textContent = text;
  item.classList.toggle('blocked', blocked);
  trace.append(item);
}

function addBubble(role, { content, level }) {
  messages.querySelector('.empty')?.remove();
  const bubble = document.createElement('div');
  bubble.className = `bubble ${role}`;
  const meta = document.createElement('small');
  meta.textContent = `${role === 'user' ? '나' : '에이전트'} · ${level}`;
  bubble.append(meta, document.createTextNode(content));
  messages.append(bubble);
  messages.scrollTop = messages.scrollHeight;
}

let sessionId = null;

function reset() {
  sessionId = null;
  const empty = document.createElement('p');
  empty.className = 'empty';
  empty.textContent = '메시지를 입력하거나 아래 예제를 실행하세요.';
  messages.replaceChildren(empty);
  trace.replaceChildren();
  addTrace(idle);
  setStatus('');
  highlight();
}

async function submit(message) {
  const content = message.trim();
  if (busy || !content) return;
  busy = true;
  const user = { content, level: 'Public' };
  const controls = [prompt, ...document.querySelectorAll('button')];
  controls.forEach(control => { control.disabled = true; });
  prompt.value = '';
  addBubble('user', user);
  trace.replaceChildren();
  highlight();
  setStatus('실행 중…');
  try {
    const result = await sendTurn(content, sessionId);
    sessionId = result.session_id;
    for (const event of result.events) {
      highlight(event.edge === 'model' ? 'local' : event.edge);
      addTrace(event.text);
      await pause();
    }
    addBubble('assistant', result.reply);
    setStatus('');
  } catch (error) {
    highlight();
    addTrace(error.message, true);
    setStatus(error.message, true);
  } finally {
    busy = false;
    controls.forEach(control => { control.disabled = false; });
    prompt.focus({ preventScroll: true });
  }
}

byId('composer').addEventListener('submit', event => {
  event.preventDefault();
  void submit(prompt.value);
});
byId('reset').addEventListener('click', () => { reset(); prompt.focus(); });
byId('try-add').addEventListener('click', () => {
  prompt.value = '2 + 3은 얼마야?';
  prompt.focus();
});
byId('try-read').addEventListener('click', () => {
  prompt.value = 'PLAN.org를 읽고 프로젝트의 구현 언어와 빌드 도구를 알려줘.';
  prompt.focus();
});
reset();
draw();
