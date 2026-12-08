import { applyWorkflow, resetTurnHistory, sendTurn } from './api.mjs';
import { initEditor } from './editor.mjs';
import { initWorkspaceTree } from './file-tree.mjs';

const byId = id => document.getElementById(id);
const prompt = byId('prompt');
const trace = byId('trace');
const messages = byId('messages');
const status = byId('status');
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
window.addEventListener('resize', () => { if (chatLayout && !chatPanel.hidden) placeChat(chatLayout); });
const toggleChat = byId('toggle-chat');
function showChat(visible) {
  chatPanel.hidden = !visible;
  toggleChat.setAttribute('aria-expanded', String(visible));
  if (visible && chatLayout) placeChat(chatLayout);
}
toggleChat.addEventListener('click', () => showChat(chatPanel.hidden));

const applyButton = byId('apply-workflow');
const controls = [applyButton, prompt, ...chatPanel.querySelectorAll('button')];
let busy = false;
function setBusy(value) {
  busy = value;
  controls.forEach(control => { control.disabled = value; });
}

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
  const bubble = document.createElement('div');
  bubble.className = `bubble ${role}`;
  const meta = document.createElement('small');
  meta.textContent = `${role === 'user' ? '나' : '에이전트'} · ${level}`;
  bubble.append(meta, document.createTextNode(content));
  messages.append(bubble);
  messages.scrollTop = messages.scrollHeight;
}

let sessionId = null;
const workspaceTree = initWorkspaceTree({
  onExpired(error) {
    sessionId = null;
    setStatus(error.message, true);
  },
});

function reset() {
  messages.replaceChildren();
  trace.replaceChildren();
  setStatus('');
}

async function submit(message) {
  const content = message.trim();
  if (busy || !sessionId || !content) return;
  setBusy(true);
  const user = { content, level: 'Public' };
  prompt.value = '';
  addBubble('user', user);
  trace.replaceChildren();
  setStatus('실행 중…');
  try {
    const result = await sendTurn(content, sessionId);
    for (const event of result.events) addTrace(event.text);
    for (const { name, result: output } of result.tool_calls) {
      const call = document.createElement('details');
      call.className = 'chat-tool-call';
      const summary = document.createElement('summary');
      summary.textContent = `도구 호출 · ${name}`;
      const body = document.createElement('pre');
      body.textContent = output;
      call.append(summary, body);
      messages.append(call);
    }
    addBubble('assistant', result.reply);
    setStatus('');
  } catch (error) {
    if (error.status === 404) sessionId = null;
    addTrace(error.message, true);
    setStatus(error.message, true);
  } finally {
    setBusy(false);
    if (sessionId) void workspaceTree.refresh();
    else workspaceTree.setSession(null);
    prompt.focus({ preventScroll: true });
  }
}

byId('composer').addEventListener('submit', event => {
  event.preventDefault();
  void submit(prompt.value);
});
byId('reset').addEventListener('click', async () => {
  if (busy || !sessionId) return;
  setBusy(true);
  try { await resetTurnHistory(sessionId); reset(); }
  catch (error) {
    if (error.status === 404) {
      sessionId = null;
      workspaceTree.setSession(null);
    }
    setStatus(error.message, true);
  } finally { setBusy(false); prompt.focus(); }
});
byId('try-add').addEventListener('click', () => {
  prompt.value = '2 + 3은 얼마야?';
  prompt.focus();
});
byId('try-read').addEventListener('click', () => {
  prompt.value = 'read_file로 welcome.txt를 읽어줘.';
  prompt.focus();
});
reset();
initEditor({
  async onApply(config, credentials) {
    if (busy) return;
    setBusy(true);
    try {
      let applied;
      try { applied = await applyWorkflow(config, credentials, sessionId); }
      catch (error) {
        if (error.status !== 404) throw error;
        sessionId = null;
        applied = await applyWorkflow(config, credentials, null);
      }
      sessionId = applied.session_id;
      workspaceTree.setSession(sessionId);
      reset();
      toggleChat.hidden = false;
      showChat(true);
      prompt.focus();
    } finally { setBusy(false); }
  },
});
