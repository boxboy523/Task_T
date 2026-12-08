import { listWorkspace, readWorkspaceFile } from './api.mjs';

const collator = new Intl.Collator(undefined, { numeric: true, sensitivity: 'base' });
const iconPaths = {
  chevron: 'm6 4 4 4-4 4',
  folder: 'M2 4h5l2 2h5v7H2z',
  open: 'M2 11V4h5l2 2h5v2 M2 13l2-5h11l-2 5z',
  file: 'M4 2h5l3 3v9H4z M9 2v4h3',
};

function icon(kind) {
  const ns = 'http://www.w3.org/2000/svg';
  const svg = document.createElementNS(ns, 'svg');
  const path = document.createElementNS(ns, 'path');
  svg.setAttribute('viewBox', '0 0 16 16');
  svg.setAttribute('aria-hidden', 'true');
  path.setAttribute('d', iconPaths[kind]);
  svg.append(path);
  return svg;
}

export function initWorkspaceTree({ onExpired }) {
  const byId = id => document.getElementById(id);
  const panel = byId('workspace-inspector');
  const tree = byId('workspace-entries');
  const status = byId('workspace-status');
  const breadcrumb = byId('workspace-path');
  const refreshButton = byId('workspace-refresh');
  const dialog = byId('workspace-preview');
  const previewStatus = byId('workspace-preview-status');
  const previewText = byId('workspace-preview-text');
  const previewTitle = byId('workspace-preview-path');
  const previewRefresh = byId('workspace-preview-refresh');
  const cache = new Map();
  const expanded = new Set(['.']);
  const rows = new Map();
  let session = null;
  let selected = '.';
  let listRevision = 0;
  let previewRevision = 0;
  let previewPath;
  let dirty = false;

  function message(text, error = false) {
    status.textContent = text;
    status.classList.toggle('error', error);
    status.hidden = !text;
  }

  function select(path, focus = false) {
    const row = rows.get(path);
    if (!row) return;
    const previous = rows.get(selected);
    if (previous) {
      previous.element.tabIndex = -1;
      previous.element.setAttribute('aria-selected', 'false');
    }
    selected = path;
    row.element.tabIndex = 0;
    row.element.setAttribute('aria-selected', 'true');
    breadcrumb.textContent = path === '.' ? '.' : `./${path}`;
    breadcrumb.title = breadcrumb.textContent;
    if (focus) row.element.focus();
  }

  function render() {
    const restoreFocus = tree.contains(document.activeElement);
    rows.clear();
    const makeItem = (path, name, directory, parent) => {
      const li = document.createElement('li');
      li.setAttribute('role', 'treeitem');
      li.dataset.path = path;
      li.tabIndex = -1;
      li.setAttribute('aria-selected', 'false');
      const open = directory && expanded.has(path);
      if (directory) li.setAttribute('aria-expanded', String(open));
      const labelId = `workspace-tree-label-${rows.size}`;
      li.setAttribute('aria-labelledby', labelId);
      rows.set(path, { path, directory, parent, element: li });

      const row = document.createElement('div');
      row.className = 'file-tree-row';
      row.title = path === '.' ? name : `./${path}`;
      const toggle = document.createElement('span');
      toggle.className = 'file-tree-toggle';
      if (directory) toggle.append(icon('chevron'));
      const glyph = document.createElement('span');
      glyph.className = directory ? 'file-tree-icon folder' : 'file-tree-icon file';
      if (!directory && name.endsWith('.py')) glyph.classList.add('python');
      glyph.append(icon(directory ? open ? 'open' : 'folder' : 'file'));
      const label = document.createElement('span');
      label.id = labelId;
      label.className = 'file-tree-name';
      label.dir = 'auto';
      label.textContent = name;
      row.append(toggle, glyph, label);
      li.append(row);
      row.addEventListener('click', () => {
        select(path, true);
        activate(rows.get(path));
      });

      if (open) {
        const group = document.createElement('ul');
        group.setAttribute('role', 'group');
        const entries = cache.get(path)?.entries;
        if (entries?.length) {
          const sorted = [...entries].sort((a, b) => a.kind === b.kind ? collator.compare(a.name, b.name)
            : a.kind === 'directory' ? -1 : 1);
          group.append(...sorted.map(entry => makeItem(path === '.' ? entry.name : `${path}/${entry.name}`,
            entry.name, entry.kind === 'directory', path)));
        } else {
          const empty = document.createElement('li');
          empty.setAttribute('role', 'none');
          empty.className = 'file-tree-empty';
          empty.textContent = entries ? '빈 폴더' : '목록 없음';
          group.append(empty);
        }
        li.append(group);
      }
      return li;
    };
    tree.replaceChildren(...(session ? [makeItem('.', '작업 공간', true, null)] : []));
    if (session) select(rows.has(selected) ? selected : '.', restoreFocus);
    else breadcrumb.textContent = breadcrumb.title = '.';
  }

  function setSession(id) {
    if (session !== id) {
      listRevision++;
      previewRevision++;
      cache.clear();
      expanded.clear();
      expanded.add('.');
      selected = '.';
      session = id;
      previewText.textContent = '';
      if (dialog.open) dialog.close();
      render();
    }
    refreshButton.disabled = !session;
    if (session) {
      panel.open = true;
      void refresh();
    } else {
      tree.setAttribute('aria-busy', 'false');
      message('미적용');
    }
  }

  function expired(error) {
    setSession(null);
    message(error.message, true);
    onExpired(error);
  }

  async function refresh() {
    if (!session) return;
    if (!panel.open) { dirty = true; return; }
    dirty = false;
    const revision = ++listRevision;
    const id = session;
    tree.setAttribute('aria-busy', 'true');
    message(cache.size ? '' : '파일 목록을 불러오는 중…');
    try {
      for (const path of new Set(['.', ...expanded])) {
        const directory = await listWorkspace(id, path);
        if (revision !== listRevision) return;
        cache.set(path, directory);
      }
      render();
      message([...expanded].some(path => cache.get(path)?.truncated) ? '일부 폴더는 처음 256개 항목만 표시해요.' : '');
    } catch (error) {
      if (revision !== listRevision) return;
      if (error.status === 404) expired(error);
      else { render(); message(error.message, true); }
    } finally {
      if (revision === listRevision) tree.setAttribute('aria-busy', 'false');
    }
  }

  async function showFile(path) {
    if (!session) return;
    const revision = ++previewRevision;
    previewPath = path;
    previewTitle.textContent = `./${path}`;
    previewText.textContent = '';
    previewText.hidden = true;
    previewRefresh.disabled = true;
    previewStatus.textContent = '파일을 읽는 중…';
    previewStatus.hidden = false;
    previewStatus.classList.remove('error');
    if (!dialog.open) dialog.showModal();
    try {
      const { text } = await readWorkspaceFile(session, path);
      if (revision !== previewRevision || !dialog.open) return;
      if (text === '') previewStatus.textContent = '빈 파일이에요.';
      else {
        previewStatus.hidden = true;
        previewText.textContent = text;
        previewText.hidden = false;
      }
    } catch (error) {
      if (revision !== previewRevision || !dialog.open) return;
      if (error.status === 404) expired(error);
      else {
        previewStatus.textContent = error.message;
        previewStatus.classList.add('error');
      }
    } finally {
      if (revision === previewRevision) previewRefresh.disabled = false;
    }
  }

  function activate(row) {
    if (!row.directory) { void showFile(row.path); return; }
    if (expanded.has(row.path)) expanded.delete(row.path);
    else expanded.add(row.path);
    render();
    if (expanded.has(row.path)) void refresh();
  }

  tree.addEventListener('keydown', event => {
    const path = event.target.closest('[role="treeitem"]')?.dataset.path;
    const row = rows.get(path);
    if (!row) return;
    const order = [...rows.keys()];
    const index = order.indexOf(path);
    switch (event.key) {
      case 'ArrowDown': select(order[index + 1], true); break;
      case 'ArrowUp': select(order[index - 1], true); break;
      case 'Home': select(order[0], true); break;
      case 'End': select(order.at(-1), true); break;
      case 'ArrowRight':
        if (row.directory && !expanded.has(path)) activate(row);
        else if (rows.get(order[index + 1])?.parent === path) select(order[index + 1], true);
        break;
      case 'ArrowLeft':
        if (row.directory && expanded.has(path)) activate(row);
        else if (row.parent !== null) select(row.parent, true);
        break;
      case 'Enter': case ' ': activate(row); break;
      default: return;
    }
    event.preventDefault();
  });
  refreshButton.addEventListener('click', () => void refresh());
  previewRefresh.addEventListener('click', () => { if (previewPath) void showFile(previewPath); });
  dialog.addEventListener('close', () => { previewRevision++; previewPath = undefined; rows.get(selected)?.element.focus(); });
  panel.addEventListener('toggle', () => { if (panel.open && dirty) void refresh(); });
  return { setSession, refresh };
}
