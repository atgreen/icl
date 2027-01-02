// notebook.js --- Browser notebook panel for ICL
//
// SPDX-License-Identifier: MIT
// Copyright (C) 2025  Anthony Green <green@moxielogic.com>
//
// A Dockview panel that renders a column of cells. Code cells run on the
// backend via the `run-cell` websocket message and render the `cell-result`
// they get back; markdown cells render locally. Save round-trips the whole
// notebook to disk via `save-notebook`. Depends on globals from browser.js:
// `ws`, `dockviewApi`.

// cellId -> { outputEl, execEl, textarea, wrap, term, termDiv } for routing.
const notebookCells = new Map();
let notebookCellSeq = 0;
let nbPanel = null;   // the live NotebookPanel, for message handlers
function nbNewCellId() { return 'nbcell-' + (++notebookCellSeq); }

// ── Saving: a small state machine, kept free of the DOM so it can be tested ──
//
// The notebook is "dirty" from the first edit until the backend confirms a save
// that included that edit. Each save carries a saveId the backend echoes in
// notebook-saved / notebook-error, so a reply is matched to its request. Edits
// made while a save is in flight keep the notebook dirty and trigger another
// save. A failed save stays dirty and retries with exponential backoff.
class NbSaveTracker {
  constructor(opts) {
    this.send = opts.send;                    // (saveId) => void: write the notebook
    this.canSave = opts.canSave || (() => true);
    this.onChange = opts.onChange || (() => {});
    this.schedule = opts.schedule || ((fn, ms) => setTimeout(fn, ms));
    this.cancel = opts.cancel || ((t) => clearTimeout(t));
    this.debounceMs = opts.debounceMs != null ? opts.debounceMs : 2000;
    this.maxBackoffMs = opts.maxBackoffMs || 60000;
    // A save with no reply in this long counts as failed (and is retried), so a
    // lost message can't leave the notebook "Saving…" forever.
    this.replyTimeoutMs = opts.replyTimeoutMs || 30000;
    this.replyTimer = null;
    this.dirty = false;
    this.editSeq = 0;          // bumps on every edit
    this.saveSeq = 0;          // last saveId handed out
    this.inflight = null;      // { id, editSeq } of the save awaiting a reply
    this.error = null;         // message of the last failed save, or null
    this.backoffMs = 0;
    this.timer = null;
  }
  state() {
    if (this.inflight) return 'saving';
    if (this.error) return 'error';
    return this.dirty ? 'unsaved' : 'saved';
  }
  busy() { return this.dirty || !!this.inflight; }
  _arm(ms) {
    if (this.timer) this.cancel(this.timer);
    this.timer = this.schedule(() => { this.timer = null; this.saveNow(); }, ms);
  }
  markDirty() {
    this.dirty = true;
    this.editSeq++;
    if (!this.error) this._arm(this.debounceMs);   // while failing, the retry timer rules
    this.onChange(this.state());
  }
  saveNow() {
    if (this.timer) { this.cancel(this.timer); this.timer = null; }
    if (this.inflight || !this.canSave()) return false;
    const id = ++this.saveSeq;
    this.inflight = { id, editSeq: this.editSeq };
    this.replyTimer = this.schedule(() => {
      this.replyTimer = null;
      this.onError(id, 'No reply from ICL to the save');
    }, this.replyTimeoutMs);
    this.onChange(this.state());
    this.send(id);
    return id;
  }
  _clearReplyTimer() { if (this.replyTimer) { this.cancel(this.replyTimer); this.replyTimer = null; } }
  onSaved(id) {
    if (!this.inflight || this.inflight.id !== id) return;
    this._clearReplyTimer();
    const savedSeq = this.inflight.editSeq;
    this.inflight = null;
    this.error = null;
    this.backoffMs = 0;
    if (savedSeq === this.editSeq) this.dirty = false;
    else this._arm(this.debounceMs);                // edited meanwhile: save again
    this.onChange(this.state());
  }
  onError(id, message) {
    if (!this.inflight || this.inflight.id !== id) return;
    this._clearReplyTimer();
    this.inflight = null;
    this.error = message || 'save failed';
    this.backoffMs = Math.min(this.maxBackoffMs, this.backoffMs ? this.backoffMs * 2 : 2000);
    this._arm(this.backoffMs);
    this.onChange(this.state());
  }
  dispose() {
    if (this.timer) this.cancel(this.timer);
    this.timer = null;
    this._clearReplyTimer();
  }
}

// Messages a read-only preview (a notebook opened from a URL) must never send:
// anything that runs code in the backend.
const NB_PREVIEW_BLOCKED = new Set(['run-cell', 'widget-set', 'notebook-restart']);
function nbPreviewAllows(type, preview) { return !preview || !NB_PREVIEW_BLOCKED.has(type); }

// Output kinds a preview renders. The rest (HTML, SVG, diagrams, charts,
// widgets) could run script or fetch URLs, so they wait until it is trusted.
const NB_PREVIEW_SAFE_KINDS = new Set(['value', 'stdout', 'error', 'markdown', 'table',
                                       'hash-table', 'json', 'arrow', 'omitted']);
function nbPreviewRenders(o) {
  if (NB_PREVIEW_SAFE_KINDS.has(o.kind)) return true;
  return o.kind === 'image' && typeof o.payload === 'string' && /^data:image\//.test(o.payload);
}

// A link target that is safe to put in href="...": http(s), mailto, an anchor
// or a relative path. Anything else (javascript:, data:, ...) becomes '#'.
function nbSafeHref(url) {
  const u = String(url).trim();
  const scheme = /^([a-z][a-z0-9+.-]*):/i.exec(u);
  if (scheme && !/^(https?|mailto)$/i.test(scheme[1])) return '#';
  return u.replace(/&/g, '&amp;').replace(/"/g, '&quot;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
}

// Base64 of an ArrayBuffer, in chunks (String.fromCharCode has an argument limit).
function nbArrayBufferToBase64(buf) {
  const bytes = new Uint8Array(buf);
  let bin = '';
  for (let i = 0; i < bytes.length; i += 0x8000)
    bin += String.fromCharCode.apply(null, bytes.subarray(i, i + 0x8000));
  return btoa(bin);
}

// Outputs bigger than this are not even sent with a save (the backend applies
// its own, smaller, configurable cap when it writes the file).
const NB_MAX_SENT_OUTPUT_CHARS = 8 * 1024 * 1024;
function nbOutputsForSave(outputs) {
  return (outputs || []).map(o => {
    const n = JSON.stringify(o).length;
    return n <= NB_MAX_SENT_OUTPUT_CHARS ? o :
      { kind: 'omitted', payload: 'Output omitted from the saved file (' + Math.ceil(n / 1024) +
        ' KB). Re-run the cell to see it.' };
  });
}

// ── ICL editor (xterm) messages ──

function handleCellTerm(msg) {
  const e = notebookCells.get(msg.cellId);
  // Match the REPL terminal: a bare \n must also carry a carriage return,
  // or text after a newline lands at the previous column.
  if (e && e.term) e.term.write(msg.data.replace(/\n/g, '\r\n'));
}

// The editor reports its exact height (visual rows) so we size the xterm to fit.
function handleCellRows(msg) {
  const e = notebookCells.get(msg.cellId);
  if (e && e.term) {
    const want = Math.min(60, Math.max(3, (msg.rows | 0) + 1));
    if (want !== e.term.rows) e.term.resize(e.term.cols, want);
  }
}

function handleCellEdited(msg) {
  const e = notebookCells.get(msg.cellId);
  if (!e) return;
  if (e.term) { try { e.term.dispose(); } catch (x) {} e.term = null; }
  if (e.termDiv) { e.termDiv.remove(); e.termDiv = null; }
  e.textarea.value = msg.source || '';
  if (e.disp) {
    // Code cell: keep the source-store hidden; show the re-highlighted display.
    e.textarea.style.display = 'none';
    e.disp.style.display = '';
    if (nbPanel) nbPanel._colorizeCode(e);
  } else {
    e.textarea.style.display = '';
  }
  if (nbPanel) nbPanel._markDirty();
  if (msg.submitted && nbPanel) {
    nbPanel._runCell(e.wrap);
    const action = e.postRun; e.postRun = null;
    if (action === 'advance') nbPanel._advanceFrom(e.wrap);
    else if (action === 'insert') nbPanel._insertAndEditAfter(e.wrap);
    else nbPanel._selectCell(e.wrap);          // inplace -> command mode on this cell
  } else if (nbPanel) {
    nbPanel._selectCell(e.wrap);               // cancelled edit -> command mode
  }
}

// getSymbolBounds() in browser.js is bound to the REPL terminal; this variant
// reads the given cell terminal's buffer.
function nbSymbolBoundsFor(term, col, row) {
  const line = term.buffer.active.getLine(row);
  if (!line) return null;
  const lineText = line.translateToString();
  if (col >= lineText.length || !isSymbolChar(lineText[col])) return null;
  let start = col, end = col;
  while (start > 0 && isSymbolChar(lineText[start - 1])) start--;
  while (end < lineText.length && isSymbolChar(lineText[end])) end++;
  const symbol = lineText.substring(start, end).trim();
  return symbol.length > 0 ? { start, end, symbol } : null;
}

// Give a cell terminal the same symbol hover/click behaviour as the REPL:
// hover highlights a symbol, click updates Symbol Info, Ctrl/Cmd-click inspects.
function nbWireSymbolInteraction(term, containerEl) {
  let hovered = null, downPos = null, dragging = false, box = null;
  term.element.addEventListener('mousedown', (e) => { downPos = { x: e.clientX, y: e.clientY }; dragging = false; });
  term.element.addEventListener('mouseup', (e) => {
    if (term.hasSelection && term.hasSelection()) { downPos = null; return; }
    if (hovered && downPos && !dragging &&
        Math.abs(e.clientX - downPos.x) < 5 && Math.abs(e.clientY - downPos.y) < 5) {
      if (e.ctrlKey || e.metaKey) openInspector(hovered, null);
      else ws.send(JSON.stringify({ type: 'symbol-click', symbol: hovered }));
      term.focus();
    }
    downPos = null;
  });
  containerEl.addEventListener('mousemove', (e) => {
    if (downPos && (Math.abs(e.clientX - downPos.x) > 5 || Math.abs(e.clientY - downPos.y) > 5)) {
      dragging = true; hovered = null; if (box) box.style.display = 'none'; term.element.style.cursor = ''; return;
    }
    const rect = term.element.getBoundingClientRect();
    const dims = term._core._renderService.dimensions;
    if (!dims.css.cell.width) return;
    const col = Math.floor((e.clientX - rect.left) / dims.css.cell.width);
    const row = Math.floor((e.clientY - rect.top) / dims.css.cell.height);
    const si = nbSymbolBoundsFor(term, col, row + term.buffer.active.viewportY);
    if (si) {
      hovered = si.symbol;
      if (!box) {
        box = document.createElement('div');
        box.style.cssText = 'position:absolute;border:1px solid var(--accent);border-radius:2px;pointer-events:none;z-index:10;';
        containerEl.style.position = 'relative';
        containerEl.appendChild(box);
      }
      const cw = dims.css.cell.width, ch = dims.css.cell.height;
      // Row/col were measured from term.element, but the box lives in containerEl;
      // offset by the terminal's position within the container (padding, etc.)
      // or the highlight lands a row/column off.
      const crect = containerEl.getBoundingClientRect();
      box.style.left = (rect.left - crect.left + si.start * cw) + 'px';
      box.style.top = (rect.top - crect.top + row * ch) + 'px';
      box.style.width = ((si.end - si.start) * cw) + 'px'; box.style.height = ch + 'px';
      box.style.display = 'block'; term.element.style.cursor = 'pointer';
    } else {
      hovered = null; if (box) box.style.display = 'none'; term.element.style.cursor = '';
    }
  });
  containerEl.addEventListener('mouseleave', () => {
    hovered = null; if (box) box.style.display = 'none'; term.element.style.cursor = '';
  });
}

// ── Server → client entry points (called from browser.js onmessage) ──

function openNotebookPanel(msg) {
  const panelId = 'notebook';
  if (!dockviewApi) return;
  // Replacing the open notebook: write its unsaved changes first. (The UI's
  // New/Open/Upload ask before getting here; this covers ,notebook from the REPL.)
  if (nbPanel && nbPanel._saves && nbPanel._saves.dirty && nbPanel._canSave()) {
    nbPanel._writeNotebook(nbPanel._path, null, { quick: true });
  }
  const existing = dockviewApi.getPanel(panelId);
  if (existing) { dockviewApi.removePanel(existing); }
  notebookCells.clear();
  // Open as a tab in the main (terminal) group so the notebook fills the
  // large area, with the REPL Console one tab away.
  const hasTerminal = !!dockviewApi.getPanel('terminal');
  dockviewApi.addPanel({
    id: panelId,
    component: 'notebook',
    title: msg.title ? ('Notebook: ' + msg.title) : 'Notebook',
    params: { title: msg.title, path: msg.path, cells: msg.cells || [],
              preview: !!msg.preview, source: msg.source || '',
              view: msg.view === 'report' ? 'report' : 'edit',
              defaultPath: msg.defaultPath || '', notebookDir: msg.notebookDir || '' },
    position: hasTerminal ? { referencePanel: 'terminal' } : undefined
  });
  const p = dockviewApi.getPanel(panelId);
  if (p && p.api && p.api.setActive) p.api.setActive();
  // A notebook wants the whole window: open it maximized. Escape, F11 or a
  // double-click on the tab restores the other panes.
  setTimeout(() => {
    const panel = dockviewApi.getPanel(panelId);
    try {
      if (panel && panel.api.maximize && !panel.api.isMaximized()) panel.api.maximize();
    } catch (e) {}
  }, 0);
}

function handleCellResult(msg) {
  const entry = notebookCells.get(msg.cellId);
  if (!entry) return;
  entry.outputs = msg.outputs || [];
  entry.execCount = msg.execCount || null;
  nbRenderOutputs(entry.outputEl, entry.outputs);
  if (nbPanel) nbPanel._markDirty();     // outputs are part of the saved notebook
  const failed = entry.outputs.some(o => o.kind === 'error');
  if (entry.wrap) entry.wrap.classList.remove('nb-running');
  if (entry.execEl) {
    entry.execEl.textContent = msg.execCount ? ('[' + msg.execCount + ']') : '';
    // Clear the running indicator colour; a failed cell keeps a red badge.
    entry.execEl.style.color = failed ? 'var(--error, #d20f39)' : '';
    entry.execEl.title = failed ? 'This cell failed' : '';
  }
  if (nbPanel) nbPanel._cellFinished(msg.cellId, failed);
  if (entry.timeEl) entry.timeEl.textContent = nbFmtDuration(msg.execMs);
}

// Variable inspector overlay: the notebook's user-defined vars + functions.
function nbShowVars(msg) {
  const old = document.getElementById('nb-vars-overlay');
  if (old) old.remove();
  const ov = document.createElement('div');
  ov.id = 'nb-vars-overlay';
  ov.style.cssText = 'position:fixed;top:60px;right:20px;width:380px;max-height:70vh;overflow:auto;' +
    'z-index:1000;background:var(--bg-secondary);border:1px solid var(--border);border-radius:6px;' +
    'box-shadow:0 4px 16px rgba(0,0,0,0.3);font:12px monospace;';
  const head = document.createElement('div');
  head.style.cssText = 'display:flex;justify-content:space-between;align-items:center;padding:6px 10px;' +
    'border-bottom:1px solid var(--border);position:sticky;top:0;background:var(--bg-secondary);';
  const title = document.createElement('b'); title.textContent = 'Notebook variables';
  const close = document.createElement('button'); close.textContent = '✕';
  close.style.cssText = 'cursor:pointer;border:none;background:none;color:var(--fg-secondary);';
  close.onclick = () => ov.remove();
  head.appendChild(title); head.appendChild(close); ov.appendChild(head);
  const body = document.createElement('div'); body.style.cssText = 'padding:6px 10px;';
  const vars = msg.vars || [], funs = msg.funs || [];
  if (!vars.length && !funs.length) {
    body.innerHTML = '<div style="color:var(--fg-secondary);">Nothing defined yet.</div>';
  }
  for (const v of vars) {
    const row = document.createElement('div'); row.style.cssText = 'margin:2px 0;white-space:pre-wrap;';
    row.innerHTML = '<span style="color:var(--accent,#4098ff);">' + nbEscapeHtml(v[0]) + '</span>' +
      '<span style="color:var(--fg-secondary);"> : ' + nbEscapeHtml(v[1]) + '</span> = ' + nbEscapeHtml(v[2]);
    body.appendChild(row);
  }
  if (funs.length) {
    const h = document.createElement('div');
    h.style.cssText = 'margin-top:8px;color:var(--fg-secondary);'; h.textContent = 'functions:';
    body.appendChild(h);
    const fl = document.createElement('div'); fl.textContent = funs.join('  '); body.appendChild(fl);
  }
  ov.appendChild(body);
  document.body.appendChild(ov);
}

// Human-readable cell run time: "12 ms", "0.34 s", "2.1 s".
function nbFmtDuration(ms) {
  if (ms == null || ms < 0) return '';
  if (ms < 1000) return ms + ' ms';
  return (ms / 1000).toFixed(ms < 10000 ? 2 : 1) + ' s';
}

function handleNotebookSaved(msg) {
  // A notebook save (it has a saveId) shows in the toolbar; autosave would
  // otherwise flood the REPL. Exports still report in the terminal.
  if (msg.saveId != null) {
    if (nbPanel && nbPanel._saves) nbPanel._saves.onSaved(msg.saveId);
    return;
  }
  if (typeof terminal !== 'undefined' && terminal) {
    terminal.write('\r\n; Notebook saved to ' + msg.path + '\r\n');
  }
}

function handleNotebookError(msg) {
  if (msg.saveId != null && nbPanel && nbPanel._saves) {
    nbPanel._saves.onError(msg.saveId, msg.message);
    return;
  }
  if (msg.context === 'open' && nbPanel) nbPanel._flash('Could not open: ' + msg.message, true);
  if (typeof terminal !== 'undefined' && terminal) {
    terminal.write('\r\n; Notebook error: ' + msg.message + '\r\n');
  }
}

// The backend's answer to notebook-list: show the Open dialog's file list.
function handleNotebookFiles(msg) { if (nbPanel) nbPanel._showOpenList(msg); }

function handleNotebookRestarted(msg) {
  // Fresh image: clear the execution-count badges.
  for (const [, e] of notebookCells) { if (e.execEl) e.execEl.textContent = ''; }
  if (typeof terminal !== 'undefined' && terminal) terminal.write('\r\n; Backend image restarted\r\n');
  if (msg.runAll && nbPanel) nbPanel._runAll();
  if (msg.runBelow && nbPanel) {
    const wrap = nbPanel._pendingRunBelowId
      ? nbPanel._cellsEl.querySelector('[data-cell-id="' + nbPanel._pendingRunBelowId + '"]') : null;
    nbPanel._pendingRunBelowId = null;
    if (wrap) nbPanel._runBelow(wrap);
  }
}

// ── Minimal markdown → HTML (headings, emphasis, code, lists, links) ──

function nbEscapeHtml(s) {
  return s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;');
}

function nbMarkdownInline(t) {
  // Pull KaTeX math out first — its HTML must not be escaped or *-formatted.
  const math = [];
  t = t.replace(/\$\$([^$]+)\$\$|\$([^$\n]+)\$/g, (m, disp, inl) => {
    const tex = disp != null ? disp : inl;
    let html = m;
    try {
      if (typeof katex !== 'undefined')
        html = katex.renderToString(tex, { displayMode: disp != null, throwOnError: false });
    } catch (e) { html = m; }
    math.push(html);
    return ' M' + (math.length - 1) + ' ';
  });
  let out = nbEscapeHtml(t)
    .replace(/`([^`]+)`/g, '<code style="background:var(--bg-tertiary);padding:1px 4px;border-radius:3px;">$1</code>')
    .replace(/\*\*([^*]+)\*\*/g, '<strong>$1</strong>')
    .replace(/(^|[^*])\*([^*]+)\*/g, '$1<em>$2</em>')
    .replace(/\[([^\]]+)\]\(([^)]+)\)/g, (m, text, url) =>
      '<a href="' + nbSafeHref(url) + '" target="_blank" rel="noopener noreferrer">' + text + '</a>');
  return out.replace(/ M(\d+) /g, (m, i) => math[+i]);
}

function nbParseRow(line) {
  let s = line.trim();
  if (s.startsWith('|')) s = s.slice(1);
  if (s.endsWith('|')) s = s.slice(0, -1);
  return s.split('|').map(c => c.trim());
}

function nbIsTableSep(line) {
  return !!line && line.includes('-') && /^\s*\|?[\s:|-]+\|?\s*$/.test(line);
}

function nbRenderMarkdown(md) {
  const lines = (md || '').split('\n');
  let html = '', inList = false, inCode = false, code = '', para = [];
  const closeList = () => { if (inList) { html += '</ul>'; inList = false; } };
  const flushPara = () => { if (para.length) { html += '<p>' + nbMarkdownInline(para.join(' ')) + '</p>'; para = []; } };
  const cell = (tag, text) =>
    '<' + tag + ' style="border:1px solid var(--border);padding:3px 8px;' +
    (tag === 'th' ? 'background:var(--bg-tertiary);text-align:left;' : '') + '">' +
    nbMarkdownInline(text) + '</' + tag + '>';
  for (let i = 0; i < lines.length; i++) {
    const line = lines[i];
    if (line.trim().startsWith('```')) {
      flushPara();
      if (inCode) {
        html += '<pre style="background:var(--bg-tertiary);padding:8px;border-radius:4px;overflow:auto;"><code>' + nbEscapeHtml(code) + '</code></pre>';
        code = ''; inCode = false;
      } else { closeList(); inCode = true; }
      continue;
    }
    if (inCode) { code += line + '\n'; continue; }
    // GFM table: a header row followed by a separator row.
    if (line.includes('|') && nbIsTableSep(lines[i + 1])) {
      flushPara(); closeList();
      const header = nbParseRow(line);
      let body = '';
      i += 2;  // consume header + separator
      while (i < lines.length && lines[i].includes('|') && lines[i].trim() !== '') {
        body += '<tr>' + nbParseRow(lines[i]).map(c => cell('td', c)).join('') + '</tr>';
        i++;
      }
      i--;  // the for-loop will re-increment
      html += '<table style="border-collapse:collapse;margin:6px 0;">' +
              '<thead><tr>' + header.map(h => cell('th', h)).join('') + '</tr></thead>' +
              '<tbody>' + body + '</tbody></table>';
      continue;
    }
    const h = line.match(/^(#{1,6})\s+(.*)$/);
    if (h) { flushPara(); closeList(); const n = h[1].length; html += '<h' + n + '>' + nbMarkdownInline(h[2]) + '</h' + n + '>'; continue; }
    // GitHub-style admonition: > [!NOTE] / TIP / IMPORTANT / WARNING / CAUTION
    const adm = line.match(/^>\s*\[!(NOTE|TIP|IMPORTANT|WARNING|CAUTION)\]\s*(.*)$/i);
    if (adm) {
      flushPara(); closeList();
      const type = adm[1].toUpperCase(), body = [];
      if (adm[2].trim()) body.push(adm[2]);
      while (i + 1 < lines.length && /^>\s?/.test(lines[i + 1])) body.push(lines[++i].replace(/^>\s?/, ''));
      const colors = { NOTE: '#4098ff', TIP: '#2ea043', IMPORTANT: '#8957e5', WARNING: '#d29922', CAUTION: '#f85149' };
      const c = colors[type];
      html += '<div style="border-left:4px solid ' + c + ';background:var(--bg-tertiary,#2a2a2a);' +
        'padding:6px 10px;margin:6px 0;border-radius:0 4px 4px 0;">' +
        '<div style="font-weight:bold;color:' + c + ';font-size:0.82em;">' + type + '</div>' +
        nbRenderMarkdown(body.join('\n')) + '</div>';
      continue;
    }
    // Plain blockquote.
    if (/^>\s?/.test(line)) {
      flushPara(); closeList();
      const body = [line.replace(/^>\s?/, '')];
      while (i + 1 < lines.length && /^>\s?/.test(lines[i + 1])) body.push(lines[++i].replace(/^>\s?/, ''));
      html += '<blockquote style="border-left:3px solid var(--border);margin:6px 0;padding:2px 10px;' +
        'color:var(--fg-secondary);">' + nbRenderMarkdown(body.join('\n')) + '</blockquote>';
      continue;
    }
    if (/^\s*[-*]\s+/.test(line)) { flushPara(); if (!inList) { html += '<ul>'; inList = true; } html += '<li>' + nbMarkdownInline(line.replace(/^\s*[-*]\s+/, '')) + '</li>'; continue; }
    if (/^\s*---+\s*$/.test(line)) { flushPara(); closeList(); html += '<hr>'; continue; }
    if (line.trim() === '') { flushPara(); closeList(); continue; }
    closeList();
    para.push(line);
  }
  flushPara();
  closeList();
  if (inCode) html += '<pre><code>' + nbEscapeHtml(code) + '</code></pre>';
  return html;
}

// ── Output rendering (blob kinds mirror the server taxonomy) ──

const NB_RICH_KINDS = new Set(['hash-table', 'vega-lite', 'mermaid', 'json', 'svg', 'html', 'image', 'table', 'arrow']);

// A fixed-height viewport that fits its content to width, then allows
// scroll-to-zoom and drag-to-pan. Used for diagrams that can be large.
function nbZoomContainer(heightPx) {
  const container = document.createElement('div');
  container.style.cssText = 'position:relative;overflow:hidden;height:' + heightPx +
    'px;border:1px solid var(--border);border-radius:4px;background:var(--bg-primary);cursor:grab;';
  const content = document.createElement('div');
  content.style.cssText = 'transform-origin:0 0;position:absolute;top:0;left:0;';
  container.appendChild(content);
  let scale = 1, tx = 4, ty = 4, dragging = false, sx = 0, sy = 0;
  const apply = () => { content.style.transform = 'translate(' + tx + 'px,' + ty + 'px) scale(' + scale + ')'; };
  container.addEventListener('wheel', (e) => {
    e.preventDefault();
    const r = container.getBoundingClientRect(), mx = e.clientX - r.left, my = e.clientY - r.top;
    const ns = Math.min(8, Math.max(0.1, scale * (e.deltaY < 0 ? 1.1 : 1 / 1.1)));
    tx = mx - (mx - tx) * (ns / scale); ty = my - (my - ty) * (ns / scale); scale = ns; apply();
  }, { passive: false });
  container.addEventListener('mousedown', (e) => { dragging = true; sx = e.clientX - tx; sy = e.clientY - ty; container.style.cursor = 'grabbing'; e.preventDefault(); });
  window.addEventListener('mousemove', (e) => { if (dragging) { tx = e.clientX - sx; ty = e.clientY - sy; apply(); } });
  window.addEventListener('mouseup', () => { if (dragging) { dragging = false; container.style.cursor = 'grab'; } });
  const fit = () => {
    const svg = content.querySelector('svg') || content.firstElementChild;
    if (!svg) return;
    const cw = container.clientWidth || 1;
    const sw = (svg.getBoundingClientRect && svg.getBoundingClientRect().width) || svg.clientWidth || cw;
    scale = sw > cw - 8 ? (cw - 8) / sw : 1; tx = 4; ty = 4; apply();
  };
  const autofit = () => {
    let n = 90;
    const step = () => {
      if (container.clientWidth > 0 && (content.querySelector('svg') || content.firstElementChild)) fit();
      else if (--n > 0) requestAnimationFrame(step);
    };
    requestAnimationFrame(step);
  };
  const hint = document.createElement('div');
  hint.textContent = 'scroll to zoom · drag to pan';
  hint.style.cssText = 'position:absolute;bottom:2px;right:6px;font:10px sans-serif;color:var(--fg-secondary);pointer-events:none;opacity:.6;';
  container.appendChild(hint);
  return { container, content, autofit };
}

// Render a rich blob by reusing browser.js's existing panel renderers.
function nbRenderRich(outEl, o) {
  const div = document.createElement('div');
  div.style.cssText = 'padding:6px 8px;';
  try {
    switch (o.kind) {
      case 'hash-table': renderHashTable(div, o.count, o.entries); break;
      case 'vega-lite':
        // A definite height lets Vega-Lite's height:"container" size correctly.
        div.style.height = '340px'; div.style.overflow = 'auto';
        renderVegaLite(div, o.payload);
        break;
      case 'mermaid': { const z = nbZoomContainer(360); renderMermaid(z.content, o.payload); z.autofit(); div.appendChild(z.container); break; }
      case 'json': renderJson(div, o.payload); break;
      case 'svg': { const z = nbZoomContainer(360); z.content.innerHTML = o.payload; z.autofit(); div.appendChild(z.container); break; }
      case 'html': {
        const f = document.createElement('iframe');
        f.style.cssText = 'width:100%;height:300px;border:none;background:white;';
        f.sandbox = 'allow-same-origin'; f.srcdoc = o.payload;
        div.appendChild(f); break;
      }
      case 'image': renderImage(div, o.payload); break;
      case 'table': nbRenderTable(div, o); break;
      case 'arrow': nbRenderArrow(div, o); break;
    }
    // Grids/charts/diagrams are cramped in a cell; let the user pop one out to
    // fill the window and restore it.
    if (['arrow', 'table', 'vega-lite', 'mermaid', 'svg', 'html', 'image'].includes(o.kind)) {
      nbAddMaximize(div);
    }
    if (['svg', 'mermaid'].includes(o.kind)) {
      nbAddDownload(div, 'Download SVG', () => {
        const svg = div.querySelector('svg');
        if (svg) nbDownload('diagram.svg', new XMLSerializer().serializeToString(svg), 'image/svg+xml');
      });
    } else if (o.kind === 'image') {
      nbAddDownload(div, 'Download image', () => {
        const img = div.querySelector('img');
        if (img && img.src) { const a = document.createElement('a'); a.href = img.src; a.download = 'image'; a.click(); }
      });
    }
  } catch (e) { div.textContent = 'render error: ' + e; }
  outEl.appendChild(div);
}

// Render a base64 Arrow IPC stream (from cl-arrow) as a Perspective pivot grid —
// the typed, binary path: no JSON, columns keep their Arrow types.
// Add a maximize/restore toggle to a rich-output CONTAINER.  Maximized, it fills
// the window (fixed overlay) so a Perspective grid / chart is usable; restore
// returns it to the in-cell size.  Esc also restores.
// Build a static HTML table from Perspective's to_json() rows.
function nbRowsToHtmlTable(rows) {
  if (!rows || !rows.length) return '<div>(empty)</div>';
  const cols = Object.keys(rows[0]);
  let h = '<table style="border-collapse:collapse;"><thead><tr>';
  for (const c of cols) h += '<th style="border:1px solid #ccc;padding:3px 8px;">' + nbEscapeHtml(c) + '</th>';
  h += '</tr></thead><tbody>';
  for (const r of rows) {
    h += '<tr>';
    for (const c of cols) h += '<td style="border:1px solid #ccc;padding:3px 8px;">' + nbEscapeHtml(r[c] == null ? '' : String(r[c])) + '</td>';
    h += '</tr>';
  }
  return h + '</tbody></table>';
}

// A static (JS-free) snapshot of a cell's output for export: Perspective grids
// become an HTML table of the current view, charts become their rendered SVG,
// everything else keeps its live innerHTML.
async function nbSnapshotOutputHtml(entry) {
  const el = entry && entry.outputEl;
  if (!el) return '';
  if (entry.viewer) {
    try {
      const cfg = await entry.viewer.save();
      if (cfg.plugin && cfg.plugin !== 'Datagrid') {
        const svg = entry.viewer.shadowRoot && entry.viewer.shadowRoot.querySelector('svg');
        if (svg) return '<div>' + new XMLSerializer().serializeToString(svg) + '</div>';
      }
      const view = await entry.viewer.getView();
      return nbRowsToHtmlTable(await view.to_json());
    } catch (e) { /* fall back to live innerHTML */ }
  }
  return el.innerHTML;
}

// Trigger a browser download of DATA (string or Blob) as FILENAME.
function nbDownload(filename, data, type) {
  const blob = data instanceof Blob ? data : new Blob([data], { type: type || 'text/plain' });
  const url = URL.createObjectURL(blob);
  const a = document.createElement('a');
  a.href = url; a.download = filename; a.click();
  setTimeout(() => URL.revokeObjectURL(url), 1000);
}

// Add a ⬇ download button to a rich-output CONTAINER (sits left of maximize).
// PRODUCER is an (async) callback that performs the download.
function nbAddDownload(container, title, producer) {
  container.style.position = 'relative';
  const btn = document.createElement('button');
  btn.textContent = '⬇'; btn.title = title || 'Download';
  btn.style.cssText =
    'position:absolute;top:4px;right:34px;z-index:6;cursor:pointer;line-height:1;' +
    'border:1px solid var(--border);border-radius:4px;background:var(--bg-secondary);' +
    'color:var(--fg-secondary);font-size:12px;padding:2px 5px;';
  btn.addEventListener('click', async (e) => { e.stopPropagation(); try { await producer(); } catch (err) {} });
  container.appendChild(btn);
}

function nbAddMaximize(container) {
  container.style.position = 'relative';
  const btn = document.createElement('button');
  btn.textContent = '⤢';
  btn.title = 'Maximize (Esc to restore)';
  btn.style.cssText =
    'position:absolute;top:4px;right:6px;z-index:6;cursor:pointer;line-height:1;' +
    'border:1px solid var(--border);border-radius:4px;background:var(--bg-secondary);' +
    'color:var(--fg-secondary);font-size:12px;padding:2px 5px;';
  let saved = null, onKey = null;
  const restore = () => {
    if (saved === null) return;
    container.setAttribute('style', saved); saved = null;
    btn.textContent = '⤢'; btn.title = 'Maximize (Esc to restore)';
    if (onKey) { document.removeEventListener('keydown', onKey); onKey = null; }
    container.appendChild(btn);
    window.dispatchEvent(new Event('resize'));
  };
  const maximize = () => {
    saved = container.getAttribute('style') || '';
    container.style.cssText =
      'position:fixed;inset:0;z-index:1000;margin:0;padding:8px;box-sizing:border-box;' +
      'background:var(--bg-primary);overflow:auto;';
    btn.textContent = '⤡'; btn.title = 'Restore';
    onKey = (e) => { if (e.key === 'Escape') { e.stopPropagation(); restore(); } };
    document.addEventListener('keydown', onKey);
    container.appendChild(btn);   // keep the button on top after cssText reset
    window.dispatchEvent(new Event('resize'));
  };
  btn.addEventListener('click', (e) => { e.stopPropagation(); (saved === null ? maximize : restore)(); });
  container.appendChild(btn);
}

// Restore a viewer's config (saved pivot state if the notebook carried one,
// else DEFAULTCONFIG), register the viewer on its cell for save, and mark the
// notebook dirty whenever the user changes the pivot/sort/filter live.
async function nbApplyViewerConfig(div, viewer, defaultConfig) {
  const wrap = div.closest && div.closest('[data-cell-id]');
  const entry = wrap && notebookCells.get(wrap.dataset.cellId);
  let cfg = defaultConfig;
  if (entry && entry.savedViewConfig) {
    try { cfg = JSON.parse(entry.savedViewConfig); } catch (e) {}
  }
  await viewer.restore(cfg);
  if (entry) {
    entry.viewer = viewer;
    viewer.addEventListener('perspective-config-update', () => { if (nbPanel) nbPanel._markDirty(); });
  }
  nbFitViewer(div, viewer);
  nbAddDownload(div, 'Download the current view as CSV', async () => {
    const view = await viewer.getView();
    const csv = await view.to_csv();
    nbDownload('table.csv', csv, 'text/csv');
  });
}

// Size a grid's container to its actual (post-pivot) row count so a small
// result doesn't get a big empty box; capped so large tables stay scrollable.
// Recomputes when the user pivots/filters. No-op while maximized (fixed inset).
function nbFitViewer(container, viewer) {
  const MIN = 88, MAX = 480, ROW = 22, CHROME = 66;   // header + borders
  const fit = async () => {
    try {
      if (container.style.position === 'fixed') return;   // maximized — leave it
      if (!viewer.getView) return;
      const view = await viewer.getView();
      const rows = await view.num_rows();
      container.style.height =
        Math.max(MIN, Math.min(CHROME + (rows || 0) * ROW, MAX)) + 'px';
    } catch (e) {}
  };
  fit();
  viewer.addEventListener('perspective-config-update', fit);
}

function nbRenderArrow(div, o) {
  const b64 = o.payload || '';
  if (!b64) { div.textContent = 'empty table'; return; }
  div.style.height = '380px';
  div.style.overflow = 'hidden';
  const host = document.createElement('div');
  host.style.cssText = 'width:100%;height:100%;';
  div.appendChild(host);
  // base64 -> ArrayBuffer
  const bin = atob(b64);
  const bytes = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
  nbLoadPerspective()
    .then(async ({ worker }) => {
      const table = await worker.table(bytes.buffer);   // <-- Arrow IPC straight in
      const viewer = document.createElement('perspective-viewer');
      viewer.style.cssText = 'width:100%;height:100%;';
      host.appendChild(viewer);
      await viewer.load(table);
      const dark = document.body.classList.contains('dark');
      await nbApplyViewerConfig(div, viewer, { plugin: 'Datagrid', theme: dark ? 'Pro Dark' : 'Pro Light' });
    })
    .catch((err) => { host.textContent = 'Perspective load failed: ' + err; });
}

// ── Perspective pivot grid — vendored (Apache-2.0), served self-hosted from
// /assets/perspective so grids work fully offline. The ESM modules load their
// WASM via `new URL("../wasm/*.wasm", import.meta.url)`, so the cdn/ + wasm/
// layout under assets/perspective/ must be preserved.
let nbPerspectivePromise = null;
function nbLoadPerspective() {
  if (nbPerspectivePromise) return nbPerspectivePromise;
  const base = '/assets/perspective';
  nbPerspectivePromise = (async () => {
    // Viewer theme + d3fc chart stylesheets (once).
    for (const href of [`${base}/css/themes.css`, `${base}/css/perspective-viewer-d3fc.css`]) {
      const css = document.createElement('link');
      css.rel = 'stylesheet'; css.href = href;
      document.head.appendChild(css);
    }
    // Engine + viewer + plugins. Importing the viewer/plugin modules registers
    // the <perspective-viewer> custom element, the Datagrid, and the d3fc chart
    // suite (bar/line/scatter/heatmap/treemap/…) as selectable plugins.
    const engine = await import(`${base}/cdn/perspective.js`);
    await import(`${base}/cdn/perspective-viewer.js`);
    await import(`${base}/cdn/perspective-viewer-datagrid.js`);
    await import(`${base}/cdn/perspective-viewer-d3fc.js`);
    // Perspective 3.x exports `worker` as a named export; older builds hang it
    // off the default export.
    const mkWorker = engine.worker || (engine.default && engine.default.worker);
    const worker = await mkWorker.call(engine);
    return { worker };
  })().catch((e) => { nbPerspectivePromise = null; throw e; });
  return nbPerspectivePromise;
}

// Render a tabular blob {columns:[...], rows:[[...],...]} as an interactive,
// pivotable Perspective grid.
function nbRenderTable(div, o) {
  const columns = o.columns || [];
  const rows = o.rows || [];
  if (!columns.length || !rows.length) {
    div.textContent = 'empty table';
    return;
  }
  div.style.height = '380px';
  div.style.overflow = 'hidden';
  const host = document.createElement('div');
  host.style.cssText = 'width:100%;height:100%;';
  div.appendChild(host);
  // Row-object form; '' (backend's missing-cell marker) becomes null so
  // Perspective infers a column's type from its present values.
  const data = rows.map((r) => {
    const obj = {};
    columns.forEach((c, i) => { obj[c] = (r[i] === '') ? null : r[i]; });
    return obj;
  });
  nbLoadPerspective()
    .then(async ({ worker }) => {
      const table = await worker.table(data);
      const viewer = document.createElement('perspective-viewer');
      viewer.style.cssText = 'width:100%;height:100%;';
      host.appendChild(viewer);
      await viewer.load(table);
      const dark = document.body.classList.contains('dark');
      await nbApplyViewerConfig(div, viewer, { plugin: 'Datagrid', theme: dark ? 'Pro Dark' : 'Pro Light' });
    })
    .catch((err) => { host.textContent = 'Perspective load failed: ' + err; });
}

// The printed value, collapsed under a toggle (shown when a rich view exists).
function nbRenderValueToggle(outEl, payload) {
  const wrap = document.createElement('div');
  wrap.className = 'nb-value-toggle';
  const toggle = document.createElement('div');
  toggle.textContent = '▸ printed value';
  toggle.style.cssText = 'cursor:pointer;font:11px monospace;color:var(--fg-secondary);padding:2px 8px;user-select:none;';
  const val = document.createElement('div');
  val.style.cssText = 'display:none;white-space:pre-wrap;font-family:monospace;font-size:13px;padding:2px 8px;color:var(--fg-primary);';
  val.textContent = payload;
  toggle.onclick = () => {
    const show = val.style.display === 'none';
    val.style.display = show ? 'block' : 'none';
    toggle.textContent = (show ? '▾' : '▸') + ' printed value';
  };
  wrap.appendChild(toggle); wrap.appendChild(val);
  outEl.appendChild(wrap);
}

function nbRenderTextBlob(outEl, o) {
  const div = document.createElement('div');
  const base = 'white-space:pre-wrap;font-family:monospace;font-size:13px;padding:4px 8px;';
  switch (o.kind) {
    case 'value':  div.style.cssText = base + 'color:var(--fg-primary);'; div.textContent = o.payload; break;
    case 'stdout': div.style.cssText = base + 'color:var(--fg-secondary);'; div.textContent = o.payload; break;
    case 'error':  div.style.cssText = base + 'color:#e06c75;'; div.textContent = o.payload; break;
    case 'markdown':
      div.className = 'nb-md';
      div.style.cssText = 'padding:4px 12px;color:var(--fg-primary);line-height:1.5;font-family:system-ui,-apple-system,sans-serif;';
      div.innerHTML = nbRenderMarkdown(o.payload); break;
    default: div.style.cssText = base + 'color:var(--fg-secondary);'; div.textContent = o.payload;
  }
  outEl.appendChild(div);
}

function nbRenderOutputs(outEl, outputs) {
  outEl.innerHTML = '';
  if (!outputs || outputs.length === 0) { outEl.style.display = 'none'; return; }
  outEl.style.display = 'block';
  const hasRich = outputs.some(o => NB_RICH_KINDS.has(o.kind));
  const preview = !!(nbPanel && nbPanel._preview);
  for (const o of outputs) {
    if (preview && !nbPreviewRenders(o)) {
      nbRenderTextBlob(outEl, { kind: 'omitted',
        payload: '[' + o.kind + ' output hidden: trust this notebook to show it]' });
      continue;
    }
    if (o.kind === 'widget') { nbRenderWidget(outEl, o); }
    else if (NB_RICH_KINDS.has(o.kind)) { nbRenderRich(outEl, o); }
    else if (hasRich && o.kind === 'value') { nbRenderValueToggle(outEl, o.payload); }
    else { nbRenderTextBlob(outEl, o); }
  }
}

// A RegExp that finds SYMBOL as a whole Lisp symbol in cell source. \b is no
// use here: it sees no boundary before the * of *earmuffed* names, so widgets
// bound to them never re-ran their cells. A symbol ends at whitespace, a
// paren, or a quote/backquote/comma character.
function nbSymbolRegExp(symbol) {
  const name = symbol.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
  return new RegExp('(^|[\\s()\'`,@#])' + name + '(?=$|[\\s()\'`,])', 'i');
}

// Debounced reactive re-run: after a widget changes its symbol, re-run every
// cell whose source references that symbol (except the widget's own cell).
const nbReactTimers = {};
function nbReactToWidget(symbol, exceptCellId) {
  if (!nbPanel) return;
  clearTimeout(nbReactTimers[symbol]);
  nbReactTimers[symbol] = setTimeout(() => {
    const re = nbSymbolRegExp(symbol);
    for (const w of nbPanel._cells()) {
      if (w.dataset.cellId === exceptCellId) continue;
      const e = notebookCells.get(w.dataset.cellId);
      if (e && e.textarea && re.test(e.textarea.value)) nbPanel._runCell(w);
    }
  }, 120);
}

// Render an interactive widget control (slider/dropdown/checkbox/text/button)
// bound to a backend symbol; changes push widget-set + reactive re-run.
function nbRenderWidget(outEl, o) {
  const row = document.createElement('div');
  row.style.cssText = 'display:flex;align-items:center;gap:8px;padding:4px 8px;';
  const wrap = outEl.closest && outEl.closest('[data-cell-id]');
  const cellId = wrap ? wrap.dataset.cellId : null;
  const send = (val) => {
    if (nbPanel && nbPanel._preview) return;
    ws.send(JSON.stringify({ type: 'widget-set', symbol: o.symbol, value: val }));
    nbReactToWidget(o.symbol, cellId);
  };
  const label = document.createElement('label');
  label.textContent = o.label || o.symbol;
  label.style.cssText = 'font:12px monospace;color:var(--fg-secondary);min-width:60px;';
  let control, valueEl = null;
  switch (o.control) {
    case 'slider':
      control = document.createElement('input'); control.type = 'range';
      control.min = o.min; control.max = o.max; control.step = o.step; control.value = o.value;
      valueEl = document.createElement('span');
      valueEl.textContent = o.value;
      valueEl.style.cssText = 'font:12px monospace;min-width:40px;';
      control.addEventListener('input', () => { valueEl.textContent = control.value; send(parseFloat(control.value)); });
      break;
    case 'dropdown':
      control = document.createElement('select');
      for (const c of (o.choices || [])) {
        const opt = document.createElement('option');
        opt.value = c; opt.textContent = c; if (c === o.value) opt.selected = true;
        control.appendChild(opt);
      }
      control.addEventListener('change', () => send(control.value));
      break;
    case 'checkbox':
      control = document.createElement('input'); control.type = 'checkbox'; control.checked = !!o.value;
      control.addEventListener('change', () => send(control.checked));
      break;
    case 'text':
      control = document.createElement('input'); control.type = 'text'; control.value = o.value || '';
      control.addEventListener('change', () => send(control.value));
      break;
    case 'button': {
      control = document.createElement('button'); control.textContent = o.label || o.symbol;
      let n = (typeof o.value === 'number') ? o.value : 0;
      control.addEventListener('click', () => { n++; send(n); });
      break;
    }
    default:
      control = document.createElement('span'); control.textContent = '[widget: ' + o.control + ']';
  }
  row.appendChild(label); row.appendChild(control);
  if (valueEl) row.appendChild(valueEl);
  outEl.appendChild(row);
}

// ── Panel ──

class NotebookPanel {
  constructor() {
    this._element = document.createElement('div');
    this._element.style.cssText =
      'position:absolute;inset:0;display:flex;flex-direction:column;' +
      'background:var(--bg-primary);color:var(--fg-primary);overflow:auto;';
    this._cellsEl = null;
    this._path = null;
    this._title = 'Untitled';
  }
  get element() { return this._element; }

  init(params) {
    nbPanel = this;
    const p = params.params || {};
    this._path = p.path || null;
    this._title = p.title || 'Untitled';
    this._preview = !!p.preview;          // opened from a URL: runs nothing until trusted
    this._source = p.source || '';
    // Report view: the notebook as a document (text, controls and results).
    // Edit view shows the cells' code and controls. Saved with the notebook.
    this._report = p.view === 'report';
    this._defaultPath = p.defaultPath || '';
    this._notebookDir = p.notebookDir || '';
    this._selected = null;
    this._dPending = false;
    // Autosave: about 2 s after the last edit, confirmed by the backend.
    this._saves = new NbSaveTracker({
      send: (id) => this._writeNotebook(this._path, id),
      canSave: () => this._canSave(),
      onChange: () => this._renderSaveState()
    });
    let cells = p.cells && p.cells.length ? p.cells : [{ kind: 'code', source: '', outputs: [] }];
    this._build(cells);
    // A report with no saved results would open as bare text, so run it. Only
    // for a notebook already trusted to run: a preview waits for Trust.
    if (this._report && !this._preview &&
        cells.some(c => (c.kind || 'code') === 'code' && (c.source || '').trim() !== '') &&
        !cells.some(c => c.outputs && c.outputs.length)) {
      setTimeout(() => { if (nbPanel === this) this._runAll(); }, 0);
    }
    // Command-mode key handling: the panel is focusable and, when no cell
    // editor is active, keys drive cell selection/insertion/deletion.
    this._element.tabIndex = -1;
    this._element.addEventListener('keydown', (e) => this._onKeyDown(e));
    // Drop a .iclnb or a data file anywhere on the notebook to open it.
    this._element.addEventListener('dragover', (e) => {
      if (e.dataTransfer && Array.from(e.dataTransfer.types || []).includes('Files')) {
        e.preventDefault(); e.dataTransfer.dropEffect = 'copy';
        this._element.style.outline = '2px dashed var(--accent,#4098ff)';
      }
    });
    this._element.addEventListener('dragleave', (e) => {
      if (e.target === this._element) this._element.style.outline = '';
    });
    this._element.addEventListener('drop', (e) => {
      this._element.style.outline = '';
      const files = e.dataTransfer && e.dataTransfer.files;
      if (files && files.length) { e.preventDefault(); this._uploadFile(files[0]); }
    });
  }

  dispose() {
    if (this._saves) this._saves.dispose();
    if (nbPanel === this) nbPanel = null;
  }

  // A preview has no file of its own until it is trusted.
  _canSave() { return !this._preview && !!this._path; }

  // Send a message to the backend, except what a preview must never send.
  _send(msg) {
    if (!nbPreviewAllows(msg.type, this._preview)) return false;
    ws.send(JSON.stringify(msg));
    return true;
  }

  _markDirty() { if (this._saves && !this._preview) this._saves.markDirty(); }

  // Toolbar status: where the notebook saves, and whether it has.
  _renderSaveState() {
    const el = this._dirtyEl;
    if (!el) return;
    const st = this._preview ? 'preview' : (this._saves ? this._saves.state() : 'saved');
    const label = { saved: 'Saved', unsaved: '● Unsaved', saving: 'Saving…',
                    error: '⚠ Not saved (retrying)', preview: 'Preview' }[st];
    el.textContent = label;
    el.style.color = st === 'error' ? '#e06c75' : (st === 'saved' ? 'var(--fg-secondary)' : 'var(--accent,#4098ff)');
    el.title = (this._path ? this._path : 'No file yet') +
      (st === 'error' && this._saves.error ? '\n' + this._saves.error : '');
  }

  // A short message in the toolbar (e.g. an open error).
  _flash(text, isError) {
    if (!this._msgEl) return;
    this._msgEl.textContent = text;
    this._msgEl.style.color = isError ? '#e06c75' : 'var(--fg-secondary)';
    clearTimeout(this._msgTimer);
    this._msgTimer = setTimeout(() => { if (this._msgEl) this._msgEl.textContent = ''; }, 8000);
  }

  // Ask before replacing a notebook with unsaved changes.
  _okToReplace() {
    if (!this._saves || !this._saves.busy()) return true;
    return window.confirm('This notebook has unsaved changes. Open another one anyway?\n' +
      '(The changes will be saved first if possible.)');
  }

  _newNotebook() { if (this._okToReplace()) ws.send(JSON.stringify({ type: 'notebook-new' })); }

  // Open dialog: a path field plus the notebooks and data files the backend lists.
  _openDialog() {
    if (!this._okToReplace()) return;
    const old = document.getElementById('nb-open-overlay');
    if (old) old.remove();
    const ov = document.createElement('div');
    ov.id = 'nb-open-overlay';
    ov.style.cssText = 'position:fixed;top:60px;left:50%;transform:translateX(-50%);width:520px;max-height:70vh;' +
      'overflow:auto;z-index:1000;background:var(--bg-secondary);border:1px solid var(--border);border-radius:6px;' +
      'box-shadow:0 4px 16px rgba(0,0,0,0.3);font:13px system-ui,sans-serif;padding:10px;';
    const row = document.createElement('div');
    row.style.cssText = 'display:flex;gap:6px;margin-bottom:8px;';
    const input = document.createElement('input');
    input.placeholder = 'Path or https:// URL of a notebook or data file';
    input.style.cssText = 'flex:1;padding:4px 6px;';
    const go = () => {
      const v = input.value.trim();
      if (!v) return;
      ov.remove();
      ws.send(JSON.stringify({ type: 'notebook-open', path: v }));
    };
    input.addEventListener('keydown', (e) => {
      if (e.key === 'Enter') { e.preventDefault(); go(); }
      else if (e.key === 'Escape') ov.remove();
    });
    row.appendChild(input);
    row.appendChild(this._button('Open', go, 'Open this path or URL'));
    row.appendChild(this._button('Upload…', () => { ov.remove(); this._pickUpload(); }, 'Upload a file from this computer'));
    row.appendChild(this._button('✕', () => ov.remove(), 'Close'));
    ov.appendChild(row);
    const list = document.createElement('div');
    list.className = 'nb-open-list';
    list.textContent = 'Loading…';
    list.style.color = 'var(--fg-secondary)';
    ov.appendChild(list);
    document.body.appendChild(ov);
    input.focus();
    ws.send(JSON.stringify({ type: 'notebook-list' }));
  }

  _showOpenList(msg) {
    const ov = document.getElementById('nb-open-overlay');
    const list = ov && ov.querySelector('.nb-open-list');
    if (!list) return;
    list.innerHTML = '';
    list.style.color = '';
    const files = msg.files || [];
    if (!files.length) {
      list.textContent = 'No notebooks or data files in ' + (msg.dir || 'the notebook folder') +
        ' or the current directory yet.';
      list.style.color = 'var(--fg-secondary)';
      return;
    }
    for (const f of files) {
      const a = document.createElement('div');
      a.style.cssText = 'padding:3px 6px;cursor:pointer;border-radius:3px;display:flex;gap:8px;';
      a.title = f.path;
      const icon = document.createElement('span');
      icon.textContent = f.kind === 'notebook' ? '📓' : '📄';
      const name = document.createElement('span');
      name.textContent = f.name; name.style.flex = '1';
      const dir = document.createElement('span');
      dir.textContent = f.dir; dir.style.cssText = 'color:var(--fg-secondary);font-size:11px;';
      a.appendChild(icon); a.appendChild(name); a.appendChild(dir);
      a.addEventListener('mouseenter', () => { a.style.background = 'var(--bg-tertiary)'; });
      a.addEventListener('mouseleave', () => { a.style.background = ''; });
      a.addEventListener('click', () => {
        ov.remove();
        ws.send(JSON.stringify({ type: 'notebook-open', path: f.path }));
      });
      list.appendChild(a);
    }
  }

  _pickUpload() {
    if (!this._okToReplace()) return;
    const inp = document.createElement('input');
    inp.type = 'file';
    inp.accept = '.iclnb,.csv,.tsv';
    inp.addEventListener('change', () => { if (inp.files && inp.files[0]) this._uploadFile(inp.files[0], true); });
    inp.click();
  }

  // Send a file to the backend, which stores it in the notebook folder and
  // opens it (an .iclnb as itself, a data file through its template).
  async _uploadFile(file, asked) {
    if (!asked && !this._okToReplace()) return;
    this._flash('Uploading ' + file.name + '…');
    try {
      const data = nbArrayBufferToBase64(await file.arrayBuffer());
      ws.send(JSON.stringify({ type: 'notebook-upload', name: file.name, data }));
    } catch (e) {
      this._flash('Could not read ' + file.name + ': ' + e.message, true);
    }
  }

  // Leave preview mode: from now on cells may run, rich outputs show, and the
  // notebook saves to a file of its own.
  _trust(runAll) {
    if (!this._preview) return;
    this._preview = false;
    if (!this._path) this._path = this._defaultPath || null;
    if (this._bannerEl) { this._bannerEl.remove(); this._bannerEl = null; }
    for (const [, e] of notebookCells) {
      if (e.wrap && e.wrap.dataset.kind === 'code') nbRenderOutputs(e.outputEl, e.outputs || []);
    }
    this._markDirty();
    this._renderSaveState();
    if (runAll) this._runAll();
  }

  // Render a cell's tag chips from its stored tags.
  _renderTags(cellId) {
    const e = notebookCells.get(cellId);
    if (!e || !e.tagsEl) return;
    e.tagsEl.innerHTML = '';
    for (const t of (e.tags || [])) {
      const chip = document.createElement('span');
      chip.textContent = t;
      chip.style.cssText = 'font:10px monospace;background:var(--bg-tertiary,#2a2a2a);' +
        'color:var(--fg-secondary);border:1px solid var(--border);border-radius:8px;padding:0 6px;';
      e.tagsEl.appendChild(chip);
    }
  }

  // Edit a cell's tags (comma/space-separated); persists with the notebook.
  _editTags(wrap) {
    const e = notebookCells.get(wrap.dataset.cellId);
    if (!e) return;
    const current = (e.tags || []).join(', ');
    const input = window.prompt('Cell tags (comma-separated) — e.g. parameters, hide-input, slide:', current);
    if (input == null) return;
    e.tags = Array.from(new Set(input.split(/[,\s]+/).map(s => s.trim()).filter(Boolean)));
    this._renderTags(wrap.dataset.cellId);
    this._applyHideInput(wrap);
    this._markDirty();
  }

  // Toggle the "hide-input" tag and show/hide the cell's editor accordingly.
  _toggleHideInput(wrap) {
    const e = notebookCells.get(wrap.dataset.cellId);
    if (!e) return;
    const hidden = !(e.tags || []).includes('hide-input');
    e.tags = (e.tags || []).filter(t => t !== 'hide-input');
    if (hidden) e.tags.push('hide-input');
    this._applyHideInput(wrap);
    this._renderTags(wrap.dataset.cellId);
    this._markDirty();
  }
  // Reflect the "hide-input" tag: collapse the input to show only output.
  _applyHideInput(wrap) {
    const e = notebookCells.get(wrap.dataset.cellId);
    if (!e) return;
    const hide = (e.tags || []).includes('hide-input');
    // Resting display is the highlighted <pre> for code cells, the textarea for
    // markdown; the code cell's textarea stays hidden (it's just the source store).
    const restEl = e.disp || e.textarea;
    if (restEl) restEl.style.display = hide ? 'none' : '';
    if (e.disp && e.textarea) e.textarea.style.display = 'none';
    if (e.termDiv) e.termDiv.style.display = hide ? 'none' : '';
  }

  // Send the notebook to the backend to save at PATH. SAVE-ID matches the
  // reply to this request (see NbSaveTracker). OPTS.quick skips the async
  // Perspective config capture, for a last save while the panel is replaced.
  async _writeNotebook(path, saveId, opts) {
    const quick = opts && opts.quick;
    // Snapshot everything synchronously first, so later edits don't leak in.
    const cells = [];
    const viewers = [];
    for (const w of this._cellsEl.querySelectorAll('[data-cell-id]')) {
      const entry = notebookCells.get(w.dataset.cellId);
      const cell = { kind: w.dataset.kind, source: w.querySelector('textarea').value };
      if (entry && entry.tags && entry.tags.length) cell.tags = entry.tags;
      if (w.dataset.kind === 'code' && entry) {
        cell.outputs = nbOutputsForSave(entry.outputs);
        if (entry.execCount) cell.execCount = entry.execCount;
        if (entry.savedViewConfig) cell.viewConfig = entry.savedViewConfig;
        // Capture the live Perspective grid config (pivots/sort/filter/aggregates)
        // so it survives save/reopen. A cell has a viewer only after it has run.
        if (!quick && entry.viewer && entry.viewer.save) viewers.push([cell, entry.viewer]);
      }
      cells.push(cell);
    }
    for (const [cell, viewer] of viewers) {
      try { cell.viewConfig = JSON.stringify(await viewer.save()); } catch (e) {}
    }
    const msg = { type: 'save-notebook', path, title: this._title, cells,
                  view: this._report ? 'report' : 'edit' };
    if (saveId != null) msg.saveId = saveId;
    ws.send(JSON.stringify(msg));
  }

  // Run-and-advance: edit the next cell, creating a trailing code cell if none.
  _advanceFrom(wrap) {
    const next = wrap.nextElementSibling;
    if (next && next.dataset && next.dataset.cellId) {
      if (next.dataset.kind === 'code') this._startIclEdit(next);
      else { const ta = next.querySelector('textarea'); if (ta) { this._editMarkdown(next); } }
    } else {
      this._insertAndEditAfter(wrap);
    }
  }

  // Run-and-insert: add a fresh code cell after WRAP and edit it.
  _insertAndEditAfter(wrap) {
    const w = this._appendCell('code', '', [], wrap);
    this._startIclEdit(w);
  }

  // Open the real ICL editor (an xterm bound to a backend editor session)
  // for a code cell, seeded with its current source.
  _startIclEdit(wrap) {
    const entry = notebookCells.get(wrap.dataset.cellId);
    if (!entry || entry.term) return;
    entry.textarea.style.display = 'none';
    if (entry.disp) entry.disp.style.display = 'none';
    const termDiv = document.createElement('div');
    termDiv.style.cssText = 'padding:4px 8px;background:var(--bg-primary);';
    wrap.insertBefore(termDiv, entry.outputEl);
    const theme = (typeof terminal !== 'undefined' && terminal && terminal.options)
      ? terminal.options.theme : undefined;
    const initialRows = Math.min(30, Math.max(4, entry.textarea.value.split('\n').length + 1));
    const term = new Terminal({
      cursorBlink: true, fontFamily: "'JetBrains Mono', monospace", fontSize: 13,
      cols: 100, rows: initialRows, theme, convertEol: false
    });
    term.open(termDiv);
    // xterm sends plain \r for both Enter and Shift-Enter; deliver Shift-Enter
    // as the kitty sequence the editor decodes as :shift-enter (submit).
    term.attachCustomKeyEventHandler((e) => {
      // Shift/Ctrl/Alt-Enter all submit; the modifier picks the post-run action.
      if (e.type === 'keydown' && e.key === 'Enter' && (e.shiftKey || e.ctrlKey || e.altKey)) {
        const entry = notebookCells.get(wrap.dataset.cellId);
        if (entry) entry.postRun = e.ctrlKey ? 'inplace' : (e.altKey ? 'insert' : 'advance');
        ws.send(JSON.stringify({ type: 'cell-key', cellId: wrap.dataset.cellId, data: '\x1b[13;2u' }));
        return false;
      }
      return true;
    });
    term.onData(d => ws.send(JSON.stringify({ type: 'cell-key', cellId: wrap.dataset.cellId, data: d })));
    nbWireSymbolInteraction(term, termDiv);
    term.focus();
    entry.term = term;
    entry.termDiv = termDiv;
    ws.send(JSON.stringify({ type: 'edit-cell', cellId: wrap.dataset.cellId, source: entry.textarea.value }));
  }

  // Syntax-highlight a code cell's resting display via the Monaco colorizer.
  // ,sql cells use SQL highlighting; everything else uses Lisp (scheme mode).
  _colorizeCode(entry) {
    const disp = entry && entry.disp;
    if (!disp) return;
    const src = entry.textarea.value || '';
    if (!src.trim()) { disp.textContent = ''; return; }
    const lang = /^\s*,sql\b/i.test(src) ? 'sql' : 'lisp';
    disp.innerHTML = this._highlight(src, lang);
  }

  // Self-contained tokenizer highlighter (no Monaco — it isn't a page global
  // here). Uses the ICL editor's own theme colours (sent on <body> as
  // data-hl-colors) so a resting cell matches the editor. Walks SRC with a
  // per-language regex, wrapping tokens in coloured spans, escaping the rest.
  _hlColors() {
    if (this.__hlc) return this.__hlc;
    let c = {};
    try { c = JSON.parse(document.body.dataset.hlColors || '{}'); } catch (e) { c = {}; }
    this.__hlc = Object.assign(
      { keyword: '#FF79C6', string: '#50FA7B', comment: '#6272A4', number: '#FFB86C',
        package: '#8BE9FD', special: '#BD93F9', paren: '#A8A8A8' }, c);
    return this.__hlc;
  }
  _highlight(src, lang) {
    const esc = s => s.replace(/[&<>]/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;' }[c]));
    const C = this._hlColors();
    const walk = (text, re, styleFor) => {
      let out = '', last = 0, m;
      re.lastIndex = 0;
      while ((m = re.exec(text)) !== null) {
        out += esc(text.slice(last, m.index));
        let gi = 1; while (gi < m.length && m[gi] === undefined) gi++;
        const st = styleFor(gi);
        out += st ? '<span style="' + st + '">' + esc(m[0]) + '</span>' : esc(m[0]);
        last = m.index + m[0].length;
        if (m[0].length === 0) re.lastIndex++;
      }
      return out + esc(text.slice(last));
    };
    const com = 'color:' + C.comment + ';font-style:italic';
    if (lang === 'sql') {
      let mark = '', body = src;
      const mm = /^(\s*,sql\b)/i.exec(src);
      if (mm) { mark = '<span style="color:' + C.special + '">' + esc(mm[1]) + '</span>'; body = src.slice(mm[1].length); }
      const re = /(--[^\n]*)|('(?:''|[^'])*')|(\b\d+(?:\.\d+)?\b)|(\b(?:select|from|where|group|by|order|limit|offset|join|inner|left|right|outer|full|cross|on|using|as|and|or|not|in|is|null|distinct|count|sum|avg|min|max|create|replace|view|table|insert|into|update|delete|values|set|having|union|all|case|when|then|else|end|asc|desc|with|over|partition|between|like)\b)/gi;
      return mark + walk(body, re, gi => ({ 1: com, 2: 'color:' + C.string, 3: 'color:' + C.number, 4: 'color:' + C.keyword }[gi]));
    }
    // Lisp: comment | string | keyword-symbol(:foo) | package-prefix(pkg:) |
    //       number | defining/special forms | parens
    const re = /(;[^\n]*)|("(?:\\.|[^"\\])*")|((?<![\w:.\-]):[A-Za-z0-9\-*+!?/<>=]+)|(\b[A-Za-z][A-Za-z0-9\-*+!?/<>=.]*:)|(\b-?\d+(?:\.\d+)?\b)|(\b(?:defun|defmacro|defvar|defparameter|defmethod|defgeneric|defclass|defstruct|defpackage|in-package|lambda|let\*?|flet|labels|progn|prog1|if|when|unless|cond|case|ecase|typecase|loop|dolist|dotimes|do|setf|setq|push|pop|incf|decf|return-from|block|multiple-value-bind|destructuring-bind|handler-case|handler-bind|unwind-protect|ignore-errors|with-open-file|quote|function)\b)|([()])/g;
    return walk(src, re, gi => ({ 1: com, 2: 'color:' + C.string, 3: 'color:' + C.special, 4: 'color:' + C.package, 5: 'color:' + C.number, 6: 'color:' + C.keyword, 7: 'color:' + C.paren }[gi]));
  }

  _button(label, fn, title) {
    const b = document.createElement('button');
    b.type = 'button';
    b.textContent = label;
    b.title = title || label;
    b.style.cssText =
      'font:12px sans-serif;padding:3px 8px;cursor:pointer;border:1px solid var(--border);' +
      'border-radius:4px;background:var(--bg-tertiary);color:var(--fg-primary);position:relative;z-index:3;';
    // Keep the click from reaching an underlying cell editor / terminal.
    b.addEventListener('mousedown', (e) => e.stopPropagation());
    b.addEventListener('click', (e) => { e.stopPropagation(); fn(); });
    return b;
  }

  _build(cells) {
    this._element.innerHTML = '';
    const bar = document.createElement('div');
    bar.style.cssText =
      'display:flex;flex-wrap:wrap;gap:8px;padding:6px 8px;border-bottom:1px solid var(--border);' +
      'position:sticky;top:0;background:var(--bg-secondary);z-index:1;';
    bar.className = 'nb-toolbar';
    this._viewBtn = this._button('', () => this._setReport(!this._report), '');
    bar.appendChild(this._viewBtn);
    bar.appendChild(this._button('New', () => this._newNotebook(), 'Start a new, empty notebook'));
    bar.appendChild(this._button('Open…', () => this._openDialog(), 'Open a notebook or data file (path, URL or upload)'));
    bar.appendChild(this._button('Upload…', () => this._pickUpload(), 'Upload a .iclnb or a data file (or drop one on the notebook)'));
    bar.appendChild(this._button('+ Code', () => this._addCell('code'), 'Add a code cell'));
    bar.appendChild(this._button('+ Markdown', () => this._addCell('markdown'), 'Add a markdown cell'));
    bar.appendChild(this._button('Run all', () => this._runAll(), 'Run every cell'));
    bar.appendChild(this._button('Run ↑', () => { const c = this._selectedOrFirst(); if (c) this._runAbove(c); }, 'Run all cells above the selected cell'));
    bar.appendChild(this._button('Run ↓', () => { const c = this._selectedOrFirst(); if (c) this._runBelow(c); }, 'Run the selected cell and everything below'));
    bar.appendChild(this._button('⏹ Interrupt', () => ws.send(JSON.stringify({ type: 'notebook-interrupt' })), 'Interrupt the running cell'));
    bar.appendChild(this._button('⟳ Restart', () => this._send({ type: 'notebook-restart' }), 'Restart the backend image'));
    bar.appendChild(this._button('⟳▶ Run all', () => this._send({ type: 'notebook-restart', runAll: true }), 'Restart the image and run all cells'));
    bar.appendChild(this._button('⟳↓ below', () => { const c = this._selectedOrFirst(); if (c) this._restartRunBelow(c); }, 'Restart the image and run the selected cell and below'));
    bar.appendChild(this._button('Contents', () => this._toggleToc(), 'Toggle the table of contents'));
    bar.appendChild(this._button('Variables', () => ws.send(JSON.stringify({ type: 'notebook-vars' })), 'Inspect notebook-defined variables & functions'));
    bar.appendChild(this._button('Clear outputs', () => this._clearAllOutputs(), 'Clear all cell outputs'));
    bar.appendChild(this._button('Find', () => this._openFind(), 'Find & replace across cells'));
    bar.appendChild(this._button('Save', () => this._save(), 'Save the notebook (.iclnb)'));
    bar.appendChild(this._button('→.lisp', () => this._exportLisp(), 'Export to a loadable .lisp file'));
    bar.appendChild(this._button('→html', () => this._exportHtml(), 'Export to a self-contained HTML file'));
    bar.appendChild(this._button('→slides', () => this._exportSlides(), 'Export a reveal.js slide deck (use slide/subslide/fragment/notes/skip tags)'));
    // Report view keeps only what a reader needs: the view switch, Run all
    // and Contents. Everything else edits the notebook.
    for (const b of bar.children) {
      if (b !== this._viewBtn && !['Run all', 'Contents'].includes(b.textContent)) {
        b.classList.add('nb-edit-only');
      }
    }
    this._msgEl = document.createElement('span');
    this._msgEl.style.cssText = 'margin-left:auto;font:12px sans-serif;align-self:center;';
    bar.appendChild(this._msgEl);
    this._pathEl = document.createElement('span');
    this._pathEl.className = 'nb-path nb-edit-only';
    this._pathEl.style.cssText = 'font:11px monospace;color:var(--fg-secondary);align-self:center;' +
      'max-width:32ch;overflow:hidden;text-overflow:ellipsis;white-space:nowrap;direction:rtl;';
    this._pathEl.textContent = this._path || (this._preview ? this._source : '');
    this._pathEl.title = this._path || this._source || '';
    bar.appendChild(this._pathEl);
    this._dirtyEl = document.createElement('span');
    this._dirtyEl.className = 'nb-save-state';
    this._dirtyEl.style.cssText = 'padding:0 8px;font:12px sans-serif;align-self:center;';
    bar.appendChild(this._dirtyEl);
    this._renderSaveState();
    this._element.appendChild(bar);

    if (this._preview) {
      const b = document.createElement('div');
      b.className = 'nb-preview-banner';
      b.style.cssText = 'display:flex;gap:8px;align-items:center;padding:8px 10px;' +
        'background:var(--bg-tertiary);border-bottom:1px solid var(--border);font:13px system-ui,sans-serif;';
      const t = document.createElement('span');
      t.style.flex = '1';
      t.textContent = 'Read-only preview of ' + (this._source || 'a notebook from the web') +
        '. Nothing runs, and HTML, SVG and chart outputs stay hidden, until you trust it.';
      b.appendChild(t);
      b.appendChild(this._button('Trust', () => this._trust(false), 'Allow this notebook to run and show all outputs'));
      b.appendChild(this._button('Trust & Run all', () => this._trust(true), 'Trust this notebook and run every cell'));
      this._bannerEl = b;
      this._element.appendChild(b);
    }

    this._cellsEl = document.createElement('div');
    this._cellsEl.className = 'nb-cells';
    this._cellsEl.style.cssText = 'flex:1;padding:8px;';
    this._element.appendChild(this._cellsEl);
    this._applyReport();

    for (const c of cells) {
      const w = this._appendCell(c.kind || 'code', c.source || '', c.outputs || [], undefined, c.viewConfig, c.tags);
      const e = notebookCells.get(w.dataset.cellId);
      if (e && c.execCount) { e.execCount = c.execCount; if (e.execEl) e.execEl.textContent = '[' + c.execCount + ']'; }
    }
  }

  // Switch between the report view and the edit view.
  _setReport(on) {
    this._report = !!on;
    this._applyReport();
    this._markDirty();          // the view is saved with the notebook
  }
  _applyReport() {
    this._element.classList.toggle('nb-report', !!this._report);
    if (this._viewBtn) {
      this._viewBtn.textContent = this._report ? 'Edit' : 'Report';
      this._viewBtn.title = this._report
        ? 'Show the code cells and editing controls'
        : 'Read the notebook as a document: text, controls and results';
    }
    // "Click to edit" is true of rendered markdown only in the edit view.
    for (const w of this._cells()) {
      const e = notebookCells.get(w.dataset.cellId);
      if (e && w.dataset.kind === 'markdown') e.outputEl.title = this._report ? '' : 'Click to edit';
    }
    if (this._report) {
      // Leave any cell editor and selection behind.
      for (const w of this._cells()) { w.style.outline = ''; w.classList.remove('nb-show-code'); }
      this._selected = null;
    }
  }

  _appendCell(kind, source, outputs, afterEl, viewConfig, tags) {
    const cellId = nbNewCellId();
    const wrap = document.createElement('div');
    wrap.dataset.cellId = cellId;
    wrap.dataset.kind = kind;
    wrap.className = 'nb-cell';
    wrap.style.cssText =
      'margin-bottom:10px;border:1px solid var(--border);border-radius:6px;overflow:hidden;';

    // header row: exec badge + kind + controls
    const head = document.createElement('div');
    head.className = 'nb-cell-head';
    head.style.cssText =
      'display:flex;align-items:center;gap:6px;padding:2px 6px;background:var(--bg-secondary);' +
      'font:11px monospace;color:var(--fg-secondary);position:relative;z-index:2;';
    const exec = document.createElement('span');
    exec.style.cssText = 'min-width:34px;';
    exec.textContent = '';
    const kindLabel = document.createElement('span');
    kindLabel.textContent = kind;
    kindLabel.style.cssText = 'flex:1;';
    // Per-cell execution time (filled in on cell-result).
    const timeEl = document.createElement('span');
    timeEl.style.cssText = 'color:var(--fg-secondary);opacity:0.7;margin-right:6px;';
    // Cell tags (chips) + editor.
    const tagsEl = document.createElement('span');
    tagsEl.style.cssText = 'display:inline-flex;gap:4px;margin-right:6px;';
    head.appendChild(exec);
    head.appendChild(kindLabel);
    head.appendChild(timeEl);
    head.appendChild(tagsEl);
    head.appendChild(this._button('🏷', () => this._editTags(wrap), 'Edit cell tags'));
    head.appendChild(this._button('Run', () => this._runCell(wrap), 'Run this cell'));
    head.appendChild(this._button('▾', (function () {
      const o = notebookCells.get(cellId).outputEl;
      o.dataset.collapsed = o.dataset.collapsed === '1' ? '' : '1';
      o.style.display = (o.dataset.collapsed === '1' || !o.firstChild) ? 'none' : 'block';
    }), 'Collapse/expand output'));
    head.appendChild(this._button('⊟', () => this._toggleHideInput(wrap), 'Hide/show input (only output)'));
    head.appendChild(this._button('∅', () => this._clearCellOutput(wrap), "Clear this cell's output"));
    head.appendChild(this._button('↑', () => this._moveCell(wrap, -1), 'Move cell up'));
    head.appendChild(this._button('↓', () => this._moveCell(wrap, 1), 'Move cell down'));
    head.appendChild(this._button('⧉', () => this._duplicateCell(wrap), 'Duplicate cell'));
    head.appendChild(this._button('✕', () => this._removeCell(wrap), 'Delete cell'));
    // Clicking the header (not a button — those stopPropagation) selects the cell.
    head.addEventListener('click', () => this._selectCell(wrap));

    // input textarea
    const ta = document.createElement('textarea');
    ta.value = source;
    ta.spellcheck = false;
    ta.style.cssText =
      'width:100%;box-sizing:border-box;border:none;outline:none;resize:vertical;' +
      'min-height:2.4em;padding:6px 8px;font-family:monospace;font-size:13px;' +
      'background:var(--bg-primary);color:var(--fg-primary);';
    ta.addEventListener('keydown', (e) => {
      if (e.key === 'Enter' && e.shiftKey) { e.preventDefault(); this._runCell(wrap); }
    });
    // auto-grow
    const grow = () => { ta.style.height = 'auto'; ta.style.height = (ta.scrollHeight + 2) + 'px'; };
    ta.addEventListener('input', grow);
    setTimeout(grow, 0);

    // output (scrollable, capped height for long stdout/tables)
    const out = document.createElement('div');
    out.className = 'nb-cell-output';
    out.style.cssText = 'border-top:1px solid var(--border);display:none;max-height:480px;overflow:auto;';
    nbRenderOutputs(out, outputs);

    if (kind === 'code') {
      // Report view only: a small link, shown on hover, that reveals the code.
      const codeToggle = document.createElement('button');
      codeToggle.type = 'button';
      codeToggle.className = 'nb-code-toggle';
      const label = () => { codeToggle.textContent = wrap.classList.contains('nb-show-code') ? 'Hide code' : 'Show code'; };
      label();
      codeToggle.addEventListener('mousedown', (e) => e.stopPropagation());
      codeToggle.addEventListener('click', (e) => {
        e.stopPropagation();
        wrap.classList.toggle('nb-show-code');
        label();
      });
      wrap.appendChild(codeToggle);
    }
    wrap.appendChild(head);
    wrap.appendChild(ta);
    wrap.appendChild(out);
    notebookCells.set(cellId, { outputEl: out, execEl: exec, timeEl, tagsEl,
                                outputs: kind === 'code' ? (outputs || []) : [], execCount: null,
                                tags: Array.isArray(tags) ? tags.slice() : [], textarea: ta, wrap,
                                viewer: null, savedViewConfig: viewConfig || null });
    this._renderTags(cellId);
    this._applyHideInput(wrap);

    if (kind === 'markdown') {
      out.style.cursor = 'pointer';
      out.title = this._report ? '' : 'Click to edit';
      out.addEventListener('click', () => { if (!this._report) this._editMarkdown(wrap); });
      ta.addEventListener('blur', () => { if (ta.value.trim() !== '') this._renderMarkdown(wrap); });
      if (source.trim() !== '') this._renderMarkdown(wrap);
    } else {
      // Code cell: a syntax-highlighted <pre> is the resting display (so cells
      // stay highlighted when not being edited); clicking it opens the real ICL
      // editor. The hidden textarea remains the source-of-truth.
      ta.readOnly = true;
      ta.style.display = 'none';
      const disp = document.createElement('pre');
      disp.className = 'nb-code-display';
      disp.style.cssText =
        "margin:0;padding:6px 8px;font-family:'JetBrains Mono', monospace;font-size:13px;" +
        'line-height:1.2;white-space:pre-wrap;word-break:break-word;' +
        'background:var(--bg-primary);color:var(--fg-primary);' +
        'cursor:text;min-height:1.4em;overflow:auto;';
      disp.title = 'Click to edit in the ICL editor';
      // In the report view the code is for reading (and selecting), not editing.
      disp.addEventListener('mousedown', (e) => {
        if (this._report) return;
        e.preventDefault(); this._startIclEdit(wrap);
      });
      wrap.insertBefore(disp, out);
      const entry = notebookCells.get(cellId);
      if (entry) { entry.disp = disp; this._colorizeCode(entry); }
      // The display exists only now, so a hide-input tag loaded from the file
      // has to be applied again here; the call above found nothing to hide.
      this._applyHideInput(wrap);
    }

    if (afterEl && afterEl.nextSibling) {
      this._cellsEl.insertBefore(wrap, afterEl.nextSibling);
    } else if (afterEl) {
      this._cellsEl.appendChild(wrap);
    } else {
      this._cellsEl.appendChild(wrap);
    }
    return wrap;
  }

  _addCell(kind) {
    const active = document.activeElement;
    const afterEl = active && active.closest ? active.closest('[data-cell-id]') : null;
    const w = this._appendCell(kind, '', [], afterEl);
    if (kind === 'markdown') {
      const ta = w.querySelector('textarea');
      if (ta) ta.focus();
    } else {
      this._startIclEdit(w);   // open the ICL editor for a fresh code cell
    }
    this._markDirty();
  }

  _removeCell(wrap) {
    notebookCells.delete(wrap.dataset.cellId);
    wrap.remove();
    this._markDirty();
  }

  _clearCellOutput(wrap) {
    const e = notebookCells.get(wrap.dataset.cellId);
    if (!e) return;
    // A markdown cell's "output" is its own rendering, not a result to clear.
    if (wrap.dataset.kind === 'markdown') return;
    e.outputEl.innerHTML = ''; e.outputEl.style.display = 'none';
    if (e.execEl) { e.execEl.textContent = ''; e.execEl.style.color = ''; }
    e.outputs = []; e.execCount = null;
    this._markDirty();
  }

  _clearAllOutputs() {
    for (const w of this._cellsEl.querySelectorAll('[data-cell-id]')) this._clearCellOutput(w);
  }

  _moveCell(wrap, dir) {
    const sib = dir < 0 ? wrap.previousElementSibling : wrap.nextElementSibling;
    if (!(sib && sib.dataset && sib.dataset.cellId)) return;
    if (dir < 0) this._cellsEl.insertBefore(wrap, sib);
    else this._cellsEl.insertBefore(sib, wrap);
    this._markDirty();
  }

  _duplicateCell(wrap) {
    const e = notebookCells.get(wrap.dataset.cellId);
    this._appendCell(wrap.dataset.kind, e.textarea.value, [], wrap);
    this._markDirty();
  }

  _cells() { return Array.from(this._cellsEl.querySelectorAll('[data-cell-id]')); }

  // Select a cell for command mode (highlight + focus the panel for keys).
  _selectCell(wrap) {
    if (!wrap) return;
    for (const w of this._cells()) w.style.outline = '';
    wrap.style.outline = '2px solid var(--accent, #4098ff)';
    this._selected = wrap;
    wrap.scrollIntoView({ block: 'nearest' });
    this._element.focus();
  }

  // Change a cell between :code and :markdown by rebuilding it in place.
  _setCellKind(wrap, kind) {
    if (wrap.dataset.kind === kind) return;
    const src = notebookCells.get(wrap.dataset.cellId).textarea.value;
    const w = this._appendCell(kind, src, [], wrap);
    this._removeCell(wrap);
    this._selectCell(w);
    this._markDirty();
  }

  // Command-mode keyboard shortcuts (active only when no editor is focused).
  _onKeyDown(e) {
    // The report view has no cell selection to drive and nothing to edit.
    if (this._report) return;
    if ((e.ctrlKey || e.metaKey) && (e.key === 'f' || e.key === 'F')) {
      e.preventDefault(); this._openFind(); return;
    }
    const editing = this._cells().some(w => notebookCells.get(w.dataset.cellId)?.term)
      || (document.activeElement && document.activeElement.tagName === 'TEXTAREA'
          && document.activeElement.style.display !== 'none');
    if (editing) return;
    const sel = this._selected;
    const list = this._cells();
    const idx = sel ? list.indexOf(sel) : -1;
    const k = e.key;
    if (k === 'd') {
      if (this._dPending) {                       // dd -> delete
        this._dPending = false;
        if (sel) { const nx = sel.nextElementSibling || sel.previousElementSibling; this._removeCell(sel); this._selectCell((nx && nx.dataset && nx.dataset.cellId) ? nx : this._cells()[0]); }
        e.preventDefault();
      } else { this._dPending = true; setTimeout(() => { this._dPending = false; }, 600); }
      return;
    }
    this._dPending = false;
    switch (k) {
      case 'Enter':
        if (sel) { e.preventDefault(); if (sel.dataset.kind === 'code') this._startIclEdit(sel); else this._editMarkdown(sel); }
        break;
      case 'ArrowDown': case 'j':
        if (idx >= 0 && idx < list.length - 1) { this._selectCell(list[idx + 1]); e.preventDefault(); }
        break;
      case 'ArrowUp': case 'k':
        if (idx > 0) { this._selectCell(list[idx - 1]); e.preventDefault(); }
        break;
      case 'a': { const w = this._appendCell('code', '', [], sel); if (sel) this._cellsEl.insertBefore(w, sel); this._selectCell(w); this._markDirty(); e.preventDefault(); break; }
      case 'b': { const w = this._appendCell('code', '', [], sel); this._selectCell(w); this._markDirty(); e.preventDefault(); break; }
      case 'm': if (sel) { this._setCellKind(sel, 'markdown'); e.preventDefault(); } break;
      case 'y': if (sel) { this._setCellKind(sel, 'code'); e.preventDefault(); } break;
    }
  }

  // Toggle a table of contents built from markdown-cell headings.
  _toggleToc() {
    const existing = this._element.querySelector('.nb-toc');
    if (existing) { existing.remove(); return; }
    const toc = document.createElement('div');
    toc.className = 'nb-toc';
    toc.style.cssText = 'padding:8px 12px;border-bottom:1px solid var(--border);background:var(--bg-secondary);font-family:system-ui,sans-serif;font-size:13px;';
    const title = document.createElement('div');
    title.textContent = 'Contents'; title.style.cssText = 'font-weight:bold;margin-bottom:4px;';
    toc.appendChild(title);
    let found = false;
    for (const w of this._cellsEl.querySelectorAll('[data-cell-id]')) {
      if (w.dataset.kind !== 'markdown') continue;
      for (const line of (w.querySelector('textarea').value || '').split('\n')) {
        const m = line.match(/^(#{1,6})\s+(.*)$/);
        if (!m) continue;
        found = true;
        const a = document.createElement('a');
        a.textContent = m[2]; a.href = '#';
        a.style.cssText = 'display:block;padding-left:' + ((m[1].length - 1) * 14) + 'px;color:var(--fg-primary);text-decoration:none;cursor:pointer;';
        a.onclick = (e) => { e.preventDefault(); w.scrollIntoView({ behavior: 'smooth', block: 'start' }); };
        toc.appendChild(a);
      }
    }
    if (!found) {
      const n = document.createElement('div');
      n.textContent = '(no markdown headings)'; n.style.color = 'var(--fg-secondary)';
      toc.appendChild(n);
    }
    this._element.insertBefore(toc, this._cellsEl);
  }

  // Show the rendered markdown, hide the editor (Jupyter-style).
  _renderMarkdown(wrap) {
    const entry = notebookCells.get(wrap.dataset.cellId);
    nbRenderOutputs(entry.outputEl, [{ kind: 'markdown', payload: entry.textarea.value }]);
    entry.textarea.style.display = 'none';
    entry.outputEl.style.borderTop = 'none';
  }

  // Reveal the editor for a markdown cell.
  _editMarkdown(wrap) {
    const entry = notebookCells.get(wrap.dataset.cellId);
    entry.textarea.style.display = '';
    entry.outputEl.style.display = 'none';
    entry.textarea.focus();
  }

  _runCell(wrap) {
    const cellId = wrap.dataset.cellId;
    const kind = wrap.dataset.kind;
    if (kind === 'markdown') { this._renderMarkdown(wrap); return; }
    if (this._preview) { this._flash('This is a preview: choose Trust to run cells.'); return; }
    const entry = notebookCells.get(cellId);
    // Nothing to run in a blank cell: it gets no number and no timing.
    if (entry && !entry.term && wrap.querySelector('textarea').value.trim() === '') {
      this._clearCellOutput(wrap);
      if (entry.timeEl) entry.timeEl.textContent = '';
      return;
    }
    if (entry && entry.term) {
      // Being edited in the ICL editor: submit it (same path as Shift-Enter).
      ws.send(JSON.stringify({ type: 'cell-key', cellId, data: '\x1b[13;2u' }));
      return;
    }
    // Mark the cell running/queued until its result arrives.
    if (entry && entry.execEl) { entry.execEl.textContent = '[*]'; entry.execEl.style.color = 'var(--accent, #4098ff)'; }
    wrap.classList.add('nb-running');     // the report view dims a cell until its result arrives
    this._send({ type: 'run-cell', cellId, kind, source: wrap.querySelector('textarea').value });
  }

  // Run CELLS in order, one at a time, and stop at the first that fails: the
  // cells after it usually depend on it.
  _runSequence(cells) {
    this._runQueue = cells.slice();
    this._runWaiting = null;
    this._runNext();
  }
  _runNext() {
    while (this._runQueue && this._runQueue.length) {
      const w = this._runQueue.shift();
      if (!w.isConnected) continue;
      const entry = notebookCells.get(w.dataset.cellId);
      this._runCell(w);
      // Wait only for a cell that was actually sent to the backend.
      if (entry && entry.execEl && entry.execEl.textContent === '[*]') {
        this._runWaiting = w.dataset.cellId;
        return;
      }
    }
    this._runQueue = null;
    this._runWaiting = null;
  }
  // Called for every cell-result.
  _cellFinished(cellId, failed) {
    if (this._runWaiting !== cellId) return;
    this._runWaiting = null;
    if (failed) {
      const skipped = this._runQueue ? this._runQueue.length : 0;
      this._runQueue = null;
      if (skipped) this._flash('Stopped at a failed cell; ' + skipped + ' cell' + (skipped === 1 ? '' : 's') + ' not run.');
      return;
    }
    this._runNext();
  }

  _runAll() {
    this._runSequence(Array.from(this._cellsEl.querySelectorAll('[data-cell-id]')));
  }

  // Run every cell above the given one (exclusive).
  _runAbove(wrap) {
    const cs = this._cells(), i = cs.indexOf(wrap);
    this._runSequence(cs.slice(0, Math.max(i, 0)));
  }
  // Run the given cell and every cell below it (inclusive).
  _runBelow(wrap) {
    const cs = this._cells(), i = cs.indexOf(wrap);
    if (i < 0) return;
    this._runSequence(cs.slice(i));
  }
  // Restart the backend, then run the selected cell and everything below.
  _restartRunBelow(wrap) {
    this._pendingRunBelowId = wrap && wrap.dataset ? wrap.dataset.cellId : null;
    this._send({ type: 'notebook-restart', runBelow: true });
  }
  // Selected cell, or the first cell as a sensible default.
  _selectedOrFirst() { return this._selected || this._cells()[0] || null; }

  // ── Find & replace across cells ──
  _ensureFindBar() {
    if (this._findBar) return this._findBar;
    const bar = document.createElement('div');
    bar.style.cssText = 'display:none;gap:6px;align-items:center;padding:6px 8px;' +
      'border-bottom:1px solid var(--border);position:sticky;top:0;background:var(--bg-secondary);z-index:2;';
    const find = document.createElement('input'); find.placeholder = 'Find';
    const repl = document.createElement('input'); repl.placeholder = 'Replace';
    find.style.cssText = repl.style.cssText = 'flex:0 0 180px;padding:2px 6px;';
    const count = document.createElement('span');
    count.style.cssText = 'color:var(--fg-secondary);min-width:70px;font:11px monospace;';
    const refresh = () => {
      this._findRecompute(find.value);
      count.textContent = find.value
        ? (this._findMatches.length ? ((this._findIdx + 1) + '/' + this._findMatches.length + ' cells') : 'no matches')
        : '';
    };
    find.addEventListener('input', () => { this._findIdx = 0; refresh(); });
    find.addEventListener('keydown', (e) => {
      if (e.key === 'Enter') { e.preventDefault(); this._findNext(e.shiftKey ? -1 : 1); refresh(); }
      else if (e.key === 'Escape') { e.preventDefault(); this._closeFind(); }
    });
    bar.appendChild(find);
    bar.appendChild(this._button('◀', () => { this._findNext(-1); refresh(); }, 'Previous match'));
    bar.appendChild(this._button('▶', () => { this._findNext(1); refresh(); }, 'Next match'));
    bar.appendChild(count);
    bar.appendChild(repl);
    bar.appendChild(this._button('Replace all', () => { count.textContent = this._findReplaceAll(find.value, repl.value) + ' replaced'; }, 'Replace all matches across cells'));
    bar.appendChild(this._button('✕', () => this._closeFind(), 'Close'));
    this._findInput = find;
    this._element.insertBefore(bar, this._cellsEl);
    this._findBar = bar; this._findMatches = []; this._findIdx = 0;
    return bar;
  }
  _openFind() { const b = this._ensureFindBar(); b.style.display = 'flex'; this._findInput.focus(); this._findInput.select(); }
  _closeFind() { if (this._findBar) this._findBar.style.display = 'none'; this._element.focus(); }
  _findRecompute(q) {
    this._findMatches = [];
    if (!q) return;
    for (const w of this._cells()) {
      const e = notebookCells.get(w.dataset.cellId);
      if (e && e.textarea && e.textarea.value.includes(q)) this._findMatches.push(w);
    }
    if (this._findIdx >= this._findMatches.length) this._findIdx = 0;
  }
  _findScroll() {
    const w = this._findMatches[this._findIdx];
    if (!w) return;
    w.scrollIntoView({ block: 'center' });
    w.style.outline = '2px solid var(--accent)';
    setTimeout(() => { w.style.outline = ''; }, 700);
  }
  _findNext(dir) {
    if (!this._findMatches.length) this._findRecompute(this._findInput.value);
    if (!this._findMatches.length) return;
    this._findIdx = (this._findIdx + dir + this._findMatches.length) % this._findMatches.length;
    this._findScroll();
  }
  _findReplaceAll(q, r) {
    if (!q) return 0;
    let n = 0;
    for (const w of this._cells()) {
      const e = notebookCells.get(w.dataset.cellId);
      if (!e || !e.textarea || !e.textarea.value.includes(q)) continue;
      const parts = e.textarea.value.split(q);
      n += parts.length - 1;
      e.textarea.value = parts.join(r);
      // If the ICL editor is open on this cell it has the stale text; close it
      // so the (now-updated) resting source shows.
      if (e.term) { try { e.term.dispose(); } catch (x) {} e.term = null; }
      if (e.termDiv) { e.termDiv.remove(); e.termDiv = null; }
      e.textarea.style.display = (e.tags || []).includes('hide-input') ? 'none' : '';
      if (w.dataset.kind === 'markdown') this._renderMarkdown(w);
    }
    if (n) this._markDirty();
    this._findRecompute(q);
    return n;
  }

  _save() {
    const path = window.prompt('Save notebook to path:', this._path || this._defaultPath || 'notebook.iclnb');
    if (!path) return;
    if (this._preview) this._trust(false);   // saving a preview makes it a local notebook
    this._path = path;
    // Title the notebook after the file's base name.
    this._title = path.replace(/^.*\//, '').replace(/\.iclnb$/i, '') || 'Untitled';
    const panel = dockviewApi && dockviewApi.getPanel('notebook');
    if (panel && panel.api && panel.api.setTitle) panel.api.setTitle('Notebook: ' + this._title);
    if (this._pathEl) { this._pathEl.textContent = path; this._pathEl.title = path; }
    this._saves.markDirty();
    this._saves.saveNow();
  }

  // Export to a loadable jupytext-style .lisp (server writes the file).
  _exportLisp() {
    const def = (this._path || 'notebook').replace(/\.iclnb$/i, '') + '.lisp';
    const path = window.prompt('Export to .lisp path:', def);
    if (!path) return;
    const cells = [];
    for (const w of this._cellsEl.querySelectorAll('[data-cell-id]'))
      cells.push({ kind: w.dataset.kind, source: w.querySelector('textarea').value });
    ws.send(JSON.stringify({ type: 'export-notebook', path, format: 'lisp', cells }));
  }

  // Export to a self-contained HTML file (downloaded), capturing the
  // rendered outputs currently in the DOM.
  async _exportHtml() {
    const t = this._title || 'Notebook';
    const parts = ['<!doctype html><html><head><meta charset="utf-8"><title>' + t + '</title>',
      '<style>body{font-family:system-ui,sans-serif;max-width:900px;margin:2em auto;padding:0 1em;line-height:1.5;}',
      'pre{background:#f5f5f5;padding:8px;border-radius:4px;overflow:auto;}',
      'table{border-collapse:collapse;}td,th{border:1px solid #ccc;padding:3px 8px;}',
      '.cell{margin:1.2em 0;}.out{margin-top:.4em;}</style></head><body>',
      '<h1>' + nbEscapeHtml(t) + '</h1>'];
    for (const w of this._cellsEl.querySelectorAll('[data-cell-id]')) {
      const e = notebookCells.get(w.dataset.cellId);
      if (w.dataset.kind === 'markdown') {
        parts.push('<div class="cell">' + nbRenderMarkdown(e.textarea.value) + '</div>');
      } else {
        parts.push('<div class="cell"><pre><code>' + nbEscapeHtml(e.textarea.value) + '</code></pre>');
        if (e.outputEl && e.outputEl.firstChild) parts.push('<div class="out">' + (await nbSnapshotOutputHtml(e)) + '</div>');
        parts.push('</div>');
      }
    }
    parts.push('</body></html>');
    const blob = new Blob([parts.join('\n')], { type: 'text/html' });
    const a = document.createElement('a');
    a.href = URL.createObjectURL(blob);
    a.download = t + '.html';
    a.click();
    setTimeout(() => URL.revokeObjectURL(a.href), 2000);
  }

  // Export a reveal.js slide deck. Slide breaks come from cell tags:
  //   slide/subslide -> new slide, fragment -> incremental reveal within a
  //   slide, notes -> speaker notes, skip -> omit. An untagged notebook makes
  //   one slide per cell.
  async _exportSlides() {
    const t = this._title || 'Notebook';
    const cells = Array.from(this._cellsEl.querySelectorAll('[data-cell-id]')).map(w => {
      const e = notebookCells.get(w.dataset.cellId);
      return { kind: w.dataset.kind, e, tags: (e.tags || []) };
    });
    const SLIDE_TAGS = ['slide', 'subslide', 'fragment', 'notes', 'skip'];
    const anyTagged = cells.some(c => c.tags.some(x => SLIDE_TAGS.includes(x)));
    // Slides are output-forward (a presentation, not a code listing): show the
    // cell's output first (a static snapshot of grids/charts); include the code
    // only when a cell opts in with "show-input", or has no output.
    const cellHtml = async (c) => {
      if (c.kind === 'markdown') return nbRenderMarkdown(c.e.textarea.value);
      const out = (c.e.outputEl && c.e.outputEl.firstChild)
        ? '<div class="nb-out">' + (await nbSnapshotOutputHtml(c.e)) + '</div>' : '';
      const showCode = c.tags.includes('show-input') ||
        (!out && !c.tags.includes('hide-input'));
      const code = showCode
        ? '<pre><code>' + nbEscapeHtml(c.e.textarea.value) + '</code></pre>' : '';
      return out + code;
    };
    const slides = []; let cur = null;
    const start = (html) => { cur = { body: [html], notes: [] }; slides.push(cur); };
    for (const c of cells) {
      const st = SLIDE_TAGS.find(x => c.tags.includes(x)) || (anyTagged ? null : 'slide');
      if (st === 'skip') continue;
      const html = await cellHtml(c);
      if (st === 'notes') { if (!cur) start(''); cur.notes.push(html); continue; }
      if (st === 'slide' || st === 'subslide' || !cur) { start(html); continue; }
      if (st === 'fragment') { cur.body.push('<div class="fragment">' + html + '</div>'); continue; }
      cur.body.push(html);
    }
    const sections = slides.map(s =>
      '<section>' + s.body.join('\n') +
      (s.notes.length ? '<aside class="notes">' + s.notes.join('\n') + '</aside>' : '') +
      '</section>').join('\n');
    const cdn = 'https://cdn.jsdelivr.net/npm/reveal.js@5/dist';
    const html = '<!doctype html><html><head><meta charset="utf-8"><title>' + nbEscapeHtml(t) + '</title>' +
      '<link rel="stylesheet" href="' + cdn + '/reveal.css">' +
      '<link rel="stylesheet" href="' + cdn + '/theme/white.css">' +
      '<style>.reveal pre{width:100%;font-size:0.6em;}.reveal section img{max-height:60vh;}' +
      '.reveal table{font-size:0.6em;}</style></head>' +
      '<body><div class="reveal"><div class="slides">' + sections + '</div></div>' +
      '<script src="' + cdn + '/reveal.js"></script>' +
      '<script>Reveal.initialize({hash:true});</script></body></html>';
    nbDownload(t + '.slides.html', html, 'text/html');
  }
}

// Warn before the tab closes while a notebook has unsaved changes or a save
// is still on its way.
window.addEventListener('beforeunload', (e) => {
  if (nbPanel && nbPanel._saves && nbPanel._saves.busy()) {
    e.preventDefault();
    e.returnValue = '';
  }
});
