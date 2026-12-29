/* v1.19.0: UpSet plot input as an editable multi-column table (Table / Lists switch). Injected into served Xook pages by the /xook mount.
   It only drives the tool's own controls (the hidden "Paste TSV / table" box and the Lists accordion), so Xook files are never changed. */
(function () {
  if (window.__glUpsetTable) return; window.__glUpsetTable = true;
  var KEY = 'data.upset-plot', MODE_KEY = 'gl.upset.mode', MAXC = 8, MINC = 3, MINR = 8;
  var PALETTE = ['#0a66ff', '#e5533d', '#2e9e6b', '#8b5cf6', '#14919b', '#d6409f', '#6366f1', '#b7791f'];

  function el(tag, attrs, kids) {
    var n = document.createElement(tag), k;
    for (k in (attrs || {})) { if (k === 'text') n.textContent = attrs[k]; else if (attrs[k] !== null && attrs[k] !== undefined) n.setAttribute(k, attrs[k]); }
    (kids || []).forEach(function (c) { if (c) n.appendChild(typeof c === 'string' ? document.createTextNode(c) : c); });
    return n;
  }
  function loadState() {
    try { if (window.XK && XK.prefs) return XK.prefs.get(KEY, null); } catch (e) {}
    try { return JSON.parse(localStorage.getItem('xk.' + KEY) || 'null'); } catch (e2) { return null; }
  }
  function split(text) { return String(text || '').split(/[\n\r,;\t]+/).map(function (s) { return s.trim().replace(/^["']+|["']+$/g, '').trim(); }).filter(Boolean); }
  function parseText(text) {
    text = String(text || '').replace(/^\uFEFF/, '').replace(/\r\n?/g, '\n').replace(/\n+$/, '');
    if (!text) return [];
    var lines = text.split('\n');
    var sep = /\t/.test(text) ? '\t' : (lines.length > 1 && /,/.test(lines[0]) ? ',' : null);
    return lines.map(function (l) {
      if (!sep) return [l.trim()];
      if (sep === '\t') return l.split('\t').map(function (c) { return c.trim(); });
      var out = [], cur = '', q = false, i, ch;
      for (i = 0; i < l.length; i++) { ch = l[i];
        if (q) { if (ch === '"') { if (l[i + 1] === '"') { cur += '"'; i++; } else q = false; } else cur += ch; }
        else if (ch === '"') q = true; else if (ch === ',') { out.push(cur.trim()); cur = ''; } else cur += ch; }
      out.push(cur.trim()); return out;
    });
  }

  function enhance(head) {
    var card = head.parentElement;
    if (!card || card.getAttribute('data-gl-ut')) return;
    card.setAttribute('data-gl-ut', '1');
    card.classList.add('gl-up-card');
    var M = [], cols = MINC, timer = 0, ignoreUntil = 0, acc = card.querySelector('.upset-acc');

    function colors() {
      var d = card.querySelectorAll('.upset-acc .upset-dot'), out = [], i;
      for (i = 0; i < MAXC; i++) out.push((d[i] && d[i].style.background) || PALETTE[i % PALETTE.length]);
      return out;
    }
    function normalizeM() {
      var i, r;
      cols = Math.max(MINC, Math.min(MAXC, cols));
      if (!M.length) M.push([]);
      for (i = 0; i < M.length; i++) { M[i] = M[i].slice(0, cols); while (M[i].length < cols) M[i].push(''); }
      for (i = 0; i < cols; i++) if (!String(M[0][i] || '').trim()) M[0][i] = '';
      r = 0; for (i = 1; i < M.length; i++) if (M[i].some(function (c) { return String(c).trim(); })) r = i;
      while (M.length < Math.max(MINR + 1, r + 2)) { var blank = []; for (i = 0; i < cols; i++) blank.push(''); M.push(blank); }
    }
    function pull() {
      var s = loadState(), n, i, rows = 0, lists = [];
      if (!s || !s.lists) {   // nothing saved yet: the tool is showing its built-in sample, so let it save that
        Array.prototype.forEach.call(card.querySelectorAll('.fig-actions button'), function (b) { if (/^load sample/i.test(b.textContent)) { ignoreUntil = Date.now() + 600; b.click(); } });
        s = loadState();
      }
      if (!s || !s.lists) { M = [[]]; cols = MINC; normalizeM(); return; }
      n = Math.max(MINC, Math.min(MAXC, s.count || s.lists.length));
      for (i = 0; i < n; i++) { lists.push(split(s.lists[i])); rows = Math.max(rows, lists[i].length); }
      M = [[]]; cols = n;
      for (i = 0; i < n; i++) M[0].push(((s.names && s.names[i]) || '').trim() || ('Set ' + (i + 1)));
      for (i = 0; i < rows; i++) M.push(lists.map(function (l) { return l[i] || ''; }));
      normalizeM();
    }

    // ---------- UI ----------
    var seg = el('div', { 'class': 'gl-ut-seg', role: 'group', 'aria-label': 'Input mode' });
    var bTable = el('button', { type: 'button', text: 'Table' }), bLists = el('button', { type: 'button', text: 'Lists' });
    seg.appendChild(bTable); seg.appendChild(bLists);
    var box = el('div', { 'class': 'gl-ut' });
    var bar = el('div', { 'class': 'gl-ut-actions' });
    function btn(label, fn, title) { var b = el('button', { type: 'button', 'class': 'btn gl-ut-btn', text: label, title: title || '' }); b.addEventListener('click', fn); bar.appendChild(b); return b; }
    var scroll = el('div', { 'class': 'gl-ut-scroll' }), note = el('p', { 'class': 'gl-ut-note', role: 'status' });
    var fileIn = el('input', { type: 'file', accept: '.csv,.tsv,.txt,text/csv,text/tab-separated-values,text/plain', style: 'display:none' });
    btn('+ Add row', function () { var r = [], i; for (i = 0; i < cols; i++) r.push(''); M.push(r); render(); var ins = scroll.querySelectorAll('tbody tr:last-child input'); if (ins[0]) ins[0].focus(); });
    btn('+ Add set', function () { if (cols >= MAXC) { note.textContent = 'At most 8 sets.'; return; } cols++; M[0][cols - 1] = ''; normalizeM(); render(); schedule(); var h = scroll.querySelectorAll('thead input'); if (h[cols - 1]) h[cols - 1].focus(); });
    btn('Open file', function () { fileIn.click(); }, 'Open a .csv, .tsv or .txt file, or drop one on the table');
    btn('Download CSV', download);
    box.appendChild(bar); box.appendChild(fileIn); box.appendChild(scroll); box.appendChild(note);
    head.parentNode.insertBefore(seg, head); head.parentNode.insertBefore(box, head);

    function setMode(m, silent) {
      card.classList.toggle('gl-mode-table', m === 'table'); card.classList.toggle('gl-mode-lists', m !== 'table');
      bTable.setAttribute('aria-pressed', String(m === 'table')); bLists.setAttribute('aria-pressed', String(m !== 'table'));
      if (!silent) { try { localStorage.setItem(MODE_KEY, m); } catch (e) {} }
      if (m === 'table') { pull(); render(); } else flush();
    }
    bTable.addEventListener('click', function () { setMode('table'); });
    bLists.addEventListener('click', function () { setMode('lists'); });

    function render() {
      normalizeM();
      var cs = colors(), t = el('table', { 'class': 'gl-ut-table' }), hr = el('tr'), i, j, tb = el('tbody');
      hr.appendChild(el('th', { 'class': 'gl-ut-rn' }));
      for (i = 0; i < cols; i++) (function (c) {
        var inp = el('input', { type: 'text', value: M[0][c], placeholder: 'Set ' + (c + 1), 'aria-label': 'Set ' + (c + 1) + ' name', spellcheck: 'false' });
        inp.value = M[0][c]; inp.dataset.r = 0; inp.dataset.c = c;
        var th = el('th', { 'class': 'gl-ut-h' }, [el('span', { 'class': 'gl-ut-dot', style: 'background:' + cs[c] }), inp]);
        if (cols > MINC) { var x = el('button', { type: 'button', 'class': 'gl-ut-x', title: 'Remove this set', text: '\u00d7' }); x.addEventListener('click', function () { M.forEach(function (r) { r.splice(c, 1); }); cols--; render(); schedule(); }); th.appendChild(x); }
        hr.appendChild(th);
      })(i);
      t.appendChild(el('thead', null, [hr]));
      for (j = 1; j < M.length; j++) {
        var tr = el('tr', null, [el('th', { 'class': 'gl-ut-rn', text: String(j) })]);
        for (i = 0; i < cols; i++) { var ci = el('input', { type: 'text', spellcheck: 'false', 'aria-label': 'Row ' + j + ', set ' + (i + 1) }); ci.value = M[j][i]; ci.dataset.r = j; ci.dataset.c = i; tr.appendChild(el('td', null, [ci])); }
        tb.appendChild(tr);
      }
      t.appendChild(tb); scroll.innerHTML = ''; scroll.appendChild(t); updateNote();
    }
    function updateNote() {
      var ci = true, s = loadState(), msgs = [], i, j, seen, n, d, v;
      if (s && s.caseInsensitive === false) ci = false;
      for (i = 0; i < cols; i++) {
        seen = {}; n = 0; d = 0;
        for (j = 1; j < M.length; j++) { v = String(M[j][i] || '').trim(); if (!v) continue; n++; var k = ci ? v.toUpperCase() : v; if (seen[k]) d++; else seen[k] = 1; }
        if (d) msgs.push((M[0][i] || 'Set ' + (i + 1)) + ': ' + d + ' duplicate' + (d === 1 ? '' : 's') + ' counted once');
      }
      note.textContent = msgs.length ? msgs.join(' \u00b7 ') : 'Paste columns from Excel into any cell. Empty cells are ignored and repeated names count once.';
      note.classList.toggle('gl-ut-warn', !!msgs.length);
    }
    function download() {
      normalizeM();
      var q = function (v) { return /[",\r\n]/.test(v) ? '"' + String(v).replace(/"/g, '""') + '"' : String(v); };
      var rows = M.map(function (r, idx) { return r.map(function (c, i) { return q(idx === 0 && !c ? 'Set ' + (i + 1) : c); }).join(','); });
      var a = el('a', { download: 'upset-sets.csv', href: URL.createObjectURL(new Blob([rows.join('\n') + '\n'], { type: 'text/csv;charset=utf-8' })) });
      document.body.appendChild(a); a.click(); setTimeout(function () { URL.revokeObjectURL(a.href); a.remove(); }, 500);
    }

    // ---------- push the table into the tool through its own "Paste TSV / table" box ----------
    function schedule() { clearTimeout(timer); timer = setTimeout(flush, 350); }
    function flush() {
      clearTimeout(timer); timer = 0; normalizeM(); updateNote();
      var ta = card.querySelector('.upset-tsv-box textarea'), go = null, i, j, lines = [];
      Array.prototype.forEach.call(card.querySelectorAll('.upset-tsv-box button'), function (b) { if (/^import/i.test(b.textContent)) go = b; });
      if (!ta || !go) return;
      var any = false;
      for (j = 1; j < M.length; j++) if (M[j].some(function (c) { return String(c).trim(); })) any = true;
      if (!any) { note.textContent = 'Type or paste at least one name to draw the plot.'; return; }
      lines.push(M[0].map(function (c, k) { return String(c).replace(/\t/g, ' ').trim() || 'Set ' + (k + 1); }).join('\t'));
      for (j = 1; j < M.length; j++) lines.push(M[j].map(function (c) { return String(c).replace(/[\t\r\n]+/g, ' ').trim(); }).join('\t'));
      while (lines.length > 1 && !lines[lines.length - 1].replace(/\t/g, '')) lines.pop();
      ignoreUntil = Date.now() + 600;
      ta.value = lines.join('\n');
      go.click();
    }

    // ---------- editing, paste, files ----------
    function place(r0, c0, grid) {
      var i, j;
      if (c0 + Math.max.apply(null, grid.map(function (g) { return g.length; })) > MAXC) note.textContent = 'Only the first 8 sets are kept.';
      for (i = 0; i < grid.length; i++) for (j = 0; j < grid[i].length; j++) {
        var rr = r0 + i, cc = c0 + j; if (cc >= MAXC) continue;
        if (cc >= cols) cols = cc + 1;
        while (M.length <= rr) M.push([]);
        while (M[rr].length <= cc) M[rr].push('');
        for (var k = 0; k < M.length; k++) while (M[k].length < cols) M[k].push('');
        M[rr][cc] = grid[i][j];
      }
    }
    scroll.addEventListener('input', function (e) {
      var t = e.target; if (!t.dataset || t.dataset.r === undefined) return;
      M[+t.dataset.r][+t.dataset.c] = t.value; updateNote(); schedule();
    });
    scroll.addEventListener('paste', function (e) {
      var t = e.target, txt = e.clipboardData && e.clipboardData.getData('text');
      if (!t.dataset || t.dataset.r === undefined || !txt) return;
      if (!/[\t\n]/.test(txt.replace(/\n+$/, ''))) return;   // one value: ordinary paste
      e.preventDefault();
      place(+t.dataset.r, +t.dataset.c, parseText(txt)); render(); flush();
    });
    scroll.addEventListener('keydown', function (e) {
      var t = e.target; if (e.key !== 'Enter' || !t.dataset || t.dataset.r === undefined) return;
      e.preventDefault();
      var r = +t.dataset.r + 1, c = +t.dataset.c;
      if (r >= M.length) { var nr = [], i; for (i = 0; i < cols; i++) nr.push(''); M.push(nr); render(); }
      var nx = scroll.querySelector('input[data-r="' + r + '"][data-c="' + c + '"]'); if (nx) nx.focus();
    });
    function loadFile(f) {
      if (!f) return;
      if (!/\.(csv|tsv|txt)$/i.test(f.name || '') && !/^text\//.test(f.type || '')) { note.textContent = 'Only .csv, .tsv and .txt files can be opened here.'; return; }
      var rd = new FileReader();
      rd.onload = function () {
        var g = parseText(rd.result);
        if (!g.length) { note.textContent = 'That file is empty.'; return; }
        var w = Math.max.apply(null, g.map(function (r) { return r.length; }));
        M = [[]]; cols = Math.max(MINC, Math.min(MAXC, w)); M = g.map(function (r) { return r.slice(0, MAXC); });
        render(); flush();
      };
      rd.onerror = function () { note.textContent = 'That file could not be read.'; };
      rd.readAsText(f);
    }
    fileIn.addEventListener('change', function () { loadFile(fileIn.files && fileIn.files[0]); fileIn.value = ''; });
    ['dragenter', 'dragover'].forEach(function (ev) { box.addEventListener(ev, function (e) { if (e.dataTransfer && Array.prototype.indexOf.call(e.dataTransfer.types || [], 'Files') >= 0) { e.preventDefault(); box.classList.add('gl-ut-drop'); } }); });
    box.addEventListener('dragleave', function (e) { if (!box.contains(e.relatedTarget)) box.classList.remove('gl-ut-drop'); });
    box.addEventListener('drop', function (e) { box.classList.remove('gl-ut-drop'); var f = e.dataTransfer && e.dataTransfer.files && e.dataTransfer.files[0]; if (f) { e.preventDefault(); e.stopPropagation(); loadFile(f); } });

    // The tool rebuilt its accordion (sample data, a list sent from another tool): show the new data.
    if (acc) new MutationObserver(function () {
      if (Date.now() < ignoreUntil || !card.classList.contains('gl-mode-table')) return;
      pull(); render();
    }).observe(acc, { childList: true });

    var mode = 'table'; try { mode = localStorage.getItem(MODE_KEY) === 'lists' ? 'lists' : 'table'; } catch (e) {}
    setMode(mode, true);
  }

  var tick = 0;
  function scan() {
    tick = 0;
    var heads = document.querySelectorAll('.upset-head'), i;
    document.body.classList.toggle('gl-upset', heads.length > 0 || !!document.querySelector('.upset-acc'));
    for (i = 0; i < heads.length; i++) { try { enhance(heads[i]); } catch (e) {} }
  }
  function later() { if (!tick) tick = setTimeout(scan, 60); }
  function start() { scan(); new MutationObserver(later).observe(document.body, { childList: true, subtree: true }); }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start); else start();
})();
