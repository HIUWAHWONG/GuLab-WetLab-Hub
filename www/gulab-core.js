// gulab-core.js (v1.5.0): global keyboard shortcuts and quiet micro-interactions. No framework, no data access.
//   /     focus the search box (on Find; from any other page it opens Find first). Ignored while typing in a field.
//   Esc   close the open drawer or dialog (also dialogs that normally ignore Esc, e.g. forms; the drawer wins over a dialog behind it).
// Zero-confirm actions (-1, Take out, count confirm) are server toasts with Undo; their look lives in gulab-core.css.
(function () {
  'use strict';
  if (window.gulabCore) return; window.gulabCore = true;
  function visible(el) { return !!el && !!(el.offsetWidth || el.offsetHeight || el.getClientRects().length) && getComputedStyle(el).visibility !== 'hidden'; }
  function typing(el) {
    if (!el) return false; var t = (el.tagName || '').toLowerCase();
    return t === 'input' || t === 'textarea' || t === 'select' || el.isContentEditable === true || (el.closest && !!el.closest('.selectize-input'));
  }
  function searchBox() {
    var sel = ['input[id$="all_search"]', '#dash_find', '.inventory-global-find input[type="text"]', '.dataTables_filter input'];
    for (var i = 0; i < sel.length; i++) { var list = document.querySelectorAll(sel[i]); for (var j = 0; j < list.length; j++) if (visible(list[j])) return list[j]; }
    return null;
  }
  function focusSearch(el) { el.focus(); if (el.select) el.select(); el.classList.add('gc-flash'); setTimeout(function () { el.classList.remove('gc-flash'); }, 900); }
  function goFindThenFocus() {
    var nav = document.getElementById('go_inventory'); if (!nav) return false; nav.click();
    var n = 0, h = setInterval(function () { var b = searchBox(); if (b || ++n > 40) { clearInterval(h); if (b) { focusSearch(b); keepFocus(); } } }, 150); return true;
  }
  // the Find page redraws itself once its data arrives and would drop the focus; for 4 s, give it back if nothing else has it
  function keepFocus() {
    var n = 0, h = setInterval(function () { var a = document.activeElement; if (++n > 26 || (a && a !== document.body && typing(a))) return clearInterval(h);
      var b = searchBox(); if (b && (!a || a === document.body)) b.focus(); }, 150);
  }
  function closeTop() {
    var drawer = document.querySelector('.drawer-backdrop .drawer-close, .record-drawer .drawer-close, .drawer-backdrop [id$="close_drawer"]');
    if (visible(drawer)) { drawer.click(); return true; }
    var modals = document.querySelectorAll('.modal.show, .modal.in'); var m = modals[modals.length - 1];
    if (m) {
      var btn = m.querySelector('[data-bs-dismiss="modal"], [data-dismiss="modal"], .btn-close');
      if (btn) { btn.click(); return true; }
      if (window.jQuery) { window.jQuery(m).modal('hide'); return true; }
    }
    return false;
  }
  document.addEventListener('keydown', function (e) {
    if (e.defaultPrevented || e.ctrlKey || e.metaKey || e.altKey) return;
    if (e.key === 'Escape') { if (closeTop()) { e.preventDefault(); e.stopPropagation(); } return; }
    if (e.key === '/' && !typing(e.target)) {
      if (document.querySelector('.modal.show, .modal.in')) return;
      var b = searchBox();
      if (b) { e.preventDefault(); focusSearch(b); } else if (goFindThenFocus()) e.preventDefault();
    }
  }, true);
  // a small "/" hint inside the Find / Dashboard search box
  function hint() {
    var b = searchBox(); if (!b || b.dataset.gcHint) return; var host = b.parentElement; if (!host) return;
    b.dataset.gcHint = '1'; if (getComputedStyle(host).position === 'static') host.style.position = 'relative';
    var k = document.createElement('span'); k.className = 'gc-kbd gc-search-hint'; k.textContent = '/'; host.appendChild(k);
    b.addEventListener('focus', function () { k.style.display = 'none'; }); b.addEventListener('blur', function () { k.style.display = ''; });
  }
  new MutationObserver(function () { clearTimeout(hint.t); hint.t = setTimeout(hint, 200); }).observe(document.documentElement, { childList: true, subtree: true });
})();
