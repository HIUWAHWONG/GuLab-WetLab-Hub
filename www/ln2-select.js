// v1.8.0 LN2 Box map selection: click one slot, drag a rectangle, Ctrl/Cmd-click to add or remove, Shift-click for a rectangle from the last slot.
// Esc or a click on empty space clears the selection. The server only sees the list of selected slot numbers (input$slot_sel).
(function () {
  var drag = null, anchor = null, COLS = 9;
  function gridOf(el) { return el && el.closest ? el.closest('.ln2-slotgrid[data-sel-input]') : null; }
  function slotOf(el) { return el && el.closest ? el.closest('.ln2-slot') : null; }
  function pos(k) { k = parseInt(k, 10); return { r: Math.floor((k - 1) / COLS), c: (k - 1) % COLS }; }
  function selected(g) { return [].slice.call(g.querySelectorAll('.ln2-slot.is-sel')).map(function (x) { return x.getAttribute('data-k'); }); }
  function send(g) { if (window.Shiny) Shiny.setInputValue(g.getAttribute('data-sel-input'), selected(g), { priority: 'event' }); }
  function inRect(k, a, b) {
    var p = pos(k), p1 = pos(a), p2 = pos(b);
    return p.r >= Math.min(p1.r, p2.r) && p.r <= Math.max(p1.r, p2.r) && p.c >= Math.min(p1.c, p2.c) && p.c <= Math.max(p1.c, p2.c);
  }
  function paint(g, base, a, b) {
    [].forEach.call(g.querySelectorAll('.ln2-slot'), function (x) {
      var k = x.getAttribute('data-k'); x.classList.toggle('is-sel', base.indexOf(k) >= 0 || inRect(k, a, b));
    });
  }
  window.ln2ClearSel = function () {
    var g = document.querySelector('.ln2-slotgrid[data-sel-input]'); if (!g) return;
    [].forEach.call(g.querySelectorAll('.is-sel'), function (x) { x.classList.remove('is-sel'); }); anchor = null; send(g);
  };
  document.addEventListener('mousedown', function (e) {
    if (e.button !== 0) return;
    var b = slotOf(e.target), g = gridOf(b); if (!g) return;
    var k = b.getAttribute('data-k'), add = e.ctrlKey || e.metaKey;
    drag = { g: g, start: (e.shiftKey && anchor) ? anchor : k, k: k, add: add, shift: e.shiftKey, moved: false, base: (add || e.shiftKey) ? selected(g) : [] };
    e.preventDefault();   // no text selection while dragging
  });
  document.addEventListener('mouseover', function (e) {
    if (!drag) return; var b = slotOf(e.target); if (!b || gridOf(b) !== drag.g) return;
    var k = b.getAttribute('data-k'); if (k === drag.k && !drag.moved) return;
    drag.moved = true; drag.k = k; paint(drag.g, drag.base, drag.start, k);
  });
  document.addEventListener('mouseup', function () {
    if (!drag) return; var d = drag; drag = null;
    if (d.moved || d.shift) { paint(d.g, d.base, d.start, d.k); if (!d.shift) anchor = d.start; }
    else {
      var el = d.g.querySelector('.ln2-slot[data-k="' + d.k + '"]'), was = el.classList.contains('is-sel'), n = selected(d.g).length;
      if (d.add) el.classList.toggle('is-sel', !was);
      else { [].forEach.call(d.g.querySelectorAll('.is-sel'), function (x) { x.classList.remove('is-sel'); }); if (!(was && n === 1)) el.classList.add('is-sel'); }
      anchor = d.k;
    }
    send(d.g);
  });
  document.addEventListener('click', function (e) {   // a click on empty space deselects (buttons, bars, dialogs and inputs keep the selection)
    var g = document.querySelector('.ln2-slotgrid[data-sel-input]'); if (!g || !g.querySelector('.is-sel')) return;
    if (e.target.closest('.ln2-slotgrid,.ln2-floatbar,.ln2-toolbar,.modal,.modal-backdrop,.shiny-notification,button,a,input,select,textarea,label,.selectize-dropdown,.ln2-p4-nav,.dataTables_wrapper,.ln2-map-side')) return;
    window.ln2ClearSel();
  });
  document.addEventListener('keydown', function (e) {
    if (e.key !== 'Escape' || document.body.classList.contains('modal-open')) return;
    var t = e.target; if (t && /^(INPUT|TEXTAREA|SELECT)$/.test(t.tagName)) return;
    var g = document.querySelector('.ln2-slotgrid[data-sel-input]'); if (!g) return;
    window.ln2ClearSel(); if (window.Shiny) Shiny.setInputValue(g.getAttribute('data-esc-input'), Date.now(), { priority: 'event' });
  });
  function reg() { if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('ln2_clear_sel', function (m) { window.ln2ClearSel(); }); else setTimeout(reg, 100); }
  reg();
})();
