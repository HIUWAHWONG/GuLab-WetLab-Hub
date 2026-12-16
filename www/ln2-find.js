// v1.5.2 Find a vial: result card open/close, x clear button, and the slot pulse after a jump from the card.
(function () {
  function box(el) { return el && el.closest ? el.closest('.ln2-sbox') : null; }
  function input(b) { return b ? b.querySelector('input[type=text], input.form-control') : null; }
  function setClosed(b, c) { if (b) b.classList.toggle('is-closed', !!c); }
  function clearIt(b) {
    var i = input(b); if (!i) return;
    i.value = ''; i.dispatchEvent(new Event('input', { bubbles: true })); i.dispatchEvent(new Event('change', { bubbles: true }));
    if (window.jQuery) window.jQuery(i).trigger('input').trigger('change');
    i.focus();
  }
  document.addEventListener('click', function (e) {
    var x = e.target.closest && e.target.closest('.ln2-sclear'); if (x) { e.preventDefault(); clearIt(box(x)); return; }
    var row = e.target.closest && e.target.closest('.ln2-pop-row'); if (row) { setClosed(box(row), true); return; }   // a hit was picked: close the card, keep the text
    document.querySelectorAll('.ln2-sbox').forEach(function (b) { if (!b.contains(e.target)) setClosed(b, true); });
  });
  document.addEventListener('focusin', function (e) { var b = box(e.target); if (b && e.target.tagName === 'INPUT') setClosed(b, false); });
  document.addEventListener('input', function (e) { var b = box(e.target); if (b) setClosed(b, false); });
  document.addEventListener('keydown', function (e) {
    var b = box(e.target); if (!b || e.key !== 'Escape') return;
    var i = input(b); if (i && i.value && !b.classList.contains('is-closed')) { setClosed(b, true); } else if (i && i.value) { clearIt(b); }
  });
  function pulse(k, tries) {
    var el = document.querySelector('.ln2-slotgrid .ln2-slot[data-k="' + k + '"]');
    // wait until the re-rendered box shows the picked slot as selected (max ~2 s), then pulse it
    if ((!el || !el.classList.contains('is-sel')) && tries < 20) return setTimeout(function () { pulse(k, tries + 1); }, 100);
    if (!el) return;
    el.scrollIntoView({ block: 'nearest', inline: 'nearest' });
    el.classList.remove('is-pulse'); void el.offsetWidth; el.classList.add('is-pulse');
    setTimeout(function () { el.classList.remove('is-pulse'); }, 2800);
  }
  function reg() { if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('ln2_pulse_slot', function (m) { setTimeout(function () { pulse(m.k, 0); }, 120); }); else setTimeout(reg, 100); }
  reg();
})();
