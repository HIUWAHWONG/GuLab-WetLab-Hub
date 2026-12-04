(function () {
  // Long text in table cells is clipped to the column with an ellipsis; hovering shows the full text in a small tooltip.
  var MIN_CHARS = 26;
  var SKIP = '.ln2-log,.ln2-left,.no-clip,.modal';
  var tip = null;
  function ensureTip() {
    if (tip) return tip;
    tip = document.createElement('div');
    tip.className = 'gl-tip';
    document.body.appendChild(tip);
    return tip;
  }
  function mark(settings) {
    var body = settings && settings.nTBody;
    if (!body || !window.jQuery) return;
    if (window.jQuery(settings.nTable).closest(SKIP).length) return;
    var cells = body.querySelectorAll('td');
    for (var i = 0; i < cells.length; i++) {
      var td = cells[i];
      if (td.children.length === 0 && (td.textContent || '').trim().length >= MIN_CHARS) td.classList.add('gl-clip');
    }
    if (!settings._glAdjusted) {
      settings._glAdjusted = true;
      setTimeout(function () {
        try { if (settings.oInstance && settings.oInstance.api) settings.oInstance.api().columns.adjust(); } catch (e) {}
        settings._glAdjusted = false;
      }, 30);
    }
  }
  if (window.jQuery) window.jQuery(document).on('init.dt draw.dt', function (e, settings) { mark(settings); });
  function over(e) {
    var td = e.target && e.target.closest ? e.target.closest('td.gl-clip') : null;
    if (!td) return hide();
    if (td.scrollWidth <= td.clientWidth + 1) return hide();
    var t = ensureTip();
    t.textContent = (td.textContent || '').trim();
    t.style.display = 'block';
    place(e);
  }
  function place(e) {
    if (!tip || tip.style.display !== 'block') return;
    var x = e.clientX + 14, y = e.clientY + 18, w = tip.offsetWidth, h = tip.offsetHeight;
    if (x + w > window.innerWidth - 8) x = Math.max(8, window.innerWidth - w - 8);
    if (y + h > window.innerHeight - 8) y = Math.max(8, e.clientY - h - 12);
    tip.style.left = x + 'px';
    tip.style.top = y + 'px';
  }
  function hide() { if (tip) tip.style.display = 'none'; }
  document.addEventListener('mouseover', over, true);
  document.addEventListener('mousemove', function (e) { if (tip && tip.style.display === 'block') { if (!(e.target.closest && e.target.closest('td.gl-clip'))) hide(); else place(e); } }, true);
  document.addEventListener('scroll', hide, true);
  document.addEventListener('mousedown', hide, true);
})();
