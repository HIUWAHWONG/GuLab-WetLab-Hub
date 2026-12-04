(function () {
  function fit() {
    var page = document.getElementById('main_page'); if (!page || !page.classList.contains('gulab-list-page')) return;
    var bodies = page.querySelectorAll('.dataTables_scrollBody');
    bodies.forEach(function (b) {
      if (b.closest('.modal')) return;
      var top = b.getBoundingClientRect().top;
      var wrap = b.closest('.dataTables_wrapper');
      var below = 0;
      if (wrap) wrap.querySelectorAll('.dataTables_info, .dataTables_paginate, .dataTables_length').forEach(function (e) { below = Math.max(below, e.offsetHeight + 14); });
      var h = Math.max(160, Math.floor(window.innerHeight - top - below - 28));
      if (Math.abs((parseInt(b.style.maxHeight) || 0) - h) > 3) { b.style.maxHeight = h + 'px'; b.style.height = h + 'px'; }
    });
  }
  function fitDash() {
    var left = document.querySelector('.dash-board-left'), card = document.querySelector('.dash-list-card');
    if (!left || !card) return;
    var b = card.querySelector('.dataTables_scrollBody'); if (!b) return;
    var wrap = b.closest('.dataTables_wrapper'), info = wrap && wrap.querySelector('.dataTables_info');
    var below = (info ? info.offsetHeight + 18 : 34) + 12, top = b.getBoundingClientRect().top;
    var stacked = card.getBoundingClientRect().top >= left.getBoundingClientRect().bottom - 10;
    var h = stacked ? 360 : Math.max(200, Math.floor(left.getBoundingClientRect().bottom - top - below));
    if (Math.abs((parseInt(b.style.height) || 0) - h) > 3) { b.style.maxHeight = h + 'px'; b.style.height = h + 'px'; }
    if (!stacked) {
      var diff = Math.round(left.getBoundingClientRect().bottom - card.getBoundingClientRect().bottom);
      if (Math.abs(diff) > 2) { var nh = Math.max(200, b.offsetHeight + diff); b.style.maxHeight = nh + 'px'; b.style.height = nh + 'px'; }
    }
  }
  function fitAll() { fit(); fitDash(); }
  window.addEventListener('resize', fitAll);
  setInterval(fitAll, 600);
  document.addEventListener('shiny:value', function () { setTimeout(fitAll, 150); });
})();

/* gulab_search_clear: every search box gets a clear (x) button */
(function () {
  var RX = /search|find|filter/i;
  function isSearch(el) {
    if (el.closest('.selectize-control,.selectize-input,.irs,.noclear')) return false;
    if (el.closest('.dataTables_filter')) return true;
    return RX.test(el.getAttribute('placeholder') || '') || RX.test(el.id || '');
  }
  function attach(el) {
    if (el.dataset.gcl) return; el.dataset.gcl = '1';
    var wrap = document.createElement('span'); wrap.className = 'gcl-wrap';
    el.parentNode.insertBefore(wrap, el); wrap.appendChild(el);
    var b = document.createElement('button'); b.type = 'button'; b.className = 'gcl-x'; b.title = 'Clear'; b.setAttribute('aria-label', 'Clear search'); b.innerHTML = '&times;';
    wrap.appendChild(b);
    function sync() { wrap.classList.toggle('gcl-has', el.value.length > 0); }
    el.addEventListener('input', sync); el.addEventListener('change', sync);
    b.addEventListener('mousedown', function (e) { e.preventDefault(); });
    b.addEventListener('click', function () {
      el.value = '';
      ['input', 'change'].forEach(function (t) { el.dispatchEvent(new Event(t, { bubbles: true })); });
      if (window.jQuery) { window.jQuery(el).trigger('keyup'); }
      sync(); el.focus();
    });
    el._gclSync = sync; sync();
  }
  function scan() {
    document.querySelectorAll('input[type="text"],input[type="search"]').forEach(function (el) { if (!el.dataset.gcl && isSearch(el)) attach(el); });
    document.querySelectorAll('input[data-gcl]').forEach(function (el) { if (el._gclSync) el._gclSync(); });
  }
  var queued = false;
  new MutationObserver(function () { if (queued) return; queued = true; requestAnimationFrame(function () { queued = false; scan(); }); }).observe(document.documentElement, { childList: true, subtree: true });
  setInterval(scan, 800);
  if (document.readyState !== 'loading') scan(); else document.addEventListener('DOMContentLoaded', scan);
})();
