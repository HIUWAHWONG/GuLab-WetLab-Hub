/* v1.17.0: swaps text arrows on the Xook home page for 14px line SVGs (DOM only; Xook files are untouched). */
(function () {
  var SVG = '<svg class="gl-arrow" viewBox="0 0 16 16" width="14" height="14" fill="none" stroke="currentColor" stroke-width="1.5" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M3 8h10M9 4l4 4-4 4"/></svg>';
  function fix() {
    var i, n, els = document.querySelectorAll('.qs-arrow, .feature-go, .walk-go');
    for (i = 0; i < els.length; i++) {
      n = els[i];
      if (n.getAttribute('data-gl-arrow')) continue;
      if (n.classList.contains('qs-arrow')) { n.innerHTML = SVG; }
      else if (/\u2192\s*$/.test(n.textContent)) {
        var t = n.textContent.replace(/\s*\u2192\s*$/, '');
        n.textContent = t; n.insertAdjacentHTML('beforeend', SVG);
      }
      n.setAttribute('data-gl-arrow', '1');
    }
  }
  var timer = null;
  function later() { if (timer) return; timer = setTimeout(function () { timer = null; fix(); }, 30); }
  function start() { fix(); new MutationObserver(later).observe(document.body, { childList: true, subtree: true }); }
  if (document.readyState === 'loading') document.addEventListener('DOMContentLoaded', start); else start();
})();
