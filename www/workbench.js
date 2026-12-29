/* v1.17.0: (1) sticky right-hand preview column, (2) strip card alignment and full-width Move up / Move down / Remove. DOM-shape tolerant; never edits Xook files. */
(function () {
  if (window.__glWb) return; window.__glWb = true;
  var timer = 0;
  function txt(e) { return (e.textContent || '').replace(/\s+/g, ' ').trim(); }
  function isRow(el) { var d = getComputedStyle(el).display; return d === 'grid' || d === 'flex'; }
  function stickyPreview() {
    var seeds = document.querySelectorAll('canvas, .fig-side');
    seeds.forEach(function (s) {
      var n = s.classList && s.classList.contains('fig-side') ? s : s, depth = 0;
      while (n && n.parentElement && n.parentElement !== document.body && depth++ < 8) {
        var p = n.parentElement, kids = Array.prototype.filter.call(p.children, function (c) { return c.offsetHeight > 0; });
        if (kids.length >= 2 && isRow(p) && getComputedStyle(p).flexDirection !== 'column') {
          var r = n.getBoundingClientRect(), side = kids.filter(function (k) { return k !== n && Math.abs(k.getBoundingClientRect().top - r.top) < 40 && Math.abs(k.getBoundingClientRect().left - r.left) > 80; });
          if (side.length) {
            // the preview column holds the canvas but no form fields
            
            kids.forEach(function (k) {
              var has = k.querySelector('canvas, svg.preview, img.preview, .preview, .result');
              var isSide = k.classList.contains('fig-side');
              if (has && !isSide && !k.querySelector('input,textarea,select')) k.classList.add('gl-sticky-col');
            });
          }
          return;
        }
        n = p;
      }
    });
  }
  function stripCards() {
    document.querySelectorAll('label').forEach(function (l) {
      var t = txt(l).toLowerCase();
      if (t.indexOf('ladder markers') === 0) {
        l.classList.add('gl-wide-field');
        var row = l.parentElement; if (row && isRow(row)) row.classList.add('gl-align-end');
        var nm = row && Array.prototype.filter.call(row.children, function (c) { return /^strip name/i.test(txt(c)); })[0];
        if (nm) nm.classList.add('gl-wide-field');
      }
      if (/^strip name/.test(t) && l.parentElement && isRow(l.parentElement)) l.parentElement.classList.add('gl-align-end');
    });
    var by = {};
    document.querySelectorAll('button').forEach(function (b) {
      var t = txt(b).toLowerCase();
      if (t === 'move up' || t === 'move down' || t === 'remove') {
        var p = b.parentElement; if (!p || p === document.body) return;
        p.classList.add('gl-strip-row');
        if (t === 'remove') b.classList.add('gl-btn-remove');
      }
    });
  }
  function run() { timer = 0; try { stripCards(); stickyPreview(); } catch (e) {} }
  function sched() { if (!timer) timer = setTimeout(run, 150); }
  new MutationObserver(sched).observe(document.documentElement, { childList: true, subtree: true });
  window.addEventListener('resize', sched);
  if (document.readyState !== 'loading') sched(); else document.addEventListener('DOMContentLoaded', sched);
})();
