/* v1.16.0: replaces every visible native <input type=file> with a dropzone. The input stays in the DOM (hidden) so Shiny / Xook keep working. */
(function () {
  if (window.__glDz) return; window.__glDz = true;
  var ICON = '<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M12 16V4M7 9l5-5 5 5M4 16v3a1 1 0 0 0 1 1h14a1 1 0 0 0 1-1v-3"/></svg>';
  function label(inp) {
    var a = (inp.getAttribute('accept') || '').toLowerCase();
    if (a.indexOf('image') >= 0 || /\.(png|jpe?g)/.test(a)) return 'Browse images';
    return inp.multiple ? 'Select files' : 'Select file';
  }
  function hint(inp) {
    var a = (inp.getAttribute('accept') || '').replace(/image\/\*/, 'images').replace(/application\//g, '');
    return a ? a.split(',').slice(0, 4).join(' ') : '';
  }
  function setNames(dz, inp) {
    var n = []; for (var i = 0; inp.files && i < inp.files.length; i++) n.push(inp.files[i].name);
    dz.querySelector('.gl-dz-files').textContent = n.length > 3 ? n.length + ' files selected' : n.join(', ');
  }
  function build(inp) {
    if (inp.__glDz || inp.hidden || inp.closest('.gl-dz,.fcs-drop,.ab1-drop')) return;
    inp.__glDz = true;
    var shiny = inp.closest('.shiny-input-container'), host = inp.closest('.input-group') || inp;
    var dz = document.createElement('div'); dz.className = 'gl-dz';
    var t = (shiny && shiny.querySelector('label.control-label')) ? '' : 'Drop files here';
    dz.innerHTML = ICON + '<div class="gl-dz-title">' + (t || 'Drag & drop, or') + '</div><button type="button" class="gl-dz-btn"></button><div class="gl-dz-files"></div><div class="gl-dz-note"></div>';
    var btn = dz.querySelector('button'); btn.textContent = label(inp);
    var h = hint(inp); dz.querySelector('.gl-dz-note').textContent = (h ? h + ' \u00b7 ' : '') + 'Processed locally in browser';
    btn.addEventListener('click', function (e) { e.preventDefault(); inp.click(); });
    dz.addEventListener('click', function (e) { if (e.target === dz) inp.click(); });
    ['dragenter', 'dragover'].forEach(function (ev) { dz.addEventListener(ev, function (e) { e.preventDefault(); dz.classList.add('is-over'); }); });
    ['dragleave', 'drop'].forEach(function (ev) { dz.addEventListener(ev, function (e) { e.preventDefault(); dz.classList.remove('is-over'); }); });
    dz.addEventListener('drop', function (e) {
      var f = e.dataTransfer && e.dataTransfer.files; if (!f || !f.length) return;
      try { inp.files = f; } catch (x) { return; }
      inp.dispatchEvent(new Event('change', { bubbles: true }));
    });
    inp.addEventListener('change', function () { setNames(dz, inp); });
    host.parentNode.insertBefore(dz, host);
    host.classList.add('gl-dz-src'); if (host !== inp) inp.classList.add('gl-dz-src');
  }
  function prep() {
    document.querySelectorAll('input[type=file]').forEach(build);
    // Xook blot composer: demo = secondary, Clear all = red outline, side by side
    document.querySelectorAll('.fig-actions button').forEach(function (b) {
      var s = (b.textContent || '').trim();
      if (s === 'Load demo blots') { b.classList.remove('btn-primary'); b.classList.add('gl-btn-secondary'); b.parentNode.classList.add('gl-split'); }
      if (s === 'Clear all') b.classList.add('gl-btn-danger');
    });
  }
  var q = 0; function sched() { if (q) return; q = setTimeout(function () { q = 0; prep(); }, 60); }
  new MutationObserver(sched).observe(document.documentElement, { childList: true, subtree: true });
  if (document.readyState !== 'loading') prep(); else document.addEventListener('DOMContentLoaded', prep);
})();
