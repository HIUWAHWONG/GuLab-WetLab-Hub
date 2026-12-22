// v1.9.0 gentle feedback: bottom-right toast (auto-fades in 2.5 s) + "Copied" toast for every clipboard write.
(function () {
  function host() {
    var h = document.getElementById('gl-toast-host');
    if (!h) { h = document.createElement('div'); h.id = 'gl-toast-host'; h.setAttribute('aria-live', 'polite'); document.body.appendChild(h); }
    return h;
  }
  function toast(text, tone) {
    var t = document.createElement('div'); t.className = 'gl-toast is-' + (tone || 'ok');
    var i = document.createElement('span'); i.className = 'gl-toast-i'; i.textContent = tone === 'warn' ? '!' : '\u2713';
    var m = document.createElement('span'); m.textContent = String(text).replace(/^\u2713\s*/, '');
    t.appendChild(i); t.appendChild(m);
    var h = host(); while (h.children.length >= 3) h.removeChild(h.firstChild);
    h.appendChild(t);
    requestAnimationFrame(function () { t.classList.add('is-in'); });
    setTimeout(function () { t.classList.remove('is-in'); setTimeout(function () { if (t.parentNode) t.parentNode.removeChild(t); }, 260); }, 2500);
  }
  window.gulabToast = toast;
  document.addEventListener('shiny:connected', function () {
    if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('gulab.toast', function (m) { toast((m && m.text) || 'Done', m && m.tone); });
  });
  try {
    if (navigator.clipboard && navigator.clipboard.writeText && !navigator.clipboard.__glWrapped) {
      var orig = navigator.clipboard.writeText.bind(navigator.clipboard);
      navigator.clipboard.writeText = function (v) { return orig(v).then(function (r) { toast('Copied to clipboard'); return r; }); };
      navigator.clipboard.__glWrapped = true;
    }
  } catch (e) { /* clipboard is read-only on some browsers; fallback copy paths call gulabToast themselves */ }
  var oldCopy = null;
  Object.defineProperty(window, 'gulabCopy', { configurable: true, get: function () { return oldCopy; },
    set: function (fn) { oldCopy = typeof fn === 'function' ? function (p, cb) { return fn(p, function () { toast('Copied to clipboard'); if (cb) cb.apply(this, arguments); }); } : fn; } });
})();
