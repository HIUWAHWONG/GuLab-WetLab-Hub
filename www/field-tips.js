(function () {
  var tips = {};
  var css = document.createElement('style');
  css.textContent = '[data-gulab-tip]{cursor:help}th[data-gulab-tip],label[data-gulab-tip],.detail-label[data-gulab-tip]{text-decoration:underline dotted #9aa8c2;text-underline-offset:3px}';
  document.head.appendChild(css);
  function clean(t) { return (t || '').replace(/\s+/g, ' ').replace(/\s*\*$/, '').trim(); }
  function apply() {
    if (!Object.keys(tips).length) return;
    document.querySelectorAll('th, label, .detail-label, .control-label').forEach(function (el) {
      if (el.hasAttribute('data-gulab-tip')) return;
      var tip = tips[clean(el.textContent)];
      if (tip) { el.setAttribute('title', tip); el.setAttribute('data-gulab-tip', '1'); }
    });
  }
  var timer = null;
  new MutationObserver(function () { clearTimeout(timer); timer = setTimeout(apply, 150); }).observe(document.documentElement, { childList: true, subtree: true });
  function reg() { if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('gulab.fieldTips', function (m) { tips = m || {}; document.querySelectorAll('[data-gulab-tip]').forEach(function (e) { e.removeAttribute('data-gulab-tip'); }); apply(); }); else setTimeout(reg, 200); }
  reg();
})();
