(function () {
  var bar = null;
  function show(on) {
    if (!bar) {
      bar = document.createElement('div');
      bar.style.cssText = 'position:fixed;top:10px;left:50%;transform:translateX(-50%);z-index:2000;background:#fff7e0;border:1px solid #e0b64a;color:#5a4300;padding:7px 14px;border-radius:10px;box-shadow:0 4px 14px rgba(0,0,0,.15);font-size:13px;display:none;align-items:center;gap:12px';
      bar.innerHTML = '<span>Another user updated the data.</span><button type="button" style="border:1px solid #b88a1d;background:#fff;border-radius:8px;padding:3px 10px;cursor:pointer">Refresh now</button>';
      bar.querySelector('button').onclick = function () { location.reload(); };
      document.body.appendChild(bar);
    }
    bar.style.display = on ? 'flex' : 'none';
  }
  function reg() { if (window.Shiny && Shiny.addCustomMessageHandler) Shiny.addCustomMessageHandler('gulab.stale', function (m) { show(!!(m && m.stale)); }); else setTimeout(reg, 200); }
  reg();
})();
