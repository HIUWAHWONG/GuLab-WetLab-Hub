// Hover card for filled tank slots: shows the HTML in the button's data-ln2tip attribute and keeps the card inside the window.
(function () {
  var box = null;
  function get() { if (!box) { box = document.createElement('div'); box.className = 'ln2-tipbox'; document.body.appendChild(box); } return box; }
  function place(e, t) {
    var pad = 14, w = t.offsetWidth, h = t.offsetHeight, vw = window.innerWidth, vh = window.innerHeight;
    var x = e.clientX + pad, y = e.clientY + pad;
    if (x + w > vw - 8) x = e.clientX - w - pad;
    if (y + h > vh - 8) y = e.clientY - h - pad;
    t.style.left = Math.max(8, x) + 'px'; t.style.top = Math.max(8, y) + 'px';
  }
  function hide() { if (box) box.style.display = 'none'; }
  document.addEventListener('mouseover', function (e) {
    var b = e.target.closest ? e.target.closest('[data-ln2tip]') : null;
    if (!b) { hide(); return; }
    var t = get(); t.innerHTML = b.getAttribute('data-ln2tip'); t.style.display = 'block'; place(e, t);
  });
  document.addEventListener('mousemove', function (e) { if (box && box.style.display === 'block') place(e, box); });
  document.addEventListener('mousedown', hide);
  window.addEventListener('blur', hide);
  window.addEventListener('scroll', hide, true);
})();
