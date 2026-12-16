// Phase 4 (v1.4.49): remembers the last Rack / Box per user and tank (localStorage) and fills a "Re-order" request.
(function () {
  function reg() {
    if (!(window.Shiny && Shiny.addCustomMessageHandler)) return setTimeout(reg, 200);
    Shiny.addCustomMessageHandler('gulab.p4.ln2_load', function (m) {
      var v = {}; try { v = JSON.parse(localStorage.getItem(m.key) || '{}') || {}; } catch (e) {}
      Shiny.setInputValue(m.input, { rack: v.rack || '', box: v.box || '', t: Date.now() }, { priority: 'event' });
    });
    Shiny.addCustomMessageHandler('gulab.p4.ln2_save', function (m) {
      try { localStorage.setItem(m.key, JSON.stringify({ rack: m.rack, box: m.box })); } catch (e) {}
    });
    // Find > Re-order: open the New request form and put the item name in.
    Shiny.addCustomMessageHandler('gulab.p4.reorder', function (m) {
      var n = 0, h = setInterval(function () {
        var b = document.getElementById('requisitions-add');
        if (b || ++n > 60) { clearInterval(h); if (!b) return; b.click();
          var k = 0, h2 = setInterval(function () {
            var i = document.getElementById('requisitions-request_item');
            if (i || ++k > 40) { clearInterval(h2); if (i) { i.value = m.name; i.dispatchEvent(new Event('input', { bubbles: true })); i.dispatchEvent(new Event('change', { bubbles: true })); } }
          }, 150); }
      }, 150);
    });
  }
  reg();
})();
