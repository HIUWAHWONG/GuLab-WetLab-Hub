// Phase 3 helpers: label printing window, reload after a silent update.
(function () {
  function register() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) { return setTimeout(register, 200); }
    Shiny.addCustomMessageHandler('gulab.printLabels', function (m) {
      var w = window.open('', '_blank', 'width=520,height=420');
      if (!w) { alert('Allow pop-ups for this site to print labels.'); return; }
      w.document.open(); w.document.write(m.html); w.document.close(); w.focus();
    });
    Shiny.addCustomMessageHandler('gulab.reloadSoon', function (m) {
      setTimeout(function () { window.location.reload(); }, (m && m.ms) || 1500);
    });
  }
  register();
  // Tell the server whether a dialog is open (used so a silent update never interrupts someone filling in a form).
  setInterval(function () {
    if (!window.Shiny || !Shiny.setInputValue) return;
    var open = !!document.querySelector('.modal.in, .modal.show, #shiny-modal .modal-dialog');
    if (window.__gulabFormOpen !== open) { window.__gulabFormOpen = open; Shiny.setInputValue('gulab_form_open', open, { priority: 'event' }); }
  }, 2000);
})();
