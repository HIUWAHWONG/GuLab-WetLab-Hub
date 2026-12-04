(function () {
  'use strict';
  if (window.gulabComputerUI) return;
  window.gulabComputerUI = true;
  var states = Object.create(null), registered = false, timer;
  function apply() {
    Object.keys(states).forEach(function (id) {
      var element = document.getElementById(id), state = states[id];
      if (!element) return;
      element.disabled = !state.enabled;
      if (state.label && element.textContent !== state.label) element.textContent = state.label;
      if (state.title) element.title = state.title;
    });
  }
  function adjust() {
    clearTimeout(timer);
    timer = setTimeout(function () {
      var $ = window.jQuery;
      if ($ && $.fn.dataTable) $.fn.dataTable.tables({ visible: true, api: true }).columns.adjust();
    }, 100);
  }
  function closeSettingsMenus(except) {
    document.querySelectorAll('.gulab-settings-page .nav-tabs > .dropdown').forEach(function (menu) {
      if (menu === except) return;
      var toggle = menu.querySelector('[data-bs-toggle="dropdown"], [data-toggle="dropdown"]');
      if (toggle && window.bootstrap && window.bootstrap.Dropdown && typeof window.bootstrap.Dropdown.getInstance === 'function') {
        var instance = window.bootstrap.Dropdown.getInstance(toggle);
        if (instance) instance.hide();
      } else if (toggle && window.jQuery && window.jQuery.fn.dropdown && menu.classList.contains('open')) {
        try { window.jQuery(toggle).dropdown('toggle'); } catch (e) {}
      }
      menu.classList.remove('open', 'show');
      var panel = menu.querySelector('.dropdown-menu');
      if (panel) panel.classList.remove('show');
      if (toggle) { toggle.classList.remove('show'); toggle.setAttribute('aria-expanded', 'false'); }
    });
  }
  document.addEventListener('click', function (event) {
    var target = event.target && event.target.nodeType === 1 ? event.target : event.target && event.target.parentElement;
    var menu = target && target.closest('.gulab-settings-page .nav-tabs > .dropdown');
    closeSettingsMenus(menu);
    if (menu && target.closest('.dropdown-menu a[data-value]')) setTimeout(function () { closeSettingsMenus(); }, 0);
  }, true);
  document.addEventListener('keydown', function (event) {
    if (event.key === 'Escape') closeSettingsMenus();
  }, true);
  function boot() {
    if (!registered && window.Shiny && typeof window.Shiny.addCustomMessageHandler === 'function') {
      window.Shiny.addCustomMessageHandler('gulab.pcControls', function (message) {
        (message.controls || []).forEach(function (control) { states[control.id] = control; });
        apply();
      });
      registered = true;
    }
    apply();
  }
  if (window.jQuery) {
    window.jQuery(document).on('shiny:connected.gulabPcUI', boot);
    window.jQuery(document).on('shown.bs.modal.gulabPcUI shown.bs.tab.gulabPcUI shiny:visualchange.gulabPcUI', adjust);
    window.jQuery(document).on('shiny:value.gulabPcUI', function (event) {
      if (/pc_bulk_preview$|table$/.test(event.name || '')) adjust();
    });
  }
  document.addEventListener('DOMContentLoaded', boot);
  window.addEventListener('load', boot);
  window.addEventListener('resize', adjust);
  new MutationObserver(apply).observe(document.documentElement, { childList: true, subtree: true });
  boot();
})();
