(function () {
  'use strict';
  if (window.gulabRememberAccountInstalled) return;
  window.gulabRememberAccountInstalled = true;
  var accountKey = 'gulab.lastLoginAccount.v1';
  var preferenceKey = 'gulab.rememberAccount.v1';
  var draft = '';
  var registered = false;
  function read(key) { try { return window.localStorage.getItem(key) || ''; } catch (e) { return ''; } }
  function write(key, value) { try { window.localStorage.setItem(key, value); } catch (e) {} }
  function remove(key) { try { window.localStorage.removeItem(key); } catch (e) {} }
  function enabled() { return read(preferenceKey) !== 'no'; }
  function mount() {
    ['login_pin', 'activation_pin', 'activation_pin_confirm'].forEach(function (id) {
      var pin = document.getElementById(id);
      if (!pin) return;
      pin.setAttribute('inputmode', 'numeric');
      pin.setAttribute('maxlength', '6');
      pin.setAttribute('pattern', '[0-9]{6}');
      pin.setAttribute('autocomplete', id === 'login_pin' ? 'current-password' : 'new-password');
    });
    var account = document.getElementById('login_user_id');
    if (!account) return;
    account.setAttribute('autocomplete', 'username');
    var checkbox = document.getElementById('gulab_remember_account');
    if (!checkbox) {
      var holder = document.createElement('div');
      holder.className = 'checkbox login-remember-account';
      holder.style.marginBottom = '12px';
      var label = document.createElement('label');
      checkbox = document.createElement('input');
      checkbox.type = 'checkbox';
      checkbox.id = 'gulab_remember_account';
      checkbox.checked = enabled();
      label.appendChild(checkbox);
      label.appendChild(document.createTextNode('Remember account on this browser'));
      holder.appendChild(label);
      var pinGroup = document.getElementById('login_pin');
      var group = (pinGroup && (pinGroup.closest('.shiny-input-container') || pinGroup)) || account.closest('.shiny-input-container') || account;
      group.insertAdjacentElement('afterend', holder);
    }
    var remembered = draft || (enabled() ? read(accountKey) : '');
    if (!account.value && remembered) {
      account.value = remembered;
      account.dispatchEvent(new Event('input', { bubbles: true }));
      account.dispatchEvent(new Event('change', { bubbles: true }));
    }
  }
  document.addEventListener('input', function (event) {
    if (event.target && event.target.id === 'login_user_id') draft = event.target.value;
  });
  document.addEventListener('change', function (event) {
    if (!event.target || event.target.id !== 'gulab_remember_account') return;
    write(preferenceKey, event.target.checked ? 'yes' : 'no');
    if (!event.target.checked) { remove(accountKey); draft = ''; }
  });
  function boot() {
    if (!registered && window.Shiny && typeof window.Shiny.addCustomMessageHandler === 'function') {
      window.Shiny.addCustomMessageHandler('gulab.rememberAccount', function (message) {
        var username = typeof message.username === 'string' ? message.username.trim() : '';
        if (!username) return;
        if (enabled()) { write(accountKey, username); draft = username; }
        else { remove(accountKey); draft = ''; }
      });
      registered = true;
    }
    mount();
  }
  if (window.jQuery) window.jQuery(document).on('shiny:connected.gulabRemember shiny:bound.gulabRemember', boot);
  document.addEventListener('DOMContentLoaded', boot);
  window.addEventListener('load', boot);
  new MutationObserver(mount).observe(document.documentElement, { childList: true, subtree: true });
  boot();
})();
