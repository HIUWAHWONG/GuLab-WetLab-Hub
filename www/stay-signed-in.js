(function () {
  'use strict';
  var KEY = 'gulab.signin.token.v1';
  function read() { try { return window.localStorage.getItem(KEY) || ''; } catch (e) { return ''; } }
  function write(v) { try { window.localStorage.setItem(KEY, v); } catch (e) {} }
  function clear() { try { window.localStorage.removeItem(KEY); } catch (e) {} }
  var sent = false;
  function send() { if (sent || !window.Shiny || !Shiny.setInputValue) return; sent = true; Shiny.setInputValue('gulab_token', read(), { priority: 'event' }); }
  // the saved token is sent once the session has finished starting (earlier values are overwritten by Shiny's own start-up values)
  if (window.jQuery) jQuery(document).on('shiny:sessioninitialized', function () { setTimeout(send, 150); });
  var timer = setInterval(function () {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) return;
    clearInterval(timer);
    Shiny.addCustomMessageHandler('gulab.keepSignedIn', function (m) { if (m && m.token) write(m.token); });
    Shiny.addCustomMessageHandler('gulab.clearSignIn', function (_m) { clear(); });
    // fallback in case the start-up event was missed
    setTimeout(function () { if (Shiny.shinyapp && Shiny.shinyapp.isConnected && Shiny.shinyapp.isConnected()) send(); }, 2500);
  }, 50);
})();
