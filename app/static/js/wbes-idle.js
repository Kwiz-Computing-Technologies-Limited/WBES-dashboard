// app/static/js/wbes-idle.js
// Let the server stop when nobody is using the page.
//
// The host bills for as long as any browser holds a connection open, and an
// open tab held it for hours. After 20 minutes without a click, key press,
// scroll or touch this script pauses the page: it asks the server to end the
// session (which closes the connection) and shows a panel whose Resume button
// reloads the same view. While the page is open it also sends a small
// heartbeat every minute, so the server can end sessions whose browser went
// away without closing the connection (see app/logic/idle_session.R).
(function () {
  'use strict';

  var IDLE_MS = 20 * 60 * 1000;
  var HEARTBEAT_MS = 60 * 1000;
  var CHECK_MS = 15 * 1000;
  var lastUse = Date.now();
  var paused = false;

  function used() { lastUse = Date.now(); }
  ['pointerdown', 'pointermove', 'keydown', 'wheel', 'scroll', 'touchstart', 'input'].forEach(function (t) {
    window.addEventListener(t, used, { capture: true, passive: true });
  });

  function connected() {
    return !!(window.Shiny && window.Shiny.shinyapp && window.Shiny.shinyapp.isConnected && window.Shiny.shinyapp.isConnected());
  }

  // Coming back to a page the browser froze or the server ended: offer Resume
  // instead of the grey "disconnected" screen.
  document.addEventListener('visibilitychange', function () {
    if (document.hidden) return;
    used();
    if (!paused && window.Shiny && window.Shiny.shinyapp && !connected() && sessionStarted) showPaused();
  });

  var sessionStarted = false;
  if (window.jQuery) {
    window.jQuery(document).on('shiny:connected', function () { sessionStarted = true; beat(); });
  }

  function beat() {
    if (paused || !connected()) return;
    window.Shiny.setInputValue('wbes_heartbeat', { idle_ms: Date.now() - lastUse }, { priority: 'event' });
  }

  function resumeUrl() {
    var url = new URL(window.location.href);
    var active = document.querySelector('.navbar .nav-link.active[data-value]');
    if (active && document.body.getAttribute('data-ui-mode') !== 'mobile') {
      url.searchParams.set('tab', active.getAttribute('data-value'));
    }
    return url.href;
  }

  function showPaused() {
    if (document.getElementById('wbes-paused')) return;
    var panel = document.createElement('div');
    panel.id = 'wbes-paused';
    panel.setAttribute('role', 'dialog');
    panel.setAttribute('aria-modal', 'true');
    panel.setAttribute('aria-labelledby', 'wbes-paused-title');
    panel.innerHTML =
      '<div class="wbes-paused-card">' +
      '<h2 id="wbes-paused-title">Paused</h2>' +
      '<p>This page was paused after 20 minutes without use, so the dashboard server can rest. ' +
      'Resume to carry on where you were.</p>' +
      '<button type="button" class="btn btn-primary">Resume</button>' +
      '</div>';
    document.body.appendChild(panel);
    var target = resumeUrl();
    var btn = panel.querySelector('button');
    btn.addEventListener('click', function () { window.location.replace(target); });
    btn.focus();
  }

  function pause() {
    if (paused) return;
    paused = true;
    showPaused();
    try { window.Shiny.setInputValue('wbes_idle_pause', Date.now(), { priority: 'event' }); } catch (e) { /* closed below */ }
    // The server ends the session on that message; close from here too in case it is lost.
    setTimeout(function () {
      try { if (connected()) window.Shiny.shinyapp.$socket.close(); } catch (e) { /* nothing more to do */ }
    }, 2000);
  }

  setInterval(beat, HEARTBEAT_MS);
  setInterval(function () {
    if (!paused && sessionStarted && Date.now() - lastUse >= IDLE_MS) pause();
  }, CHECK_MS);

  var style = document.createElement('style');
  style.textContent =
    '#wbes-paused{position:fixed;inset:0;z-index:100000;background:rgba(15,23,42,.55);' +
    'display:flex;align-items:center;justify-content:center;padding:16px}' +
    '#wbes-paused .wbes-paused-card{background:#fff;border-radius:10px;max-width:420px;padding:24px;' +
    'box-shadow:0 12px 32px rgba(0,0,0,.25);font-family:inherit}' +
    '#wbes-paused h2{margin:0 0 8px;font-size:1.25rem;color:#1B6B5F}' +
    '#wbes-paused p{margin:0 0 16px;color:#374151;line-height:1.5}' +
    '#wbes-paused .btn{background:#1B6B5F;border-color:#1B6B5F}';
  document.head.appendChild(style);

  // For checks from the console and tests.
  window.wbesIdle = { pause: pause, lastUse: function () { return lastUse; } };
})();
