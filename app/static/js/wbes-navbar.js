// app/static/js/wbes-navbar.js
// Close the folded navbar menu once a page has been chosen from it.
//
// Below 992px the desktop view's navbar folds into a menu button (a Bootstrap
// collapse). Bootstrap leaves that menu open after a page is chosen, so on a
// phone the menu stayed on screen above the new page. When a page link inside
// the opened menu is tapped, this script folds the menu away and shows the
// chosen page from its top. It also stops the page scroll that app.min.js
// starts for every in-page link, which aimed at the old page's position. On a
// wide screen the menu is never folded, so that part never runs.
//
// It also tells the server which page is open (the input wbes_page). The
// navbar's own input (main_navbar) stays empty in this app: its tab links are
// drawn in the older Bootstrap markup (no nav-link class), which the Shiny
// client does not read under Bootstrap 5. The server greys out the sidebar
// filters that do not apply to the informal pages from this input.
(function () {
  'use strict';

  function page() {
    var active = document.querySelector('.desktop-view-container .navbar a.active[data-value][data-bs-toggle="tab"]');
    return active ? active.getAttribute('data-value') : null;
  }
  function tell(value) {
    if (window.Shiny && window.Shiny.setInputValue && value) {
      window.Shiny.setInputValue('wbes_page', value);
    }
  }
  if (window.jQuery) {
    window.jQuery(document).on('shiny:connected', function () { tell(page()); });
    window.jQuery(document).on('shown.bs.tab', function (event) {
      var link = event.target;
      if (link && link.closest && link.closest('.desktop-view-container .navbar')) {
        tell(link.getAttribute('data-value'));
      }
    });
  }

  document.addEventListener('click', function (event) {
    var link = event.target && event.target.closest &&
      event.target.closest('a[data-bs-toggle="tab"], a[data-toggle="tab"]');
    if (!link) return;
    var menu = link.closest('.desktop-view-container .navbar-collapse');
    if (!menu || !menu.classList.contains('show')) return;
    if (!window.bootstrap || !window.bootstrap.Collapse) return;

    if (window.jQuery) window.jQuery('html, body').stop(true);
    window.bootstrap.Collapse.getOrCreateInstance(menu, { toggle: false }).hide();
    // The page layout scrolls the body element, not the window.
    document.body.scrollTop = 0;
    document.documentElement.scrollTop = 0;
  });
})();
