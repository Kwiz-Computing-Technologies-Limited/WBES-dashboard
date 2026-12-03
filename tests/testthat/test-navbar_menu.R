# tests/testthat/test-navbar_menu.R
# The desktop view's navbar menu must open on top of the page on a phone.
#
# The page holds both views, so the mobile view's Framework7 (shinyMobile)
# stylesheet also styles the desktop view's Bootstrap navbar: it pinned the bar
# at 44px high with z-index 500 and made every button full width. Below 992px,
# where the navbar folds into a menu button, the opened menu spilled out of the
# bar onto the white page and the filters (z-index 1030) were drawn over it; at
# phone width the menu button was pushed off screen. app/styles/main.scss gives
# the desktop navbar back to Bootstrap, and app/static/js/wbes-navbar.js folds
# the menu away once a page is chosen from it.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_true, expect_equal, expect_match, expect_gt, expect_lt,
           skip_if_not_installed, skip_if]
)

# Compressed CSS with the spacing and leading zeros that differ between Sass
# compilers taken out, so the source and the shipped app.min.css compare alike.
squash <- function(css) gsub("(^|[^0-9])0\\.", "\\1.", gsub("\\s+", "", css))

compiled_main <- function() {
  css <- sass::sass(
    sass::sass_file(here::here("app/styles/main.scss")),
    options = sass::sass_options(output_style = "compressed")
  )
  squash(as.character(css))
}

z_index_of <- function(css, selector) {
  m <- regmatches(css, regexpr(paste0(selector, "\\{[^}]*z-index:([0-9]+)"), css))
  as.numeric(sub(".*z-index:", "", m))
}

nav <- ".desktop-view-container>.navbar"
navbar_rules <- c(
  paste0(nav, "{z-index:1035}"),
  ".desktop-view-container.ui-switch-btn{width:auto}",
  paste0("@media(max-width:991.98px){", nav, "{height:auto;"),
  paste0(nav, ".navbar-brand{min-width:0;overflow:hidden;text-overflow:ellipsis}"),
  paste0(nav, ".navbar-toggle{flex:00auto;width:auto}"),
  paste0(nav, ".dropdown-menu>li>a,")
)

test_that("the desktop navbar sits above the page's filters and below dialogs", {
  css <- compiled_main()
  navbar <- z_index_of(css, "\\.desktop-view-container>\\.navbar")
  expect_equal(length(navbar), 1)
  # The layers that were drawn over the opened menu: filter inputs, selectize
  # lists (main.scss), map controls and the sidebar toggle (1000).
  covering <- c(
    z_index_of(css, "\\.shiny-input-container"),
    z_index_of(css, "\\.selectize-dropdown"),
    1000
  )
  expect_gt(navbar, max(covering))
  expect_lt(navbar, 1050)   # Bootstrap's modal backdrop
})

test_that("below 992px the navbar grows with its menu and keeps its button on screen", {
  css <- compiled_main()
  for (rule in navbar_rules) expect_true(grepl(rule, css, fixed = TRUE), info = rule)
})

test_that("the shipped app.min.css carries the same navbar rules as main.scss", {
  shipped <- readLines(here::here("app/static/css/app.min.css"), warn = FALSE, encoding = "UTF-8")
  shipped <- squash(paste(shipped, collapse = "\n"))
  for (rule in navbar_rules) expect_true(grepl(rule, shipped, fixed = TRUE), info = rule)
})

# At every width the groups open on a dark panel; Framework7's `.navbar a` rule
# made their options grey on it (#707070 on #474747).
group_link_rules <- c(
  paste0(nav, ".dropdown-menu>li>a{color:#fff}"),
  paste0(nav, ".dropdown-menu>li>a:hover,", nav, ".dropdown-menu>li>a:focus{color:#fff;")
)

test_that("a group's options are white on their dark panel at every width", {
  css <- compiled_main()
  shipped <- squash(paste(readLines(here::here("app/static/css/app.min.css"), warn = FALSE),
                          collapse = "\n"))
  for (rule in group_link_rules) {
    expect_true(grepl(rule, css, fixed = TRUE), info = rule)
    expect_true(grepl(rule, shipped, fixed = TRUE), info = rule)
    # outside the narrow-screen media query
    outside <- gsub("@media\\(max-width:991\\.98px\\)\\{.*?\\}\\}", "", css, perl = TRUE)
    expect_true(grepl(rule, outside, fixed = TRUE), info = rule)
  }
})

test_that("the in-page link scroll leaves tab links (the navbar's pages) alone", {
  not_tabs <- ".not('[data-bs-toggle], [data-toggle], [href=\"#\"]')"
  src <- paste(readLines(here::here("app/js/index.js")), collapse = "\n")
  shipped <- paste(readLines(here::here("app/static/js/app.min.js"), warn = FALSE), collapse = "")
  expect_true(grepl(paste0("$('a[href^=\"#\"]')", not_tabs, ".on('click'"), src, fixed = TRUE))
  expect_true(grepl(paste0("$('a[href^=\"#\"]')", not_tabs, ".on(\"click\""), shipped,
                    fixed = TRUE))
})

test_that("the navbar is a direct child of the desktop view and the menu script is loaded", {
  withr::local_dir(here::here())   # main.R compiles app/styles/main.scss by relative path
  withr::local_options(lifecycle_verbosity = "quiet")
  box::use(app/main)
  page <- htmltools::renderTags(
    main$ui(list(QUERY_STRING = "", HTTP_USER_AGENT = "Mozilla/5.0 (Macintosh)"))
  )
  # The rules use `.desktop-view-container > .navbar`, so the nav must be the
  # container's first element. (The browser drops the inner body tag that the
  # pre-rendered desktop page carries and keeps the nav in its place.)
  container_then_nav <- paste0(
    "class=\"desktop-view-container\">\\s*(<body[^>]*>\\s*)?<nav class=\"navbar\\b"
  )
  expect_match(page$html, container_then_nav, perl = TRUE)
  expect_match(page$head, "static/js/wbes-navbar.js", fixed = TRUE)
  expect_true(file.exists(here::here("app/static/js/wbes-navbar.js")))
})

# In a real browser: open the menu at phone width and at the width Chrome uses
# for "Desktop site" on a phone, and check every option is drawn on top.
test_that("in a browser the menu and its groups are on top and fold away after a choice", {
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("chromote")
  skip_if(is.null(chromote::find_chrome()), "no Chrome or Chromium for the browser check")
  # AppDriver skips itself "on CRAN" unless told otherwise; this app is not a
  # CRAN package.
  withr::local_envvar(NOT_CRAN = "true")
  # Chrome answers each command within chromote's default 10 s; on a busy
  # machine the first page load can take longer, so allow a minute.
  chrome <- chromote::default_chromote_object()
  old_timeout <- chrome$default_timeout
  chrome$default_timeout <- 60
  withr::defer(chrome$default_timeout <- old_timeout)

  app <- shinytest2::AppDriver$new(
    here::here(), name = "navbar-menu", width = 375, height = 812,
    load_timeout = 180 * 1000, timeout = 30 * 1000,
    options = list(lifecycle_verbosity = "quiet")   # bslib navbar notice from main.R
  )
  withr::defer(app$stop())

  sel <- function(x) paste0("document.querySelector('#desktop_container ", x, "')")
  toggle <- sel(".navbar-toggle")
  collapse <- sel(".navbar-collapse")
  group_open <- paste0("!!", sel(".navbar .dropdown-menu.show"))
  toggle_on_screen <- paste0(
    "(function () { var r = ", toggle, ".getBoundingClientRect();",
    " return r.width > 0 && r.left >= 0 && r.right <= window.innerWidth; })()"
  )
  menu_open <- paste0(
    "(function () { var c = ", collapse, ";",
    " return c.classList.contains('show') && !c.classList.contains('collapsing'); })()"
  )
  menu_closed <- paste0(
    "(function () { var c = ", collapse, ";",
    " return !c.classList.contains('show') && !c.classList.contains('collapsing'); })()"
  )
  # 'ok' when every link matching `selector` is the element the browser hits at
  # its own centre (so it is drawn on top and takes the tap) and, when
  # `in_bar`, also sits inside the green bar.
  links_on_top <- function(selector, in_bar = TRUE) {
    sprintf("(function () {
      var bar = %s.getBoundingClientRect();
      var links = Array.prototype.slice.call(document.querySelectorAll('%s'));
      if (!links.length) return 'no links';
      var bad = links.filter(function (a) {
        var r = a.getBoundingClientRect();
        var x = r.left + Math.min(r.width / 2, 30), y = r.top + r.height / 2;
        var hit = document.elementFromPoint(x, y);
        var onTop = hit && (hit === a || a.contains(hit));
        return !onTop || (%s && r.bottom > bar.bottom + 1);
      }).map(function (a) { return a.textContent.trim(); });
      return bad.length ? bad.join(', ') : 'ok';
    })()", sel("nav.navbar"), selector, if (in_bar) "true" else "false")
  }
  group_links <- "#desktop_container .navbar .dropdown-menu.show a"
  first_group <- sel(".navbar a.dropdown-toggle")

  for (size in list(c(375, 812), c(980, 2100))) {
    app$set_window_size(size[1], size[2])
    app$wait_for_js(toggle_on_screen)
    app$run_js(paste0(toggle, ".click()"))
    app$wait_for_js(menu_open)
    top_links <- links_on_top("#desktop_container .navbar-collapse > ul > li > a")
    expect_equal(app$get_js(top_links), "ok", info = paste("width", size[1]))
    app$run_js(paste0(toggle, ".click()"))   # the same button folds it again
    app$wait_for_js(menu_closed)
  }

  # A group opens inside the menu with its options on top; choosing one folds
  # the menu away and shows the chosen page from its top.
  app$set_window_size(375, 812)
  app$wait_for_js(toggle_on_screen)
  app$run_js(paste0(toggle, ".click()"))
  app$wait_for_js(menu_open)
  app$run_js(paste0(first_group, ".click()"))
  app$wait_for_js(group_open)
  expect_equal(app$get_js(links_on_top(group_links)), "ok")
  app$run_js(paste0(sel(".navbar .dropdown-menu.show a"), ".click()"))
  app$wait_for_js(menu_closed)
  expect_equal(app$get_js("document.body.scrollTop"), 0)
  chosen <- paste0(sel(".navbar .dropdown-menu a"), ".classList.contains('active')")
  expect_true(app$get_js(chosen))

  # Wide screen: the navbar keeps its height, and a group's options are drawn
  # over the page beneath them (here the Country Profile filters).
  app$set_window_size(1440, 900)
  app$wait_for_js(paste0("getComputedStyle(", toggle, ").display === 'none'"))
  expect_equal(app$get_js(paste0(sel("nav.navbar"), ".getBoundingClientRect().height")), 44)
  app$run_js(paste0(first_group, ".click()"))
  app$wait_for_js(group_open)
  expect_equal(app$get_js(links_on_top(group_links, in_bar = FALSE)), "ok")
  # ... its options are white, and choosing one keeps the window at the top
  # (the in-page link scroll used to send the chosen page to its bottom)
  expect_equal(app$get_js(paste0("getComputedStyle(", sel(".navbar .dropdown-menu.show a"),
                                 ").color")), "rgb(255, 255, 255)")
  app$run_js(paste0(sel(".navbar .dropdown-menu.show a"), ".click()"))
  Sys.sleep(1.5)   # the old scroll animation ran for 500 ms
  expect_equal(app$get_js("document.body.scrollTop + document.documentElement.scrollTop"), 0)
})
