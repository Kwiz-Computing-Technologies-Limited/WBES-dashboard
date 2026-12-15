# tests/testthat/test-kpi_tiles.R
# Value tiles never cut a figure off.
#
# On a phone the informal Overview showed "1,623,0" for 1,623,000 estimated
# businesses, and its last tile was pushed off the screen: six tiles kept to one
# line however narrow the line was, the figure kept a fixed 2rem font, and while
# the filter sidebar was open bslib kept the page's main area at least 576px
# wide, so from 576 to about 860px the page scrolled sideways. Now
# a tile's figure is sized to the tile, a large count shows its compact form
# (1.62 M) in a narrow tile with the full figure as its tooltip and for screen
# readers (app/logic/kpi_tiles.R), and a row of tiles wraps to three or two a
# line on the row's own width (app/styles/main.scss). The browser check below
# opens every page with tiles at phone, tablet and desktop widths and fails if
# any tile's text overflows its tile or the page scrolls sideways.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_null, expect_true, expect_match, expect_false,
           skip_if_not_installed, skip_if],
  app/logic/kpi_tiles[kpi_number, kpi_figure]
)

test_that("a large count has a full and a compact form; small counts and years stay as they are", {
  expect_equal(kpi_number(1623000), list(text = "1.62 M", full = "1,623,000"))
  expect_equal(kpi_number(4103000), list(text = "4.1 M", full = "4,103,000"))
  expect_equal(kpi_number(27205), list(text = "27.2 k", full = "27,205"))
  expect_equal(kpi_number(292314), list(text = "292 k", full = "292,314"))
  expect_equal(kpi_number(999999)$text, "1 M")
  expect_equal(kpi_number(4571), list(text = "4571", full = NULL))
  expect_equal(kpi_number(2022)$text, "2022")
  expect_null(kpi_number(2022)$full)
  expect_equal(kpi_number(NA)$text, "n.a.")
})

test_that("a tile's figure carries both forms, the full one as tooltip and for screen readers", {
  html <- as.character(kpi_figure(1623000))
  expect_match(html, 'class="kpi-value kpi-number"', fixed = TRUE)
  expect_match(html, 'title="1,623,000"', fixed = TRUE)
  expect_match(html, '<span class="kpi-full" aria-hidden="true">1,623,000</span>', fixed = TRUE)
  expect_match(html, '<span class="kpi-compact" aria-hidden="true">1.62 M</span>', fixed = TRUE)
  expect_match(html, '<span class="kpi-sr">1,623,000</span>', fixed = TRUE)
  small <- as.character(kpi_figure(426))
  expect_equal(small, '<div class="kpi-value kpi-number">426</div>')
  text <- as.character(kpi_figure("Sub-Saharan Africa", class = "text-primary-teal"))
  expect_equal(text, '<div class="kpi-value text-primary-teal">Sub-Saharan Africa</div>')
})

# Compressed CSS with the spacing and leading zeros that differ between Sass
# compilers taken out (as in test-navbar_menu.R).
squash <- function(css) gsub("(^|[^0-9])0\\.", "\\1.", gsub("\\s+", "", css))

tile_rules <- c(
  ".kpi-box{container:kpi-tile/inline-size;min-width:0;",
  "font-size:clamp(.8rem,13cqw,2rem)",
  ".kpi-number{white-space:nowrap}",
  ".kpi-compact{display:none}",
  "@container kpi-tile(max-width:10rem){.kpi-full{display:none}.kpi-compact{display:inline}}",
  ".row:has(>*>.kpi-box),.row:has(>*>.shiny-html-output>.kpi-box){container:kpi-row/inline-size;",
  "@container kpi-row(max-width:880px){.col-sm-2:has(>.kpi-box)",
  "@container kpi-row(max-width:480px){.col-sm-2:has(>.kpi-box)",
  ".kpi-grid-mobile{display:grid;grid-template-columns:repeat(2,minmax(0,1fr))",
  # bslib's 576px minimum for the page's main area while the sidebar is open
  ".bslib-sidebar-layout{--bslib-page-main-min-width:0px}"
)

test_that("the stylesheet and the shipped app.min.css size tiles to their tile and wrap their rows", {
  compiled <- squash(as.character(sass::sass(
    sass::sass_file(here::here("app/styles/main.scss")),
    options = sass::sass_options(output_style = "compressed")
  )))
  shipped <- squash(paste(readLines(here::here("app/static/css/app.min.css"), warn = FALSE,
                                    encoding = "UTF-8"), collapse = "\n"))
  for (rule in squash(tile_rules)) {
    expect_true(grepl(rule, compiled, fixed = TRUE), info = rule)
    expect_true(grepl(rule, shipped, fixed = TRUE), info = rule)
  }
  # the old fixed 1.5rem figure on small screens is gone
  expect_false(grepl(".kpi-value{font-size:1.5rem}", shipped, fixed = TRUE))
})

test_that("every value tile is built with kpi_figure where it shows a count", {
  view <- function(f) paste(readLines(here::here("app/view", f)), collapse = "\n")
  for (f in c("mod_overview.R", "mod_informal_overview.R", "mod_country_profile.R",
              "mod_sector_profile.R", "mod_regional_profile.R", "mod_size_profile.R",
              "mod_mobile_ui.R")) {
    src <- view(f)
    expect_match(src, "app/logic/kpi_tiles[kpi_figure]", fixed = TRUE, info = f)
    expect_false(grepl('class = "kpi-value", format(', src, fixed = TRUE), info = f)
  }
})

# The pages of the desktop view that show tiles (Data Quality's hold icons), and
# the widths to check them at:
# small, middle and large phones, phones on their side, a tablet, laptops.
TILE_PAGES <- c("overview", "country_profile", "sector_profile", "regional_profile",
                "size_profile", "infrastructure", "finance", "informal_overview",
                "informal_city", "data_quality")
WIDTHS <- c(320, 375, 390, 414, 568, 667, 768, 844, 1024, 1280, 1440)

# 'ok', or one line per tile whose text overflows it, that spills out of its
# column or off the screen, plus a note if the page scrolls sideways.
offenders_js <- function(scope, box, value, label) {
  sprintf("(function () {
    var shown = function (el) { return el.getClientRects().length > 0; };
    var boxes = Array.prototype.slice.call(document.querySelectorAll('%1$s %2$s')).filter(shown);
    if (!boxes.length) return 'no tiles';
    var bad = [];
    var W = window.innerWidth;
    boxes.forEach(function (b) {
      var name = (b.textContent || '').replace(/\\s+/g, ' ').trim().slice(0, 40);
      var r = b.getBoundingClientRect();
      var col = b.parentElement.getBoundingClientRect();
      var parts = Array.prototype.slice.call(b.querySelectorAll('%3$s, %4$s')).filter(shown);
      parts.forEach(function (p) {
        if (p.scrollWidth > p.clientWidth + 1) bad.push(name + ': text overflows (' + p.scrollWidth + ' > ' + p.clientWidth + ')');
      });
      Array.prototype.slice.call(b.querySelectorAll('.kpi-full, .kpi-compact')).filter(shown).forEach(function (s) {
        var q = s.getBoundingClientRect();
        if (q.left < r.left - 1 || q.right > r.right + 1) bad.push(name + ': figure spills out of its tile');
      });
      if (b.scrollWidth > b.clientWidth + 1) bad.push(name + ': tile overflows');
      if (r.right > col.right + 1 && b.parentElement.className.indexOf('col') >= 0) bad.push(name + ': spills out of its column');
      if (r.left < -1 || r.right > W + 1) bad.push(name + ': off screen (' + Math.round(r.left) + '..' + Math.round(r.right) + ' of ' + W + ')');
    });
    var sx = Math.max(document.documentElement.scrollWidth, document.body.scrollWidth);
    if (sx > W + 1) bad.push('page scrolls sideways (' + sx + ' > ' + W + ')');
    return bad.length ? bad.join('; ') : 'ok';
  })()", scope, box, value, label)
}

test_that("in a browser no tile's text overflows and no page scrolls sideways, 320 to 1440 px", {
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("chromote")
  skip_if(is.null(chromote::find_chrome()), "no Chrome or Chromium for the browser check")
  withr::local_envvar(NOT_CRAN = "true")
  chrome <- chromote::default_chromote_object()
  old_timeout <- chrome$default_timeout
  chrome$default_timeout <- 60
  withr::defer(chrome$default_timeout <- old_timeout)

  app <- shinytest2::AppDriver$new(
    here::here(), name = "kpi-tiles", width = 1280, height = 900,
    load_timeout = 180 * 1000, timeout = 30 * 1000,
    options = list(lifecycle_verbosity = "quiet")
  )
  withr::defer(app$stop())
  app$run_js("switchUIMode('desktop')")

  desktop <- offenders_js("#desktop_container .tab-pane.active", ".kpi-box", ".kpi-value", ".kpi-label")
  for (page in TILE_PAGES) {
    app$set_window_size(1280, 900)
    app$run_js(sprintf(
      "document.querySelector(\".navbar a[data-bs-toggle='tab'][data-value='%s']\").click()", page))
    app$wait_for_js(sprintf(
      "(function () { var p = document.querySelector('#desktop_container .tab-pane.active[data-value=\"%s\"]');
         if (!p) return false;
         var t = Array.prototype.slice.call(p.querySelectorAll('.kpi-box .kpi-value'));
         return t.length > 0 && t.every(function (v) { return v.textContent.trim().length > 0 || v.children.length > 0; }); })()",
      page), timeout = 90 * 1000)
    for (w in WIDTHS) {
      app$set_window_size(w, 900)
      Sys.sleep(0.4)
      expect_equal(app$get_js(desktop), "ok", info = paste(page, "at", w, "px"))
    }
  }

  # The phone view's KPI cards (Framework7), two to a line.
  app$set_window_size(375, 812)
  app$run_js("switchUIMode('mobile')")   # its outputs were held back while hidden
  app$wait_for_js(
    "(function () { var v = document.querySelectorAll('#mobile_container .kpi-mobile .kpi-mobile-value');
       return v.length === 4; })()", timeout = 90 * 1000)
  mobile <- offenders_js("#mobile_container", ".kpi-mobile", ".kpi-mobile-value", "p")
  for (w in c(320, 375, 390, 414)) {
    app$set_window_size(w, 812)
    Sys.sleep(0.4)
    expect_equal(app$get_js(mobile), "ok", info = paste("phone view at", w, "px"))
  }
})
