# tests/testthat/test-static_versions.R
# Every file the page loads from app/static has a version in its URL that
# changes when the file changes, so a deploy reaches visitors whose browser or
# the proxy still holds the old copy (the live site caches app.min.css for four
# hours under a URL that never changed). Unchanged files keep their URL.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_match, expect_gt,
           expect_length],
  app/logic/static_versions[static_versions, version_static_urls, with_static_versions]
)

write_file <- function(path, text) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  writeLines(text, path)
}

test_that("each static file gets a short hash of its contents", {
  dir <- withr::local_tempdir()
  write_file(file.path(dir, "css", "app.min.css"), "body{color:red}")
  write_file(file.path(dir, "js", "a.js"), "var a = 1;")
  v <- static_versions(dir)
  expect_equal(sort(names(v)), c("static/css/app.min.css", "static/js/a.js"))
  expect_true(all(grepl("^[0-9a-f]{10}$", v)))
  expect_equal(v[["static/js/a.js"]],
               substr(unname(tools::md5sum(file.path(dir, "js", "a.js"))), 1, 10))
})

test_that("a changed file gets a new URL and an unchanged one keeps its URL", {
  dir <- withr::local_tempdir()
  write_file(file.path(dir, "css", "app.min.css"), ".navbar{z-index:500}")
  write_file(file.path(dir, "js", "a.js"), "var a = 1;")
  page <- paste0('<link href="static/css/app.min.css" rel="stylesheet"/>',
                 '<script src="static/js/a.js"></script>')
  before <- version_static_urls(page, static_versions(dir))
  write_file(file.path(dir, "css", "app.min.css"), ".navbar{z-index:1035}")
  after <- version_static_urls(page, static_versions(dir))

  css_url <- function(html) regmatches(html, regexpr("static/css/app\\.min\\.css[^\"]*", html))
  js_url <- function(html) regmatches(html, regexpr("static/js/a\\.js[^\"]*", html))
  expect_match(css_url(before), "\\?v=[0-9a-f]{10}$")
  expect_false(identical(css_url(before), css_url(after)))
  expect_equal(js_url(before), js_url(after))
})

test_that("only local static links without a query string are versioned", {
  versions <- c("static/favicon.ico" = "abc1234567", "static/js/a.js" = "0123456789")
  page <- paste(
    '<link rel="icon" href="static/favicon.ico">',
    "<script src='./static/js/a.js'></script>",
    '<script src="/static/js/a.js"></script>',
    '<script src="static/js/a.js?v=old"></script>',
    '<a href="https://example.org/static/js/a.js">x</a>',
    '<script src="shared/shiny.min.js"></script>',
    '<img src="static/images/missing.svg">',
    "<p>static/js/a.js in text</p>"
  )
  out <- version_static_urls(page, versions)
  expect_match(out, 'href="static/favicon.ico?v=abc1234567"', fixed = TRUE)
  expect_match(out, "src='./static/js/a.js?v=0123456789'", fixed = TRUE)
  expect_match(out, 'src="/static/js/a.js?v=0123456789"', fixed = TRUE)
  expect_match(out, 'src="static/js/a.js?v=old"', fixed = TRUE)
  expect_match(out, 'href="https://example.org/static/js/a.js"', fixed = TRUE)
  expect_match(out, 'src="shared/shiny.min.js"', fixed = TRUE)
  expect_match(out, 'src="static/images/missing.svg"', fixed = TRUE)
  expect_match(out, "<p>static/js/a.js in text</p>", fixed = TRUE)
})

test_that("the wrapped page handler versions the page and passes other responses through", {
  dir <- withr::local_tempdir()
  write_file(file.path(dir, "css", "app.min.css"), "body{}")
  app <- structure(list(httpHandler = function(req) {
    if (identical(req$PATH_INFO, "/")) {
      list(status = 200L, content_type = "text/html; charset=UTF-8",
           content = '<link href="static/css/app.min.css">', headers = list())
    } else {
      NULL
    }
  }), class = "shiny.appobj")
  wrapped <- with_static_versions(app, static_dir = dir)
  expect_match(wrapped$httpHandler(list(PATH_INFO = "/"))$content,
               'href="static/css/app\\.min\\.css\\?v=[0-9a-f]{10}"')
  expect_equal(wrapped$httpHandler(list(PATH_INFO = "/other")), NULL)
})

test_that("every local static link in the served page carries its file's version", {
  withr::local_dir(here::here())   # rhino and main.R resolve app/ by relative path
  withr::local_options(lifecycle_verbosity = "quiet")
  served <- source("app.R", local = new.env())$value
  resp <- served$httpHandler(list(
    REQUEST_METHOD = "GET", PATH_INFO = "/", QUERY_STRING = "",
    HTTP_USER_AGENT = "Mozilla/5.0 (Macintosh)"
  ))
  html <- paste(as.character(resp$content), collapse = "")
  link_pattern <- "\\b(?:src|href)\\s*=\\s*[\"'](?:\\./|/)?static/[^\"']*[\"']"
  links <- regmatches(html, gregexpr(link_pattern, html, perl = TRUE))[[1]]
  urls <- sub("^[^\"']*[\"'](?:\\./|/)?", "", sub("[\"']$", "", links), perl = TRUE)

  # rhino's own links and the ones app/main.R adds are all there
  for (f in c("static/css/app.min.css", "static/js/app.min.js", "static/js/wbes-downloads.js",
              "static/js/wbes-idle.js", "static/js/wbes-navbar.js", "static/favicon.ico",
              "static/images/kct-logo.svg")) {
    expect_true(any(startsWith(urls, paste0(f, "?v="))), info = f)
  }
  versions <- static_versions("app/static")
  expect_gt(length(urls), 6)
  for (u in urls) {
    path <- sub("\\?.*$", "", u)
    expect_true(path %in% names(versions), info = u)
    expect_equal(u, paste0(path, "?v=", versions[[path]]), info = u)
  }
})
