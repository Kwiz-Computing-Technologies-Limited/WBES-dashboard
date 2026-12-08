# tests/testthat/test-chart_downloads.R
# Chart and map downloads are made in the browser (app/static/js/wbes-downloads.js)
# from the chart on screen. Every download button must name an output that is a
# chart or a map on the same page, and no server code may try to save widgets
# (that needs pandoc, which the image does not have).

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_length, expect_match]
)

app_sources <- function() {
  files <- list.files(here::here("app"), pattern = "\\.R$", recursive = TRUE, full.names = TRUE)
  stats::setNames(lapply(files, readLines, warn = FALSE), files)
}

test_that("no server code saves widgets or reads outputs back", {
  src <- app_sources()
  pattern <- "saveWidget|output\\$[A-Za-z0-9_]+\\(\\)"
  hits <- names(src)[vapply(src, function(x) any(grepl(pattern, x)), logical(1))]
  expect_length(hits, 0)
})

test_that("the page loads the download and idle scripts, and they exist", {
  main <- paste(readLines(here::here("app/main.R"), warn = FALSE), collapse = "\n")
  for (js in c("wbes-downloads.js", "wbes-idle.js")) {
    expect_match(main, paste0("static/js/", js), fixed = TRUE)
    expect_true(file.exists(here::here("app/static/js", js)))
  }
})

test_that("every chart download button names a chart or map on the page", {
  withr::local_dir(here::here())   # main.R compiles app/styles/main.scss by relative path
  withr::local_options(lifecycle_verbosity = "quiet")   # bslib navbar notice from main.R
  box::use(app/main)
  html <- htmltools::renderTags(
    main$ui(list(QUERY_STRING = "", HTTP_USER_AGENT = "Mozilla/5.0 (Macintosh)"))
  )$html
  starts <- regmatches(html, gregexpr("<(div|button)\\b[^>]*>", html))[[1]]
  attr_of <- function(tag, name) {
    m <- regmatches(tag, regexec(paste0("\\b", name, "=\"([^\"]*)\""), tag))[[1]]
    if (length(m) == 2) m[2] else NA_character_
  }
  buttons <- starts[grepl("wbes-chart-download", starts, fixed = TRUE)]
  targets <- vapply(buttons, attr_of, "", "data-chart", USE.NAMES = FALSE)
  kinds <- vapply(buttons, attr_of, "", "data-kind", USE.NAMES = FALSE)
  ids <- vapply(starts, attr_of, "", "id", USE.NAMES = FALSE)
  classes <- vapply(starts, attr_of, "", "class", USE.NAMES = FALSE)
  widget <- ifelse(grepl("\\bplotly\\b", classes), "chart",
                   ifelse(grepl("\\bleaflet\\b", classes), "map", NA))
  found <- widget[match(targets, ids)]
  expect_equal(sum(is.na(found)), 0)
  expect_equal(found, kinds)
  expect_equal(length(targets), 227)
  expect_equal(as.vector(table(kinds)[c("chart", "map")]), c(192, 35))
  expect_equal(anyDuplicated(targets), 0)
})
