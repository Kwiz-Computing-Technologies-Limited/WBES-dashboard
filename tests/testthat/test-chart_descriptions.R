# tests/testthat/test-chart_descriptions.R
# Every chart and map, on the desktop pages and in the Mobile View, carries a
# short plain-English description under it, above the source line. The text
# goes in through the caption helpers (create_chart_caption() in
# app/logic/chart_utils.R, called by each module's chart_with_download() /
# chart_with_caption() wrapper and by map_with_caption()), so every
# description looks the same.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_equal, expect_true, expect_false, expect_match, expect_length]
)

wrappers <- c("chart_with_download", "chart_with_caption", "map_with_caption")

# All calls to `fns` inside an expression, skipping empty arguments.
find_calls <- function(e, fns) {
  found <- list()
  if (is.call(e) && is.name(e[[1]]) && as.character(e[[1]]) %in% fns) found <- list(e)
  if (is.call(e) || is.pairlist(e) || is.expression(e)) {
    parts <- as.list(e)
    for (i in seq_along(parts)) {
      if (identical(parts[[i]], quote(expr = ))) next
      if (is.call(parts[[i]]) || is.pairlist(parts[[i]]) || is.expression(parts[[i]])) {
        found <- c(found, find_calls(parts[[i]], fns))
      }
    }
  }
  found
}

view_files <- function() {
  files <- list.files(here::here("app/view"), pattern = "^mod_.*[.]R$", full.names = TRUE)
  files[basename(files) != "mod_mobile_ui.R"]   # the Mobile View is a separate Framework7 page
}

# A description must be a string literal or paste() of string literals.
description_text <- function(call) {
  d <- call$description
  if (is.null(d)) return(NA_character_)
  if (!all(all.names(d) %in% c("paste", "paste0"))) return(NA_character_)
  out <- eval(d, envir = baseenv())
  if (is.character(out) && length(out) == 1) out else NA_character_
}

test_that("every chart and map call in the desktop modules passes a description", {
  calls <- unlist(lapply(view_files(), function(f) {
    find_calls(parse(f, keep.source = FALSE), wrappers)
  }), recursive = FALSE)
  texts <- vapply(calls, description_text, "")
  ids <- vapply(calls, function(cl) as.character(cl[[3]]), "")
  expect_equal(length(calls), 279)
  expect_equal(ids[is.na(texts) | !nzchar(trimws(texts))], character(0))
})

# Calls with a plotly or leaflet output among their own arguments.
output_parents <- function(e) {
  found <- list()
  if (!(is.call(e) || is.pairlist(e) || is.expression(e))) return(found)
  parts <- as.list(e)
  parts <- parts[!vapply(parts, identical, logical(1), quote(expr = ))]
  outputs <- vapply(parts, function(a) {
    is.call(a) && is.name(a[[1]]) && as.character(a[[1]]) %in% c("plotlyOutput", "leafletOutput")
  }, logical(1))
  if (is.call(e) && any(outputs)) found <- list(e)
  for (a in parts) found <- c(found, output_parents(a))
  found
}

has_described_caption <- function(parent) {
  captions <- find_calls(parent, "create_chart_caption")
  length(captions) == 1 && !is.na(description_text(captions[[1]]))
}

test_that("a chart placed without a wrapper has a described caption beside it", {
  # Outside the wrapper definitions, only the Custom Analysis page builds its
  # charts by hand (on the server, after the visitor picks indicators).
  raw <- list()
  for (f in view_files()) {
    exprs <- as.list(parse(f, keep.source = FALSE))
    is_wrapper_def <- vapply(exprs, function(e) {
      is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]]) %in% wrappers
    }, logical(1))
    raw <- c(raw, output_parents(as.expression(exprs[!is_wrapper_def])))
  }
  expect_equal(length(raw), 4)
  expect_true(all(vapply(raw, has_described_caption, logical(1))))
})

test_that("every chart and map in the Mobile View has a described caption beside it", {
  parents <- output_parents(parse(here::here("app/view/mod_mobile_ui.R"), keep.source = FALSE))
  expect_equal(length(parents), 12)
  expect_true(all(vapply(parents, has_described_caption, logical(1))))
})

test_that("the caption helper puts the description above the source line", {
  box::use(app/logic/chart_utils)
  with_text <- as.character(chart_utils$create_chart_caption("x", "Each bar is a country."))
  expect_match(
    with_text, "<p class=\"chart-description\">Each bar is a country.</p>\\s*<span>Source:",
    perl = TRUE
  )
  without <- as.character(chart_utils$create_chart_caption("x"))
  expect_false(grepl("chart-description", without, fixed = TRUE))
  map <- chart_utils$map_with_caption(identity, "m", description = "Each circle is a country.")
  expect_match(as.character(map), "chart-description\">Each circle is a country.<", fixed = TRUE)
})

test_that("each of the 267 charts and maps shows its own plain description on the page", {
  withr::local_dir(here::here())   # main.R compiles app/styles/main.scss by relative path
  withr::local_options(lifecycle_verbosity = "quiet")
  box::use(app/main)
  html <- htmltools::renderTags(
    main$ui(list(QUERY_STRING = "", HTTP_USER_AGENT = "Mozilla/5.0 (Macintosh)"))
  )$html
  widget <- paste0(
    "<div class=\"(plotly|leaflet) html-widget html-widget-output[^\"]*\" ",
    "id=\"([^\"]+)\"[^>]*></div>"
  )
  m <- gregexpr(widget, html, perl = TRUE)[[1]]
  tags <- regmatches(html, list(m))[[1]]
  ids <- sub(".*id=\"([^\"]+)\".*", "\\1", tags)
  kinds <- ifelse(grepl("class=\"leaflet", tags, fixed = TRUE), "map", "chart")
  # Desktop pages: 222 charts and 35 maps; Mobile View: 9 charts and 1 map.
  expect_equal(as.vector(table(kinds)[c("chart", "map")]), c(252, 37))

  # The description is the first thing in the caption that follows the output.
  after <- substring(html, m + attr(m, "match.length"), m + attr(m, "match.length") + 2000)
  caption <- paste0(
    "^\\s*<div class=\"chart-caption[^\"]*\"[^>]*>",
    "\\s*<p class=\"chart-description\">([^<]*)</p>"
  )
  desc <- vapply(regmatches(after, regexec(caption, after)), function(x) {
    if (length(x) == 2) x[2] else NA_character_
  }, "")
  expect_equal(ids[is.na(desc)], character(0))

  desc <- gsub("&#39;", "'", gsub("&amp;", "&", desc))
  sentences <- lengths(strsplit(trimws(desc), "(?<=[.!?])\\s+", perl = TRUE))
  expect_equal(ids[sentences > 2], character(0))                 # one or two sentences
  expect_equal(ids[nchar(desc) < 40 | nchar(desc) > 300], character(0))
  expect_equal(ids[!grepl("[.]$", desc)], character(0))
  expect_equal(ids[grepl("—|–", desc)], character(0))  # no em or en dashes
  page <- sub("-.*", "", ids)
  dup <- duplicated(paste(page, desc))
  expect_equal(ids[dup], character(0))                           # different within a page
})

test_that("the description is styled and goes into the downloads", {
  rule <- ".chart-caption .chart-description{"
  scss <- gsub("\\s+", " ", paste(readLines(here::here("app/styles/main.scss")), collapse = " "))
  expect_match(scss, ".chart-caption .chart-description {", fixed = TRUE)
  shipped <- paste(readLines(here::here("app/static/css/app.min.css"), warn = FALSE), collapse = "")
  expect_match(shipped, rule, fixed = TRUE)
  js <- paste(readLines(here::here("app/static/js/wbes-downloads.js")), collapse = "\n")
  expect_match(js, "function descriptionOf(el)", fixed = TRUE)
  expect_match(js, "chartPng(el, source, description)", fixed = TRUE)
  expect_match(js, "chartHtml(el, title, source, description)", fixed = TRUE)
  expect_match(js, "mapHtml(id, title, source, description)", fixed = TRUE)
  # The source line in a download leaves the description out.
  expect_match(js, "!(n.classList && n.classList.contains('chart-description'))", fixed = TRUE)
})
