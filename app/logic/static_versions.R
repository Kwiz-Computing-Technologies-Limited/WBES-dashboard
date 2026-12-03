# app/logic/static_versions.R
# A version in the URL of every file the page loads from app/static.
#
# Browsers and the Cloudflare proxy keep static files for hours (the live site
# sends `Cache-Control: max-age=14400` for app.min.css), and the file names
# never change, so a returning visitor kept the old stylesheet and scripts after
# a deploy. Each local static link in the served page now ends in `?v=<hash>`,
# a short hash of that file's contents: a changed file gets a new URL, which
# misses every cache, while unchanged files keep theirs and stay cached.
#
# The links rhino adds itself (static/css/app.min.css, static/js/app.min.js,
# static/favicon.ico) sit outside app/main.R's UI, so the versions are applied
# to the whole served page by wrapping the app's page handler (see app.R).

box::use(
  tools[md5sum]
)

#' Short content hash of every file under the static folder
#'
#' @param static_dir Folder served at `static/` (rhino serves app/static there).
#' @param n Number of hex characters kept from each file's MD5.
#' @return Named character vector: names are the served paths ("static/..."),
#'   values the hashes.
#' @export
static_versions <- function(static_dir = "app/static", n = 10) {
  files <- list.files(static_dir, recursive = TRUE)
  if (length(files) == 0) return(character(0))
  hashes <- unname(md5sum(file.path(static_dir, files)))
  stats::setNames(substr(hashes, 1, n), paste0("static/", files))
}

#' Add `?v=<hash>` to every src and href in `html` that names a static file
#'
#' Only attribute values that start with `static/` (optionally `./` or `/`)
#' and carry no query string are changed, and only for files in `versions`.
#' Links to other sites, Shiny's own versioned paths and links that already
#' have a query string are left as they are.
#'
#' @param html The page as one string.
#' @param versions Output of static_versions().
#' @return The page with versioned static links.
#' @export
version_static_urls <- function(html, versions) {
  if (length(versions) == 0 || !nzchar(html)) return(html)
  pattern <- "(\\b(?:src|href)\\s*=\\s*)([\"'])((?:\\./|/)?(static/[^\"'?#]+))\\2"
  hits <- gregexpr(pattern, html, perl = TRUE)
  regmatches(html, hits) <- lapply(regmatches(html, hits), function(found) {
    vapply(found, function(one) {
      parts <- regmatches(one, regexec(pattern, one, perl = TRUE))[[1]]
      version <- versions[parts[5]]
      if (is.na(version)) return(one)
      paste0(parts[2], parts[3], parts[4], "?v=", version, parts[3])
    }, character(1), USE.NAMES = FALSE)
  })
  html
}

#' Serve the app's pages with versioned static links
#'
#' Wraps the page handler of a Shiny app object so every HTML page it sends
#' goes through version_static_urls(). The versions are worked out once, when
#' the app starts: a deploy ships new files and starts a new process.
#'
#' @param app A shiny.appobj, as returned by rhino::app().
#' @param static_dir Folder served at `static/`.
#' @return The same app object, with its page handler wrapped.
#' @export
with_static_versions <- function(app, static_dir = "app/static") {
  versions <- static_versions(static_dir)
  serve_page <- app$httpHandler
  app$httpHandler <- function(req) {
    resp <- serve_page(req)
    if (is.list(resp) && is.character(resp$content) && length(resp$content) == 1) {
      resp$content <- version_static_urls(resp$content, versions)
    }
    resp
  }
  app
}
