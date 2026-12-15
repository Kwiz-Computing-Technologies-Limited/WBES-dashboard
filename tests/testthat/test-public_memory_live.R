# tests/testthat/test-public_memory_live.R
# The public copy must start and run within its host's memory. shinyapps.io
# runs it on a "large" instance (1 GB) and stops it when it uses more, as it
# did on 15 Dec 2026 (1.38 GB at start-up). This stages the bundle that
# scripts/deploy_shinyapps.R uploads (scripts/public_bundle.R), starts it as
# shinyapps.io does (in its own directory, with its .Renviron), opens it in a
# browser, sets the filters that make it work from the cells (All Years, a
# sector, a size, a region) on the pages that use them, then reads the R
# process's peak resident memory (VmHWM). It fails above PUBLIC_MEMORY_LIMIT_MB.
# Runs on Modal, where the tests step builds the public set; skipped where the
# public set, Linux's /proc or a browser is missing.

options(box.path = here::here())

box::use(
  testthat[test_that, skip_if, skip_if_not, skip_if_not_installed, expect_lt, expect_gt, expect_true]
)

# Comfortably under the 1,024 MB of the shinyapps.io instance
PUBLIC_MEMORY_LIMIT_MB <- 850

# A /proc/<pid>/status field, in MB (VmHWM: the peak resident memory)
status_mb <- function(pid, field = "VmHWM") {
  status <- readLines(sprintf("/proc/%d/status", pid))
  kb <- as.numeric(gsub("[^0-9]", "", grep(paste0("^", field, ":"), status, value = TRUE)))
  if (length(kb) == 1) kb / 1024 else NA_real_   # some kernels (Modal's gVisor) leave fields out
}
peak_mb <- function(pid) status_mb(pid, "VmHWM")
# One line of the memory profile, added to the file WBES_MEMORY_REPORT names
# (the Modal tests and memory steps print it) or given as a message
report <- function(pid, what) {
  line <- sprintf("public mode memory, %-34s peak %4.0f MB; resident %4.0f MB (own %4.0f, mapped files %4.0f)",
                  what, peak_mb(pid), status_mb(pid, "VmRSS"), status_mb(pid, "RssAnon"), status_mb(pid, "RssFile"))
  out <- Sys.getenv("WBES_MEMORY_REPORT")
  if (nzchar(out)) cat(line, "\n", sep = "", file = out, append = TRUE) else message(line)
}

bundle <- new.env()
sys.source(here::here("scripts/public_bundle.R"), envir = bundle)

test_that("public mode starts and runs within the public host's memory", {
  skip_if_not(length(bundle$public_bundle_missing(here::here())) == 0,
              "public set not built (scripts/build_public_cells.R; the Modal tests step builds it)")
  skip_if_not(file.exists("/proc/self/status"), "peak memory is read from Linux's /proc")
  skip_if_not_installed("shinytest2")
  skip_if_not_installed("processx")
  skip_if_not_installed("chromote")
  skip_if(is.null(chromote::find_chrome()), "no Chrome or Chromium for the browser check")
  withr::local_envvar(NOT_CRAN = "true")

  # the deploy's bundle, started in its own directory with its .Renviron
  stage <- file.path(withr::local_tempdir(), "wbes-dashboard")
  bundle$stage_public_bundle(stage, root = here::here())
  renv_lines <- grep("=", readLines(file.path(stage, ".Renviron")), value = TRUE)
  renv_vars <- stats::setNames(sub("^[^=]*=", "", renv_lines), sub("=.*$", "", renv_lines))
  port <- httpuv::randomPort()
  app_proc <- processx::process$new(
    "R", c("-q", "-e", sprintf("options(shiny.port = %dL, shiny.host = '127.0.0.1'); shiny::runApp('.')", port)),
    wd = stage, env = c("current", renv_vars),
    stdout = "|", stderr = "2>&1", cleanup = TRUE
  )
  withr::defer(app_proc$kill())
  log <- character(0)
  started <- Sys.time()
  while (!any(grepl("Listening on", log)) && app_proc$is_alive() &&
         difftime(Sys.time(), started, units = "secs") < 300) {
    app_proc$poll_io(2000)
    log <- c(log, app_proc$read_output_lines())
  }
  # not starting (for example killed for memory) is a failure, never a skip
  expect_true(any(grepl("Listening on", log)),
              info = paste("the app did not start:", paste(utils::tail(log, 5), collapse = " | ")))
  if (!any(grepl("Listening on", log))) return(invisible())
  # it runs on the public cells, read from the bundle's .rds files (rhino logs
  # to app.log in the app's directory, config.yml)
  app_log <- file.path(stage, "app.log")
  expect_true(file.exists(app_log) &&
                any(grepl("loaded processed from aggregated cells", readLines(app_log, warn = FALSE))))
  at_start <- peak_mb(app_proc$get_pid())
  report(app_proc$get_pid(), "started")

  app <- shinytest2::AppDriver$new(
    sprintf("http://127.0.0.1:%d", port), name = "public-memory", width = 1440, height = 900,
    load_timeout = 180 * 1000, timeout = 120 * 1000
  )
  withr::defer(app$stop())
  firms <- "(function () { var t = document.querySelector('#overview-kpi_firms .kpi-value');
    return t ? t.textContent.trim().length : 0; })()"
  app$wait_for_js(paste(firms, "> 0"), timeout = 120 * 1000)
  report(app_proc$get_pid(), "one session, overview")
  # views worked out from the cells, on the pages that use the firm rows
  for (page in c("overview", "finance", "benchmark_sector", "infrastructure")) {
    app$run_js(sprintf("document.querySelector(\".navbar a[data-bs-toggle='tab'][data-value='%s']\").click()", page))
    for (inputs in list(list(global_year_filter = "all"), list(global_sector_filter = "Manufacturing"),
                        list(global_firm_size_filter = "small(<20)"), list(global_region_filter = "AFR"),
                        list(global_region_filter = "all", global_sector_filter = "all",
                             global_firm_size_filter = "all", global_year_filter = "latest"))) {
      do.call(app$set_inputs, c(inputs, list(wait_ = FALSE)))
      app$wait_for_idle(duration = 500, timeout = 120 * 1000)
    }
    report(app_proc$get_pid(), paste("filters set on", page))
  }
  expect_gt(app$get_js(firms), 0)
  peak <- peak_mb(app_proc$get_pid())
  report(app_proc$get_pid(), sprintf("result (limit %d MB)", PUBLIC_MEMORY_LIMIT_MB))
  expect_lt(peak, PUBLIC_MEMORY_LIMIT_MB,
            label = sprintf("public mode peak memory (%.0f MB at start-up)", at_start))
})
