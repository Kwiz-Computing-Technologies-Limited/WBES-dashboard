# tests/testthat/test-mode_parity_live.R
# On the full data, each data mode's figures follow their definition
# (helper-mode_parity.R): every indicator of every economy in view, the
# headline counts and the notes, for each filter set, in the firm mode and in
# the public (aggregated) mode, and no figure that a firm answered is blank in
# either (nothing suppressed). Runs on Modal, where the tests step copies the
# private firm table and builds the public set from it; skipped elsewhere.
# Reports pass or fail only, never a firm.

options(box.path = here::here())

box::use(
  testthat[test_that, skip_if, expect_gt, expect_equal]
)

test_that("on the full data, each mode's figures follow their definition", {
  modes <- live_modes()
  skip_if(is.null(modes$firm) || is.null(modes$aggregated),
          "needs the firm table and the public set built from it (Modal)")
  # the public set holds every firm of the firm table
  expect_equal(sum(modes$aggregated$processed$n_firms), nrow(modes$firm$processed))
  compared <- 0
  for (case in names(LIVE_SETS)) {
    compared <- compared +
      expect_mode_definitions(modes$firm, modes$aggregated, LIVE_SETS[[case]], case)
  }
  message(sprintf("figures compared with their definition, both modes: %s",
                  format(compared, big.mark = ",")))
  expect_gt(compared, 10000)
})
