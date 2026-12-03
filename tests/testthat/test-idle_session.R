# tests/testthat/test-idle_session.R
# The server ends sessions whose page stopped sending heartbeats or stayed idle
# past the limit, so the host can stop; pages without the script are left alone.

options(box.path = here::here())

box::use(
  testthat[test_that, expect_true, expect_false],
  app/logic/idle_session[session_expired, HEARTBEAT_TIMEOUT_S, IDLE_LIMIT_S]
)

test_that("a page that never sent a heartbeat is left alone", {
  expect_false(session_expired(now = 1e6, last_beat = NULL, idle_ms = NULL))
})

test_that("a live, recently used page stays", {
  expect_false(session_expired(now = 1000, last_beat = 990, idle_ms = 5000))
})

test_that("a browser that stopped sending heartbeats is ended", {
  expect_false(session_expired(now = 1000, last_beat = 1000 - HEARTBEAT_TIMEOUT_S, idle_ms = 0))
  expect_true(session_expired(now = 1000, last_beat = 1000 - HEARTBEAT_TIMEOUT_S - 1, idle_ms = 0))
})

test_that("a page idle past the limit is ended even if it did not pause itself", {
  limit_ms <- IDLE_LIMIT_S * 1000
  expect_false(session_expired(now = 1000, last_beat = 1000, idle_ms = limit_ms - 1000))
  expect_true(session_expired(now = 1000, last_beat = 1000, idle_ms = limit_ms + 1000))
  # idle time keeps growing between heartbeats
  expect_true(session_expired(now = 1060, last_beat = 1000, idle_ms = limit_ms - 30000))
})

test_that("a malformed idle value does not end the session", {
  expect_false(session_expired(now = 1000, last_beat = 1000, idle_ms = "soon"))
  expect_false(session_expired(now = 1000, last_beat = 1000, idle_ms = list()))
})
