# app/logic/idle_session.R
# When the server should end a session the browser no longer uses.
#
# The host bills for as long as a browser holds the connection open. The page
# script app/static/js/wbes-idle.js pauses itself after 20 minutes without use
# and sends a heartbeat every minute with the time since its last use. The
# server ends a session when those heartbeats stop (the browser went away
# without closing the connection) or report more idle time than the page
# itself allows (the page failed to pause).

#' Seconds without a heartbeat after which the browser is taken to be gone.
#' Hidden tabs may slow their timers to one tick a minute, so this allows two
#' missed beats and a margin.
#' @export
HEARTBEAT_TIMEOUT_S <- 150

#' Idle time after which the server ends the session even if the page did not
#' pause itself (the page pauses at 20 minutes).
#' @export
IDLE_LIMIT_S <- 30 * 60

#' Should the server end this session?
#'
#' @param now Current time in seconds.
#' @param last_beat Time of the latest heartbeat in seconds, or NULL when the
#'   page has sent none (an older page without the script); such sessions are
#'   left alone.
#' @param idle_ms Idle time the page reported with its latest heartbeat, in
#'   milliseconds.
#' @return TRUE or FALSE
#' @export
session_expired <- function(now, last_beat, idle_ms = NULL,
                            beat_timeout = HEARTBEAT_TIMEOUT_S, idle_limit = IDLE_LIMIT_S) {
  if (is.null(last_beat)) return(FALSE)
  since_beat <- now - last_beat
  if (since_beat > beat_timeout) return(TRUE)
  idle_s <- suppressWarnings(as.numeric(idle_ms)) / 1000
  length(idle_s) == 1 && !is.na(idle_s) && idle_s + since_beat > idle_limit
}
