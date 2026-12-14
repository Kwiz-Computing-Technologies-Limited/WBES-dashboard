# app/logic/kpi_tiles.R
# The figure inside a value tile (.kpi-box).
#
# A large count carries two forms: the full figure (1,623,000) and a compact one
# (1.62 M). The stylesheet shows the full figure while the tile is wide enough
# and the compact one when the tile is narrow (a container query on the tile),
# so a figure is never cut off on a phone. Whichever form shows, the full
# figure is the tile's tooltip and what a screen reader reads.

box::use(
  shiny[tags]
)

#' Full and compact forms of a count
#'
#' Counts under 10,000 (and years) stay as they are, with no separator and no
#' compact form. Larger counts get a full form with thousands separators and a
#' compact form to three significant figures (27.2 k, 1.62 M).
#'
#' @param x A single number.
#' @return A list: text (the compact form, or the number as it is) and full
#'   (the full form, or NULL when there is no separate compact form).
#' @export
kpi_number <- function(x) {
  if (length(x) != 1 || is.na(x)) return(list(text = "n.a.", full = NULL))
  x <- as.numeric(x)
  if (abs(x) < 1e4) {
    return(list(text = format(round(x), scientific = FALSE, trim = TRUE), full = NULL))
  }
  full <- format(round(x), big.mark = ",", scientific = FALSE, trim = TRUE)
  sig3 <- function(v) trimws(formatC(signif(v, 3), format = "fg", digits = 3))
  text <- if (abs(signif(x, 3)) >= 1e6) paste0(sig3(x / 1e6), " M") else paste0(sig3(x / 1e3), " k")
  list(text = text, full = full)
}

#' The value line of a tile
#'
#' A number gets the full and compact forms described above; text (a year
#' range, a region name, a percentage already formatted) is shown as it is and
#' may wrap.
#'
#' @param x A single number, or text.
#' @param class Extra classes for the value element.
#' @param style Optional inline style (the colour of some tiles).
#' @return A div.kpi-value.
#' @export
kpi_figure <- function(x, class = NULL, style = NULL) {
  if (!is.numeric(x)) {
    return(tags$div(class = paste(c("kpi-value", class), collapse = " "), style = style, x))
  }
  n <- kpi_number(x)
  cls <- paste(c("kpi-value", "kpi-number", class), collapse = " ")
  if (is.null(n$full)) return(tags$div(class = cls, style = style, n$text))
  tags$div(
    class = cls, style = style, title = n$full,
    tags$span(class = "kpi-full", `aria-hidden` = "true", n$full),
    tags$span(class = "kpi-compact", `aria-hidden` = "true", n$text),
    tags$span(class = "kpi-sr", n$full)
  )
}
