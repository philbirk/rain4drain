#' Plots time-series using the dygraph package
#'
#' @description
#' Function converts x to xts::xts() object to plot with the package dygraphs
#'
#' @import xts
#' @import dygraphs
#'
#' @param x rain4drain.to_semi_ts() data object
#' @param event event_id in rain4drain.to_semi_ts() data object
#'
#' @return returns a dygraphs-plot-object
#' @export
#'
#' @examples
#' \dontrun{
#' semi_ts <- to_semi_ts(read_pi(station = '0101',
#'                               start_time = '2000-01-01 00:00:00',
#'                               end_time = '2025-01-01 00:00:00',
#'                               time_step = 5,
#'                               time_zone = 'CET'))
#'
#' ts_plot <- plot_ts(semi_ts)
#' ts_plot <- plot_ts(semi_ts, event = 1641)
#' }
plot_ts <- function(x,
                    event = NULL
) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(data.table::is.data.table(x))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    x <- to_semi_ts(data.table::copy(pi_data))
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  if(!is.null(event) & is.numeric(event)) {
    if(event %in% x$event_id) {
      x <- x[x$event_id == event,]
    } else {
      message('event not found in event_id')
      stop()
    }
  }

  ts_xts <- xts::xts(x = x$precip_mm, order.by = x$timestamp)

  plot_out <-
    dygraphs::dygraph(ts_xts) |>
    dygraphs::dyOptions(
      stepPlot = TRUE,
      labelsUTC = TRUE,
      fillGraph=TRUE,
      fillAlpha=0.1,
      drawGrid = FALSE,
      colors="cornflowerblue"
    ) |>
    dygraphs::dyAxis("y", label = "precipitation [mm]") |>
    dygraphs::dyRangeSelector() |>
    dygraphs::dyCrosshair(direction = "vertical") |>
    dygraphs::dyHighlight(highlightCircleSize = 5,
                          highlightSeriesBackgroundAlpha = 0.2,
                          hideOnMouseOut = FALSE)
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned plot')
  plot_out
  # ____________________________________________________________________________
}
