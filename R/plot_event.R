#' Plots time-series using the echarts4r package
#'
#' @description
#' Function filters x to event and creates a echarts4r plot
#'
#' @import echarts4r
#'
#' @param x rain4drain.to_semi_ts() data object
#' @param event event_id in rain4drain.to_semi_ts() data object
#'
#' @return returns a echarts4r-plot-object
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
#' event_plot <- plot_event(semi_ts, event = 1641)
#' }
plot_event <- function(x,
                       event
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
      x <- x[, let(
        precip_cumsum_mm = cumsum(precip_mm),
        down_time = data.table::fcase(
          flag %chin% c('A', 'I'), as.integer(-1),
          flag %chin% c('V', 'M', 'lead', 'trail'), NA_integer_,
          default = NA_integer_
          )
        )]
    } else {
      message('event not found in event_id')
      stop()
    }
  }

  plot_out <-
    x |>
    echarts4r::e_charts(timestamp) |>
    echarts4r::e_x_axis(axisLabel = list(fontSize = 16)) |>
    echarts4r::e_y_axis(axisLabel = list(fontSize = 24)) |>
    echarts4r::e_y_axis(index = 1, axisLabel = list(fontSize = 24)) |>
    echarts4r::e_text_style(fontSize = 16) |>
    echarts4r::e_axis_labels(y = 'precipitation [mm]') |>
    echarts4r::e_step(precip_mm,
                      name = "precipitation",
                      step = c("middle"),
                      fill = TRUE,
                      #lineStyle = list(width = 3),
                      symbolSize = 5

    ) |>
    echarts4r::e_step(precip_cumsum_mm,
                      name = "kumulative precipitation",
                      step = c("middle"),
                      #lineStyle = list(width = 3),
                      symbolSize = 0

                      #x_index = 1, y_index = 1
    ) |>
    echarts4r::e_step(down_time,
                      name = "down-time",
                      step = c("middle"),
                      #lineStyle = list(width = 3),
                      symbolSize = 0

                      #x_index = 1, y_index = 1
    ) |>
    echarts4r::e_tooltip(trigger = "axis") |>
    echarts4r::e_toolbox_feature(feature = c("saveAsImage")) |>
    echarts4r::e_legend(top = 5) |>
    echarts4r::e_grid(left = 100) |>
    echarts4r::e_datazoom()
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned plot')
  plot_out
  # ____________________________________________________________________________
}
