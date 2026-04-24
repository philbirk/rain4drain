#' Plots stats from rain4drain.to_stats() object
#'
#' @description
#' Plotting function for
#' - return-period
#' - dwd warning level
#' - return-period over duration
#'
#' @import echarts4r
#' @import data.table
#'
#'
#' @param x rain4drain.to_stats() object
#' @param type type of plot: c('return_period',
#'                            'dwd_warning',
#'                            'duration_return_period')
#'
#'
#' @return returns a echarts4r-plot-object
#' @export
#'
#' @examples
#' \dontrun{
#' pi_data <- read_pi(station = '0101',
#'                    start_time = '2000-01-01 00:00:00',
#'                    end_time = '2025-01-01 00:00:00',
#'                    time_step = 5,
#'                    time_zone = 'CET')
#'
#' x <- rain4drain::to_stats(rain4drain::to_semi_ts(data.table::copy(pi_data)))
#'
#' plot_return_perriod <- plot_stats(x)
#' plot_return_perriod <- plot_stats(x, 'return_period')
#' }
plot_stats <- function(x,
                       type = 'return_period'
) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(data.table::is.data.table(x))
  stopifnot(is.character(station))
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    x <- rain4drain::to_stats(rain4drain::to_semi_ts(data.table::copy(pi_data), event_sep_time = 24*60), kostra_bwb_type = "MAX")
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # def data.table
  plot_x <-
    data.table::copy(x)[,
           event_id_duration_levels := paste(event_id,
                                             event_start,
                                             event_end,
                                             event_duration,
                                             precip_sum_mm,
                                             precip_max_mmh,
                                             precip_max_mm3h,
                                             precip_max_mm6h,
                                             return_period,
                                             sri,
                                             duration_level,
                                             precip_of_duration_level_mm,
                                             relevant_for_drainage_systems,
                                             dwd_level,
                                             dwd_warning,
                                             sep = ",")
    ]
  # ............................................................................

  # ............................................................................
  # def plot: return_period
  if(type == 'return_period') {
    #plot_out <-
      plot_x |>
      echarts4r::e_charts(event_start) |>
      echarts4r::e_x_axis(axisLabel = list(fontSize = 16)) |>
      echarts4r::e_y_axis(axisLabel = list(fontSize = 16)) |>
      echarts4r::e_text_style(fontSize = 20) |>
      echarts4r::e_effect_scatter(return_period,
                                  precip_max_mm3h,
                                  bind = event_id_duration_levels
      ) |>
      echarts4r::e_datazoom(x_index = 0, type = 'slider') |>
      echarts4r::e_datazoom(y_index = 0, type = 'slider') |>
      #echarts4r::e_x_axis(name = 'time') |>
      echarts4r::e_y_axis(name = 'return period [a]') |>
      echarts4r::e_legend(top = 5) |>
      echarts4r::e_grid(left = 100) |>
      echarts4r::e_tooltip(
        formatter = htmlwidgets::JS("
        function(params){
        var vals = params.name.split(',')
        return('<strong>event_id: ' + vals[0] + '</strong>' +
              '<br />event start: ' + vals[1] + '' +
              '<br />event end: ' + vals[2] + '' +
              '<br />event duration: ' + vals[3] + ' min' +
              '<br />sum of precipitation: ' + vals[4] + ' mm' +
              '<br />max sum of precipitation in 1h: ' + vals[5] + ' mm/h' +
              '<br />max sum of precipitation in 3h: ' + vals[6] + ' mm/3h' +
              '<br />max sum of precipitation in 6h: ' + vals[7] + ' mm/6h' +
              '<br />return period: ' + vals[8] + ' a' +
              '<br />sri: ' + vals[9] + '' +
              '<br />duration level: ' + vals[10] + ' min' +
              '<br />precipitation in duration level: ' + vals[11] + ' mm' +
              '<br />relevant for drainage systems: ' + vals[12] + '' +
              '<br />dwd level: ' + vals[13] + '' +
              '<br />dwd_warning: ' + vals[14] + ''
        )}  "))
  }
  # ............................................................................

  # ............................................................................
  # def plot: dwd_warning
  if(type == 'dwd_warning') {
    #plot_out <-
      plot_x |>
      echarts4r::e_charts(event_start) |>
      echarts4r::e_x_axis(axisLabel = list(fontSize = 16)) |>
      echarts4r::e_y_axis(axisLabel = list(fontSize = 16)) |>
      echarts4r::e_text_style(fontSize = 20) |>
      echarts4r::e_effect_scatter(dwd_level,
                                  return_period,
                                  bind = event_id_duration_levels
      ) |>
      echarts4r::e_datazoom(x_index = 0, type = 'slider') |>
      echarts4r::e_datazoom(y_index = 0, type = 'slider') |>
      #echarts4r::e_x_axis(name = 'time') |>
      echarts4r::e_y_axis(name = 'dwd warning level') |>
      echarts4r::e_legend(top = 5) |>
      echarts4r::e_grid(left = 100) |>
      echarts4r::e_tooltip(
        formatter = htmlwidgets::JS("
        function(params){
        var vals = params.name.split(',')
        return('<strong>event_id: ' + vals[0] + '</strong>' +
              '<br />event start: ' + vals[1] + '' +
              '<br />event end: ' + vals[2] + '' +
              '<br />event duration: ' + vals[3] + ' min' +
              '<br />sum of precipitation: ' + vals[4] + ' mm' +
              '<br />max sum of precipitation in 1h: ' + vals[5] + ' mm/h' +
              '<br />max sum of precipitation in 3h: ' + vals[6] + ' mm/3h' +
              '<br />max sum of precipitation in 6h: ' + vals[7] + ' mm/6h' +
              '<br />return period: ' + vals[8] + ' a' +
              '<br />sri: ' + vals[9] + '' +
              '<br />duration level: ' + vals[10] + ' min' +
              '<br />precipitation in duration level: ' + vals[11] + ' mm' +
              '<br />relevant for drainage systems: ' + vals[12] + '' +
              '<br />dwd level: ' + vals[13] + '' +
              '<br />dwd_warning: ' + vals[14] + ''
        )}  "))
  }
  # ............................................................................

  # ............................................................................
  # def plot: duration_return_period
  if(type == 'duration_return_period') {
    #plot_out <-
    plot_x[, let(
      max_duration_level = as.numeric(sub("\\|.*", "", duration_level)),
      max_precip_of_duration_level_mm = as.numeric(sub("\\|.*", "", precip_of_duration_level_mm))
    )] |>
      echarts4r::e_charts(max_duration_level) |>
      echarts4r::e_x_axis(axisLabel = list(fontSize = 16)) |>
      echarts4r::e_y_axis(axisLabel = list(fontSize = 16)) |>
      echarts4r::e_text_style(fontSize = 20) |>
      echarts4r::e_effect_scatter(max_precip_of_duration_level_mm,
                                  return_period,
                                  bind = event_id_duration_levels
      ) |>
      echarts4r::e_datazoom(x_index = 0, type = 'slider') |>
      echarts4r::e_datazoom(y_index = 0, type = 'slider') |>
      echarts4r::e_x_axis(name = 'duration') |>
      echarts4r::e_y_axis(name = 'precipitation in duration-level') |>
      echarts4r::e_legend(top = 5) |>
      echarts4r::e_grid(left = 100) |>
      echarts4r::e_tooltip(
        formatter = htmlwidgets::JS("
        function(params){
        var vals = params.name.split(',')
        return('<strong>event_id: ' + vals[0] + '</strong>' +
              '<br />event start: ' + vals[1] + '' +
              '<br />event end: ' + vals[2] + '' +
              '<br />event duration: ' + vals[3] + ' min' +
              '<br />sum of precipitation: ' + vals[4] + ' mm' +
              '<br />max sum of precipitation in 1h: ' + vals[5] + ' mm/h' +
              '<br />max sum of precipitation in 3h: ' + vals[6] + ' mm/3h' +
              '<br />max sum of precipitation in 6h: ' + vals[7] + ' mm/6h' +
              '<br />return period: ' + vals[8] + ' a' +
              '<br />sri: ' + vals[9] + '' +
              '<br />duration level: ' + vals[10] + ' min' +
              '<br />precipitation in duration level: ' + vals[11] + ' mm' +
              '<br />relevant for drainage systems: ' + vals[12] + '' +
              '<br />dwd level: ' + vals[13] + '' +
              '<br />dwd_warning: ' + vals[14] + ''
        )}  "))
  }
  # ............................................................................
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a plot')
  #plot_out
  # ____________________________________________________________________________
}
