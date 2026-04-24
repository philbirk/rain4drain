#' Calculates statistics for rainfall-events
#'
#' @description
#' Function returns a data.table with statistics for each rainfall-event.
#' - event_start
#' - event_end
#' - event_time_step
#' - event_sep_time,
#' - event_duration
#' - precip_sum_mm
#' - precip_max_mmh
#' - return_period
#' - duration_level
#' - precip_of_duration_level_mm
#' - relevant_for_drainage_systems
#'
#' @import data.table
#' @import lubridate
#'
#' @param x rain4drain.data.table from function 'rain4drain::to_semi()'
#' @param duration_levels durations in minutes
#' @param kostra_bwb_type selection for reference-table rain4drain::kostra_bwb
#'
#' @return Returns a data.table with statistics for each rainfall-event
#' @export
#'
#' @examples
#' \dontrun{
#' x <- to_semi_ts(read_pi(station = '0101',
#'                         start_time = '2000-01-01 00:00:00',,
#'                         end_time = '2025-01-01 00:00:00',
#'                         time_step = 5,
#'                         time_zone = 'CET')
#'                  )
#' dt_stats <- to_stats(x, kostra_bwb_type = 'BWB')
#' dt_stats <- to_stats(x, kostra_bwb_type = 'MAX')
#' dt_stats <- to_stats(x, kostra_bwb_type = 'KOSTRA')
#' }
to_stats <- function(x,
                     duration_levels = c(5, 10, 15, 20, 30, 45, 60, 90, 120,
                                         180, 240, 360, 540, 720, 1080, 1440,
                                         2880, 4320, 7200, 10080),
                     kostra_bwb_type = 'MAX'
) {
  # ckecks ---------------------------------------------------------------------
  stopifnot(data.table::is.data.table(x))
  if(!'event_id' %chin% colnames(x)) {
    writeLines('Convert to semi_ts')
    stop()
  }
  # ____________________________________________________________________________
  # debug ----------------------------------------------------------------------
  debug <- F
  if (debug == T) {
    x <- to_semi_ts(pi_data, event_sep_time = 24*60)
  }
  # ____________________________________________________________________________
  # fun_body -------------------------------------------------------------------
  # ............................................................................
  # get time_step
  time_step <- as.numeric(difftime(x$timestamp[2],
                                   x$timestamp[1],
                                   units = 'mins'))

  # get event_sep_time
  event_sep_time <-
    difftime(max(x[event_id == 1 & flag == 'trail']$timestamp) +
               lubridate::minutes(time_step),
             min(x[event_id == 1 & flag == 'trail']$timestamp)
             , units = 'mins')

  # duration levels
  duration_levels <- duration_levels[duration_levels <= event_sep_time]
  # ............................................................................

  # ............................................................................
  # calc rolling-window-sum by event for return period
  x_roll <- x[, lapply(duration_levels,
                       function(d) data.table::frollsum(precip_mm,
                                                        n = d/time_step,
                                                        align = 'left',
                                                        fill = 0)
  ),
  by = .(station, event_id)
  ]

  data.table::setnames(x_roll, c('station', 'event_id',
                                 paste0('d_', duration_levels)))
  # max per window
  x_roll <- x_roll[,
                   lapply(.SD, max, na.rm = TRUE),
                   by = .(station, event_id),
                   .SDcols = patterns('^d_')
  ]

  # long-format for join with refenerce-table
  x_roll_long <- data.table::melt(
    x_roll,
    id.vars = c('station', 'event_id'),
    variable.name = 'duration_level',
    value.name = 'precip_mm'
  )
  x_roll_long <-
    x_roll_long[,
                duration_level := as.numeric(substring(duration_level, 3))
              ]

  # select refernce-table and convert to long-format
  # reference-table needed for join with data-window-sums
  ref <-
    data.table::as.data.table(rain4drain::kostra_bwb)[type == kostra_bwb_type]
  ref_sri <- data.table::as.data.table(rain4drain::sri)
  ref_dwd <- data.table::as.data.table(rain4drain::dwd_warning_level)

  ref_long <- data.table::melt(
    ref,
    id.vars = 'duration_level',
    variable.name = 'T_level',
    measure.vars = grep('T_*', colnames(ref), value = T),
    value.name = 'precip_mm'
  )
  ref_long <-
    ref_long[, T_level := as.numeric(substring(T_level, 3))]

  # Join refence-and-data-table to get return-period
  data.table::setkey(x_roll_long, duration_level)
  data.table::setkey(ref_long, duration_level)
  ref_x_comp <- x_roll_long[ref_long, allow.cartesian = TRUE]

  ref_x_comp <- ref_x_comp[precip_mm >= i.precip_mm,
                           return_period := T_level
  ]

  # extract max return period for each event
  # with the max duration as info
  dt_return_period <-   ref_x_comp[,
                                   lapply(.SD, max, na.rm = TRUE),
                                   by = .(station, event_id, duration_level),
                                   .SDcols = c('return_period', 'precip_mm')
  ][is.na(return_period),
    let(
      return_period = 0,
      duration_level = 0
    )
  ][,
    relevant_for_drainage_systems := data.table::fifelse(
      data.table::between(duration_level, 15, 60*24),
      TRUE,
      FALSE)
  ]

  # order of columns
  dt_return_period <- dt_return_period[, .(
    station, event_id, precip_mm,
    duration_level, return_period, relevant_for_drainage_systems
  )]

  # sort for better readablility
  dt_return_period <-
    dt_return_period[order(station, event_id, -return_period, -duration_level)]
  # ............................................................................

  dt_return_period <-
    dt_return_period[
      dt_return_period[,
                       .I[return_period == max(return_period)],
                       by = .(station, event_id)]$V1
    ][, .(
      return_period = max(return_period),
      duration_level = paste0(unique(duration_level), collapse = '|'),
      precip_of_duration_level_mm = paste0(unique(precip_mm), collapse = '|'),
      relevant_for_drainage_systems = paste0(
        sort(unique(relevant_for_drainage_systems), decreasing = T)
        , collapse = '|')
    ),
    by = .(station, event_id)
    ][,
      relevant_for_drainage_systems :=
        data.table::fifelse(
          relevant_for_drainage_systems %chin% c('TRUE', 'TRUE|FALSE'),
          TRUE,
          FALSE)
    ]
  # ............................................................................

  # ............................................................................
  # def data.table dt_stats
  data.table::setkey(x, station, event_id)
  data.table::setkey(dt_return_period, station, event_id)
  dt_stats <-
    x[!flag %chin% c('lead', 'trail'),
      .(
        event_start = min(timestamp),
        event_end = max(timestamp),
        event_time_step = time_step,
        event_sep_time = event_sep_time,
        event_duration = as.numeric(round(lubridate::as.duration(
          max(timestamp) + time_step*60 - min(timestamp))), 'minutes'),
        precip_sum_mm = round(sum(precip_mm), 1)
      ),
      by = .(station, event_id)
    ][!is.na(event_id)]

  # stat: precip_max_mmh
  dt_stats <- x_roll_long[
    duration_level == 1 * 60, .(station, event_id, precip_max_mmh = precip_mm)
    ][
      dt_stats, on = .(station, event_id)
    ]
  # stat: precip_max_mm3h
  dt_stats <- x_roll_long[
    duration_level == 3 * 60, .(station, event_id, precip_max_mm3h = precip_mm)
  ][
    dt_stats, on = .(station, event_id)
  ]
  # stat: precip_max_mm6h
  dt_stats <- x_roll_long[
    duration_level == 6 * 60, .(station, event_id, precip_max_mm6h = precip_mm)
  ][
    dt_stats, on = .(station, event_id)
  ]

  # stat: dwd_level / dwd_warning
  dwd_60 <- x_roll_long[
    duration_level == 60, .(station, event_id, precip_mm)
  ][, let(
    dwd_level_60 = data.table::fcase(
      precip_mm >= 15 & precip_mm < 25, 2,
      precip_mm >= 25 & precip_mm < 40, 3,
      precip_mm >= 40 & precip_mm <= 9999, 4,
      default = 0
    )
  )
  ][, .(station, event_id, dwd_level_60)]

  dwd_360 <- x_roll_long[
    duration_level == 360, .(station, event_id, precip_mm)
  ][, let(
    dwd_level_360 = data.table::fcase(
      precip_mm >= 20 & precip_mm < 35, 2,
      precip_mm >= 35 & precip_mm < 60, 3,
      precip_mm >= 60 & precip_mm <= 9999, 4,
      default = 0
    )
  )
  ][, .(station, event_id, dwd_level_360)]

  dwd_warning <-
    dwd_60[
      dwd_360, on = .(station, event_id)
    ][,
      dwd_level := data.table::fifelse(dwd_level_360 > dwd_level_60,
                                       dwd_level_360,
                                       dwd_level_60)
    ][,
      dwd_warning := data.table::fcase(
        dwd_level == 0, 'no-warning',
        dwd_level == 2, 'heavy rain',
        dwd_level == 3, 'intense heavy rain',
        dwd_level == 4, 'extrem intense heavy rain'
      )
    ]


  dt_stats <- dwd_warning[dt_stats, on = .(station, event_id)]
  dt_stats <- dt_return_period[dt_stats, on = .(station, event_id)]
  dt_stats <- ref_sri[dt_stats, on = .(return_period)]
  dt_stats <- dwd_warning[dt_stats, on = .(station, event_id)]

  data.table::setkey(dt_stats, station, event_id)
  dt_stats <- dt_stats[, .(
    station, event_id,
    event_start, event_end, event_time_step, event_sep_time, event_duration,
    precip_sum_mm, precip_max_mmh, precip_max_mm3h, precip_max_mm6h,
    return_period, sri, duration_level, precip_of_duration_level_mm,
    relevant_for_drainage_systems,
    dwd_level, dwd_warning
  )][is.na(sri), sri := 0]
  # ............................................................................
  # ____________________________________________________________________________
  # return ---------------------------------------------------------------------
  writeLines('returned a data.table')
  dt_stats
  # ____________________________________________________________________________
}
