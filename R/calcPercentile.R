#' Calculate percentiles of a time series
#'
#' Calculates one or more percentiles of a variable over periods of time, such
#' as months or years, using [timeAverage()]. Each percentile is returned in its
#' own column, so several can easily be plotted together, e.g., with
#' [timePlot()].
#'
#' @inheritParams timeAverage
#' @param pollutant The name of one numeric column to summarise, e.g., `"o3"`.
#'   Wind direction (`"wd"`) can't be used, as percentiles have no meaning for a
#'   circular variable.
#' @param percentile One or more percentiles to calculate, between 0 and 100,
#'   e.g., `50` for the median or `c(5, 50, 95)`.
#' @param prefix The text put before each percentile to name its column. The
#'   default, `"percentile."`, names the column for the 95th percentile
#'   `percentile.95`.
#' @export
#'
#' @return A tibble with a `date` column, any `type` columns, and a column for
#'   each `percentile`.
#' @author David Carslaw
#' @seealso [timePlot()], [timeAverage()]
#' @examples
#' # 95th percentile of monthly o3 concentrations
#' percentiles <- calcPercentile(
#'   mydata,
#'   pollutant = "o3",
#'   avg.time = "month",
#'   percentile = 95
#' )
#' head(percentiles)
#'
#' # 5th, 50th and 95th percentiles, plotted together
#' percentiles <- calcPercentile(
#'   mydata,
#'   pollutant = "o3",
#'   avg.time = "month",
#'   percentile = c(5, 50, 95)
#' )
#' timePlot(
#'   percentiles,
#'   pollutant = c("percentile.5", "percentile.50", "percentile.95"),
#'   group = TRUE
#' )
calcPercentile <- function(
  mydata,
  pollutant = "o3",
  avg.time = "month",
  percentile = 50,
  type = NULL,
  data.thresh = 0,
  start.date = NULL,
  end.date = NULL,
  prefix = "percentile."
) {
  check_data_frame(mydata)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # NA is deprecated in favour of NULL
  start.date <- na_to_null(start.date)
  end.date <- na_to_null(end.date)

  check_string(pollutant)
  # `timeAverage()` gives `NA` percentiles for wind direction
  if (pollutant == "wd") {
    cli::cli_abort(
      c(
        "x" = "Can't calculate percentiles of wind direction ({.val wd}).",
        "i" = "Wind direction is circular, so it has no meaningful percentiles."
      )
    )
  }
  check_percentage(percentile)
  percentile <- unique(percentile)

  mydata <- check_data_numeric(mydata, vars = pollutant)

  # keep only what's needed, so other columns aren't averaged (`type` columns
  # are kept in case `cutData()` needs them, e.g., `type = "ws"`)
  mydata <- dplyr::select(mydata, dplyr::any_of(c("date", pollutant, type)))

  # one data frame per percentile, with the pollutant renamed (e.g.,
  # `percentile.95`), then joined together
  by <- c("date", type)
  purrr::map(percentile, \(p) {
    timeAverage(
      mydata,
      avg.time,
      statistic = "percentile",
      percentile = p,
      type = type,
      data.thresh = data.thresh,
      start.date = start.date,
      end.date = end.date,
      progress = FALSE
    ) |>
      dplyr::select(
        dplyr::all_of(by),
        !!paste0(prefix, p) := dplyr::all_of(pollutant)
      )
  }) |>
    purrr::reduce(dplyr::full_join, by = by)
}
