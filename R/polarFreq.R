#' Plot wind speed and direction frequencies and other statistics
#'
#' `polarFreq()` divides wind speed and direction into "bins" and colours each
#' bin by how often it occurs or, with a `pollutant`, by a statistic of its
#' concentrations.
#'
#' By default, `polarFreq()` shows how often each wind speed and direction
#' occurs. In this respect it is similar to [windRose()], but with wind
#' direction intervals set by `wd.nint` (10 degrees by default) and wind speed
#' intervals set by `ws.int`.
#'
#' With a `pollutant`, each bin can instead show a statistic of its
#' concentrations (see `statistic`). Plotting mean concentrations is useful for
#' source identification, and is like [polarPlot()] without smoothing, which
#' may be preferable for some data. `statistic = "weighted.mean"` is useful for
#' understanding the relative importance of different sources. For example,
#' high mean concentrations may be seen at high wind speeds, but if those wind
#' speeds are rare, their contribution to overall concentrations may be very
#' low.
#'
#' @inheritParams shared_openair_params
#' @inheritParams polarPlot
#'
#' @param mydata A data frame minimally containing a wind speed and a wind
#'   direction. A `date` column is also needed if `type` is a date-based type,
#'   e.g., `"year"`.
#'
#' @param pollutant The name of a column to summarise in each bin, e.g.,
#'   `pollutant = "nox"`. Needed for any `statistic` other than `"frequency"`.
#'
#' @param statistic The statistic to calculate for each wind speed/direction
#'   bin. One of:
#'
#'   - `"frequency"` (the default): the number of measurements in each bin.
#'
#'   - `"mean"`, `"median"`, `"max"` (maximum) or `"stdev"` (standard
#'   deviation; `"sd"` also works): the statistic of `pollutant` in each bin.
#'
#'   - `"percentile"`: a percentile of `pollutant` in each bin; see
#'   `percentile`.
#'
#'   - `"weighted.mean"`: each bin's contribution to the total concentration of
#'   `pollutant`, as a percentage. This is its mean concentration weighted by
#'   how often it occurs.
#'
#'   If a `pollutant` is given with `statistic = "frequency"`, `"mean"` is used
#'   with a warning.
#'
#' @param percentile The percentile level (0 to 100) used when `statistic =
#'   "percentile"`. If not given, `50` is used with a warning. Bins with few
#'   measurements won't give reliable high or low percentiles, so consider also
#'   setting `min.bin`.
#'
#' @param ws.int The wind speed interval of each bin. In some cases, e.g., a low
#'   met mast, an interval of 0.5 may be more appropriate.
#'
#' @param wd.nint The number of wind direction intervals. The default, `36`,
#'   gives intervals of 10 degrees.
#'
#' @param grid.line The spacing of the wind speed grid lines.
#'
#' @param ws.upper The upper wind speed to show. This is useful for ensuring a
#'   consistent scale between different plots. For example, to always show wind
#'   speeds between 0 and 10, set `ws.upper = 10`. If `NULL` (the default), all
#'   the data are shown.
#'
#' @param border.col The colour of the boundary of each wind speed/direction
#'   bin. The default is transparent. Another useful choice sometimes is
#'   `"white"`.
#'
#' @export
#' @return an [openair][openair-package] object
#' @author David Carslaw
#' @family polar directional analysis functions
#' @examples
#' # basic wind frequency plot
#' polarFreq(mydata)
#'
#' # wind frequencies by year
#' polarFreq(mydata, type = "year")
#'
#' # mean SO2 by year, showing only bins with at least 2 points
#' polarFreq(
#'   mydata,
#'   pollutant = "so2",
#'   type = "year",
#'   statistic = "mean",
#'   min.bin = 2
#' )
#'
#' # contribution of each bin to the total SO2 by year
#' polarFreq(
#'   mydata,
#'   pollutant = "so2",
#'   type = "year",
#'   statistic = "weighted.mean",
#'   min.bin = 2
#' )
#'
#' # user-defined breaks, useful for highlighting bins with a certain number of
#' # measurements
#' polarFreq(mydata, breaks = c(0, 10, 50, 100, 250, 500, 700))
#'
#' # contribution by wind direction only (one wide wind speed interval), with
#' # a larger `offset`
#' polarFreq(
#'   mydata,
#'   pollutant = "pm25",
#'   statistic = "weighted.mean",
#'   offset = 50,
#'   ws.int = 25,
#'   trans = FALSE
#' )
polarFreq <- function(
  mydata,
  pollutant = NULL,
  ws = "ws",
  wd = "wd",
  statistic = "frequency",
  ws.int = 1,
  wd.nint = 36,
  grid.line = 5,
  limits = NULL,
  breaks = NULL,
  trans = "sqrt",
  cols = "default",
  theme = "default",
  type = NULL,
  min.bin = 1,
  percentile = NULL,
  ws.upper = NULL,
  angle.scale = 45,
  compass.points = 4,
  offset = 10,
  border.col = "transparent",
  key.title = paste(statistic, pollutant, sep = " "),
  key.columns = NULL,
  key.rows = NULL,
  key.position = "right",
  auto.text = TRUE,
  plot = TRUE,
  key = NULL,
  ...
) {
  check_data_frame(mydata)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # NA is deprecated in favour of NULL
  ws.upper <- na_to_null(ws.upper)

  check_flags(auto.text, plot)
  check_string(ws)
  check_string(wd)
  check_string(pollutant, null = TRUE)
  check_number(ws.int, above = 0)
  check_number(min.bin, min = 0)
  check_number(ws.upper, above = 0, null = TRUE)
  check_number(percentile, min = 0, max = 100, null = TRUE)

  # check key.position
  key.position <- check_key_position(key.position, key)

  # default colour based on theme
  if (missing(cols)) {
    cols <- get_theme_cols(cols, theme, "seq")
  }

  # extract necessary data
  vars <- c(wd, ws)
  if (any(type %in% date_types)) {
    vars <- c(vars, "date")
  }

  # intervals in wind direction
  wd.int <- 360 / round(wd.nint)

  check_type(type, max = 2)

  # "sd" is accepted too, as in other functions (e.g., `timeAverage()`)
  if (identical(statistic, "sd")) {
    statistic <- "stdev"
  }
  statistic <- rlang::arg_match(
    statistic,
    c(
      "frequency",
      "mean",
      "median",
      "max",
      "stdev",
      "weighted.mean",
      "percentile"
    )
  )

  if (statistic == "percentile" && is.null(percentile)) {
    cli::cli_warn("{.arg percentile} value missing, using 50.")
    percentile <- 50
  }

  # extra.args setup
  extra.args <- capture_dots(...)

  # deal with breaks
  break_opts <- resolve_break_opts(breaks, extra.args)

  if (!is.null(pollutant)) {
    vars <- c(vars, pollutant)
  }

  # data checks
  mydata <- check_prep(
    mydata,
    vars,
    type,
    ws = ws,
    wd = wd,
    require_data = TRUE
  ) |>
    check_data_numeric(vars = c(wd, ws, pollutant))

  mydata <- stats::na.omit(mydata)

  mydata <- cutData(mydata, type, ...)

  # if pollutant chosen but no statistic - use mean, issue warning
  if (statistic == "frequency" && !is.null(pollutant)) {
    cli::cli_warn(c(
      "x" = "{.code statistic = \"frequency\"} is incompatible with a defined {.arg pollutant}.",
      "i" = "Setting {.arg statistic} to {.val mean}."
    ))
    statistic <- "mean"
  }

  # if statistic chosen but no pollutant stop
  if (statistic != "frequency" && is.null(pollutant)) {
    cli::cli_abort(c(
      "x" = "No {.arg pollutant} chosen.",
      "i" = "Please choose a {.arg pollutant}, e.g., {.code pollutant = \"nox\"}."
    ))
  }

  if (missing(key.title) && statistic == "percentile") {
    key.title <- paste(ordinal(percentile), "percentile", pollutant)
  }

  # replace weighted.mean with a nicer label
  key.title <- check_key_header(key.title, extra.args)
  key.title <- gsub("weighted.mean", "contribution (%)", key.title)

  stat_fn <- switch(
    statistic,
    frequency = length,
    mean = mean,
    median = stats::median,
    max = max,
    stdev = stats::sd,
    percentile = \(x) {
      stats::quantile(x, probs = percentile / 100, names = FALSE)
    },
    # made a percentage of the total below
    weighted.mean = sum
  )

  # bin directions to the nearest `wd.int`, and speeds by the upper edge of
  # their `ws.int` interval, e.g., `ws = 1` for (0, 1] (calms go in the first)
  results.grid <- mydata |>
    dplyr::mutate(
      wd_bin = (wd.int * ceiling(.data[[wd]] / wd.int - 0.5)) %% 360,
      ws_bin = ws.int * pmax(ceiling(.data[[ws]] / ws.int), 1)
    ) |>
    dplyr::summarise(
      weights = stat_fn(.data[[pollutant %||% ws]]),
      n = dplyr::n(),
      .by = dplyr::all_of(c(type, "wd_bin", "ws_bin"))
    )

  if (statistic == "weighted.mean") {
    results.grid <- dplyr::mutate(
      results.grid,
      weights = 100 * .data$weights / sum(.data$weights),
      .by = dplyr::all_of(type)
    )
  }

  # drop sparse bins (and `stdev` of a single value, which is `NA`)
  results.grid <- results.grid |>
    dplyr::filter(.data$n >= min.bin, !is.na(.data$weights)) |>
    dplyr::arrange(dplyr::pick(dplyr::all_of(c(type, "wd_bin", "ws_bin")))) |>
    dplyr::select(dplyr::all_of(type), ws = "ws_bin", wd = "wd_bin", "weights")

  # handle breaks
  categorical <- !is.null(break_opts$breaks)
  results.grid$weights <- cut_plot_breaks(
    results.grid$weights,
    break_opts
  )

  # set the upper wind speed
  if (is.null(ws.upper)) {
    max.ws <- max(results.grid$ws, na.rm = TRUE)
  } else {
    max.ws <- ws.upper
  }

  thePlot <-
    ggplot2::ggplot(
      results.grid,
      ggplot2::aes(x = .data$wd, y = .data$ws)
    ) +
    # each bin is labelled by its upper wind speed, e.g., `ws = 1` for (0, 1], so
    # the tile is centred half an interval below it
    ggplot2::geom_tile(
      ggplot2::aes(y = .data$ws - ws.int / 2, fill = .data[["weights"]]),
      height = ws.int,
      colour = border.col,
      show.legend = TRUE
    ) +
    ggplot2::ggproto(
      NULL,
      ggplot2::coord_radial(
        clip = "on",
        r.axis.inside = angle.scale,
        rlim = c(NA, max.ws),
        inner.radius = offset / 100
      ),
      inner_radius = c(offset / 100, 1) * 0.475
    ) +
    scale_x_compass(points = compass.points) +
    ggplot2::scale_y_continuous(
      oob = scales::oob_keep,
      breaks = seq(0, max.ws, by = grid.line),
      expand = ggplot2::expansion(c(0, 0.1))
    ) +
    theme_openair(
      theme = theme,
      coord = "radial",
      key.position = key.position,
      extra.args = extra.args,
      panel.ontop = TRUE
    ) +
    labs_openair(
      extra.args,
      auto.text,
      fill = key.title
    ) +
    get_facet(
      type,
      extra.args,
      auto.text = auto.text
    )

  thePlot <- thePlot +
    scale_fill_openair(
      categorical,
      cols = cols,
      key.position = key.position,
      levels = levels(results.grid$weights),
      key.columns = key.columns,
      key.rows = key.rows,
      limits = limits,
      breaks = scales::breaks_pretty(6),
      transform = get_scale_transform(
        trans,
        default = scales::transform_sqrt()
      )
    )

  # make key full width/height
  thePlot <- thePlot + theme_legend_key(key.position)

  # add compass points
  thePlot <- thePlot +
    annotate_compass_points(
      points = compass.points,
      extra.args = extra.args,
      theme = theme
    )

  new_openair(
    plot = thePlot,
    data = results.grid,
    draw = plot
  )
}
