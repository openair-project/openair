#' Flexible scatter plots
#'
#' Scatter plots with conditioning and three main approaches: conventional
#' scatterPlot, hexagonal binning and kernel density estimates. The former also
#' has options for fitting smooth fits and linear models with uncertainties
#' shown.
#'
#' [scatterPlot()] is the basic function for plotting scatter plots in flexible
#' ways in `openair`. It is flexible enough to consider lots of conditioning
#' variables and takes care of fitting smooth or linear relationships to the
#' data.
#'
#' There are four main ways of plotting the relationship between two variables,
#' which are set using the `method` option. The default `"scatter"` will plot a
#' conventional scatterPlot. In cases where there are lots of data and
#' over-plotting becomes a problem, then `method = "hexbin"` or `method =
#' "density"` can be useful. The former requires the `hexbin` package to be
#' installed.
#'
#' There is also a `method = "level"` which will bin the `x` and `y` data
#' according to the intervals set for `x.inc` and `y.inc` and colour the bins
#' according to levels of a third variable, `z`. Sometimes however, a far better
#' understanding of the relationship between three variables (`x`, `y` and `z`)
#' is gained by fitting a smooth surface through the data. See examples below.
#'
#' A smooth fit is shown if `smooth = TRUE` which can help show the overall form
#' of the data e.g. whether the relationship appears to be linear or not. Also,
#' a linear fit can be shown using `linear = TRUE` as an option.
#'
#' The user has fine control over the choice of colours and symbol type used.
#'
#' Another way of reducing the number of points used in the plots which can
#' sometimes be useful is to aggregate the data. For example, hourly data can be
#' aggregated to daily data. See [timePlot()] for examples here.
#'
#' @inheritParams shared_openair_params
#' @inheritParams timeAverage
#'
#' @param mydata A data frame containing at least two numeric variables to plot.
#'
#' @param x Name of the x-variable to plot. Note that x can be a date field or a
#'   factor. For example, `x` can be one of the `openair` built in types such as
#'   `"year"` or `"season"`.
#'
#' @param y Name of the numeric y-variable to plot.
#'
#' @param z Name of the numeric z-variable to plot for `method = "scatter"` or
#'   `method = "level"`. Note that for `method = "scatter"` points will be
#'   coloured according to a continuous colour scale, whereas for `method =
#'   "level"` the surface is coloured. Use `breaks` to bin this colour scale
#'   (and those of `method = "hexbin"` and `"density"`) into categories, e.g.,
#'   air quality bands. `breaks` aren't used when colouring by `group`.
#'
#' @param method Methods include `"scatter"` (conventional scatter plot),
#'   `"hexbin"` (hexagonal binning using the `hexbin` package).
#'   `"level"` for a binned or smooth surface plot and `"density"` (2D
#'   kernel density estimates).
#'
#' @param group The grouping variable to use, if any. Setting this to a variable
#'   in the data frame has the effect of plotting several series in the same
#'   panel using different symbols/colours etc. If set to a variable that is a
#'   character or factor, those categories or factor levels will be used
#'   directly. If set to a numeric variable, it will split that variable in to
#'   quantiles. If `NULL` (the default), the data are not grouped.
#'
#' @param smooth A smooth line is fitted to the data if `TRUE`; optionally with
#'   95 percent confidence intervals shown. For `method = "level"` a smooth
#'   surface will be fitted to binned data.
#'
#' @param spline A smooth spline is fitted to the data if `TRUE`. This is
#'   particularly useful when there are fewer data points or when a connection
#'   line between a sequence of points is required.
#'
#' @param linear A linear model is fitted to the data if `TRUE`; optionally with
#'   95 percent confidence intervals shown. The equation of the line and R2
#'   value is also shown. The fitted coefficients are returned in the `fit`
#'   component of the output.
#'
#' @param ci Should the confidence intervals for the smooth/linear fit be shown?
#'
#' @param mod.line If `TRUE` three lines are added to the scatter plot to help
#'   inform model evaluation. The 1:1 line is solid and the 1:0.5 and 1:2 lines
#'   are dashed. Together these lines help show how close a group of points are
#'   to a 1:1 relationship and also show the points that are within a factor of
#'   two (FAC2).
#'
#' @param plot.type Type of plot: `"p"` (points, default), `"l"`
#'   (lines) or `"b"` (both points and lines).
#'
#' @param log.x,log.y Should the x-axis/y-axis appear on a log scale? The
#'   default is `FALSE`. If `TRUE` a well-formatted log10 scale is used. This
#'   can be useful for checking linearity once logged.
#'
#' @param x.inc,y.inc The x/y-interval to be used for binning data when `method
#'   = "level"`.
#'
#' @param k Smoothing parameter supplied to `gam` for fitting a smooth surface
#'   when `method = "level"`.
#'
#' @param dist When plotting smooth surfaces (`method = "level"` and `smooth =
#'   TRUE`), `dist` controls how far from the original data the predictions
#'   should be made. See `exclude.too.far` from the `mgcv` package. Data are
#'   first transformed to a unit square. Values should be between 0 and 1.
#'
#' @param ... Additional options are passed on to [cutData()] for `type` handling.
#'   Some additional arguments are also available, varying somewhat in different
#'   plotting functions:
#'
#'   - `title`, `subtitle`, `caption`, `xlab` and `ylab` control the plot
#'   title, subtitle, caption, x-axis label and y-axis label. All of these are
#'   passed through to [quickText()] if `auto.text = TRUE`.
#'
#'   - `xlim`, `ylim` and `limits` control the limits of the x-axis, y-axis and
#'   colorbar scales.
#'
#'   - `ncol` and `nrow` set the number of columns and rows in a faceted plot.
#'
#'   - `fontsize` overrides the overall font size of the plot by setting the
#'   `text` argument of [ggplot2::theme()]. It may also be applied
#'   proportionately to any `openair` annotations (e.g., N/E/S/W labels on polar
#'   coordinate plots).
#'
#'   - Various graphical parameters are also supported: `linewidth`,
#'   `linetype`,` shape`, `size`, `border`, and `alpha`. Not all parameters
#'   apply to all plots. These can take a single value, or a vector of multiple
#'   values - e.g., `shape = c(1, 2)` - which will be recycled to the length of
#'   values needed.
#'
#'   - For `method = "hexbin"`, `bins` controls the number of bins.
#'
#'   - `date.breaks` and `date.format` control the breaks and format of date
#'   and date-time x-axes. See [timePlot()] for details.
#'
#' @export
#' @return an [openair][openair-package] object. When `linear = TRUE` and
#'   `method` is `"scatter"` or `"hexbin"`, the object also contains `fit`, a
#'   data frame of linear model coefficients with one row per panel (and
#'   `group`, if used). It has columns for any `type` and `group` variables,
#'   followed by `intercept`, `intercept.se`, `slope`, `slope.se`, `r.squared`
#'   and `n` (the number of observations used in the fit). For `output <-
#'   scatterPlot(mydata, linear = TRUE)` this can be extracted using
#'   `output$fit`.
#' @author David Carslaw
#' @seealso [timePlot()] and [timeAverage()] for details on selecting averaging
#'   times and other statistics in a flexible way
#' @examples
#' # load openair data if not loaded already
#' dat2004 <- selectByDate(mydata, year = 2004)
#'
#' # basic use, single pollutant
#'
#' scatterPlot(dat2004, x = "nox", y = "no2")
#' \dontrun{
#' # scatterPlot by year
#' scatterPlot(mydata, x = "nox", y = "no2", type = "year")
#' }
#'
#' # scatterPlot by day of the week, removing key at bottom
#' scatterPlot(dat2004,
#'   x = "nox", y = "no2", type = "weekday", key =
#'     FALSE
#' )
#'
#' # example of the use of continuous where colour is used to show
#' # different levels of a third (numeric) variable
#' # plot daily averages and choose a filled plot symbol (shape = 16)
#' # select only 2004
#' \dontrun{
#'
#' scatterPlot(dat2004, x = "nox", y = "no2", z = "co", avg.time = "day", shape = 16)
#'
#' # show linear fit, by year
#' scatterPlot(mydata,
#'   x = "nox", y = "no2", type = "year", smooth =
#'     FALSE, linear = TRUE
#' )
#'
#' # do the same, but for daily means...
#' scatterPlot(mydata,
#'   x = "nox", y = "no2", type = "year", smooth =
#'     FALSE, linear = TRUE, avg.time = "day"
#' )
#'
#' # log scales
#' scatterPlot(mydata,
#'   x = "nox", y = "no2", type = "year", smooth =
#'     FALSE, linear = TRUE, avg.time = "day", log.x = TRUE, log.y = TRUE
#' )
#'
#' # also works with the x-axis in date format (alternative to timePlot)
#' scatterPlot(mydata,
#'   x = "date", y = "no2", avg.time = "month",
#'   key = FALSE
#' )
#'
#' ## multiple types and grouping variable and continuous colour scale
#' scatterPlot(mydata, x = "nox", y = "no2", z = "o3", type = c("season", "weekend"))
#'
#' # use hexagonal binning
#' scatterPlot(mydata, x = "nox", y = "no2", method = "hexbin")
#'
#' # scatterPlot by year
#' scatterPlot(mydata,
#'   x = "nox", y = "no2", type = "year", method =
#'     "hexbin"
#' )
#'
#' ## bin data and plot it - can see how for high NO2, O3 is also high
#' scatterPlot(mydata, x = "nox", y = "no2", z = "o3", method = "level", dist = 0.02)
#'
#' ## fit surface for clearer view of relationship
#' scatterPlot(mydata,
#'   x = "nox", y = "no2", z = "o3", method = "level",
#'   x.inc = 10, y.inc = 2, smooth = TRUE
#' )
#' }
scatterPlot <- function(
  mydata,
  x = "nox",
  y = "no2",
  z = NA,
  method = "scatter",
  group = NULL,
  avg.time = "default",
  data.thresh = 0,
  statistic = "mean",
  percentile = NA,
  type = NULL,
  smooth = FALSE,
  spline = FALSE,
  linear = FALSE,
  ci = TRUE,
  mod.line = FALSE,
  cols = "hue",
  theme = "default",
  plot.type = "p",
  key.title = group,
  key.columns = NULL,
  key.rows = NULL,
  key.position = "right",
  log.x = FALSE,
  log.y = FALSE,
  x.inc = NULL,
  y.inc = NULL,
  limits = NULL,
  breaks = NULL,
  trans = FALSE,
  windflow = NULL,
  ref.x = NULL,
  ref.y = NULL,
  k = NA,
  dist = 0.02,
  auto.text = TRUE,
  plot = TRUE,
  key = NULL,
  ...
) {
  check_data_frame(mydata)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)
  # no group is NULL (NA and "default" are accepted for compatibility)
  if (length(group) == 1L && is.na(group)) {
    group <- NULL
  }
  group <- normalise_type(group)

  check_flags(
    smooth,
    spline,
    linear,
    ci,
    mod.line,
    log.x,
    log.y,
    auto.text,
    plot
  )
  check_string(x)
  check_string(y)
  # `z = NA` is no z-variable
  if (!rlang::is_na(z)) {
    check_string(z)
  }

  # check key.position
  key.position <- check_key_position(key.position, key)

  # default colour based on theme
  if (missing(cols)) {
    cols <- get_theme_cols(cols, theme, "seq")
  }

  check_type(type, max = 2)

  ## extra args
  extra.args <- capture_dots(...)

  # check if deprecated key.header / key.footer are being used
  if (uses_key_header(extra.args)) {
    key.title <- check_key_header(key.title, extra.args)
  }
  extra.args$size <- extra.args$size %||% 1
  extra.args$linewidth <- extra.args$linewidth %||% 1
  extra.args$linetype <- extra.args$linetype %||% 1
  extra.args$alpha <- extra.args$alpha %||% NA
  extra.args$border <- extra.args$border %||% NA

  ## validate
  if (is.na(z) && method == "level") {
    cli::cli_abort(
      "Need to specify {.arg z} when using {.code method = \"level\"}."
    )
  }
  if (!is.null(group) && any(group %in% type)) {
    cli::cli_abort("Can't have {.arg group} also in {.arg type}.")
  }
  rlang::arg_match(method, c("scatter", "hexbin", "level", "density"))
  rlang::arg_match(plot.type, c("p", "l", "b", "s", "S", "spline"))

  ## handle windflow
  windflow <- resolve_windflow_opts(windflow)

  ## binning of continuous colour scales (not used when colouring by `group`)
  break_opts <- resolve_break_opts(breaks, extra.args)

  ## prepare data
  mydata <- prepare_scatter_data(
    mydata = mydata,
    x = x,
    y = y,
    z = z,
    group = group,
    type = type,
    avg.time = avg.time,
    data.thresh = data.thresh,
    statistic = statistic,
    percentile = percentile,
    windflow = windflow,
    log.x = log.x,
    log.y = log.y,
    ...
  )

  ## legend title: user-supplied `key.title`, else a default for the method
  if (missing(key.title)) {
    key.title <- switch(
      method,
      scatter = if (!is.na(z)) z else group,
      hexbin = "count",
      level = z,
      density = "intensity"
    )
  }

  ## continuous colour scales (`z`, and the hexbin, level and density methods)
  ## can't use the qualitative "hue" palette
  if (identical(cols, "hue") && (method != "scatter" || !is.na(z))) {
    cols <- "default"
  }

  ## conditioning, for all methods
  mydata <- cutData(mydata, type, ...)

  ## the layers specific to each method
  built <- switch(
    method,
    scatter = scatter_scatter(
      mydata,
      x = x,
      y = y,
      z = z,
      group = group,
      type = type,
      cols = cols,
      plot.type = plot.type,
      smooth = smooth,
      spline = spline,
      linear = linear,
      ci = ci,
      windflow = windflow,
      key.position = key.position,
      key.title = key.title,
      key.columns = key.columns,
      key.rows = key.rows,
      limits = limits,
      break_opts = break_opts,
      trans = trans,
      k = k,
      auto.text = auto.text,
      extra.args = extra.args
    ),
    hexbin = scatter_hexbin(
      mydata,
      x = x,
      y = y,
      type = type,
      cols = cols,
      linear = linear,
      ci = ci,
      key.position = key.position,
      key.title = key.title,
      key.columns = key.columns,
      key.rows = key.rows,
      break_opts = break_opts,
      trans = trans,
      auto.text = auto.text,
      extra.args = extra.args
    ),
    level = scatter_level(
      mydata,
      x = x,
      y = y,
      z = z,
      type = type,
      cols = cols,
      statistic = statistic,
      smooth = smooth,
      x.inc = x.inc,
      y.inc = y.inc,
      limits = limits,
      key.position = key.position,
      key.title = key.title,
      key.columns = key.columns,
      key.rows = key.rows,
      break_opts = break_opts,
      trans = trans,
      k = k,
      dist = dist
    ),
    density = scatter_density(
      mydata,
      x = x,
      y = y,
      type = type,
      cols = cols,
      key.position = key.position,
      key.title = key.title,
      key.columns = key.columns,
      key.rows = key.rows,
      break_opts = break_opts,
      trans = trans
    )
  )

  ## the layers common to all methods
  thePlot <- finish_scatter_plot(
    built,
    x = x,
    y = y,
    type = type,
    theme = theme,
    key.position = key.position,
    mod.line = mod.line,
    ref.x = ref.x,
    ref.y = ref.y,
    log.x = log.x,
    log.y = log.y,
    auto.text = auto.text,
    extra.args = extra.args
  )

  new_openair(
    plot = thePlot,
    data = built$data,
    fit = if (linear) built$fit,
    draw = plot
  )
}


# Data preparation --------------------------------------------------------

#' Prepare data for scatterPlot
#' @noRd
prepare_scatter_data <- function(
  mydata,
  x,
  y,
  z,
  group,
  type,
  avg.time,
  data.thresh,
  statistic,
  percentile,
  windflow,
  log.x,
  log.y,
  ...
) {
  ## types needed for time averaging
  types <- if (!is.null(group)) c(type, group) else type

  ## time average if needed
  if (avg.time != "default") {
    mydata <- cutData(mydata, types, ...)
    mydata <- timeAverage(
      mydata,
      type = types,
      avg.time = avg.time,
      statistic = statistic,
      percentile = percentile,
      data.thresh = data.thresh
    )
  }

  ## build required variable list
  vars <- if (any(type %in% date_types) || avg.time != "default") {
    c("date", x, y)
  } else {
    c(x, y)
  }

  if (!is.null(group)) {
    if (
      group %in%
        date_types ||
        avg.time != "default" ||
        any(type %in% date_types)
    ) {
      vars <- if (group %in% date_types) {
        unique(c(vars, "date"))
      } else {
        unique(c(vars, "date", group))
      }
    } else {
      vars <- unique(c(vars, group))
    }
  }

  if (windflow$windflow) {
    vars <- unique(c(vars, "wd", "ws"))
  }
  if (!is.na(z)) {
    vars <- c(vars, z)
  }

  # x, y and z must be numeric, although x and y can also be dates
  numeric_vars <- c(
    x,
    y,
    if (!is.na(z)) z,
    if (windflow$windflow) c("wd", "ws")
  )
  numeric_vars <- purrr::discard(
    numeric_vars,
    function(var) inherits(mydata[[var]], c("Date", "POSIXt"))
  )

  mydata <- check_prep(
    mydata,
    unique(vars),
    type,
    remove_calms = TRUE,
    require_data = TRUE,
    call = rlang::caller_env()
  ) |>
    check_data_numeric(vars = numeric_vars, call = rlang::caller_env())

  ## filter for log scales (require strictly positive)
  if (log.x) {
    mydata <- mydata[!is.na(mydata[[x]]) & mydata[[x]] > 0, ]
  }
  if (log.y) {
    mydata <- mydata[!is.na(mydata[[y]]) & mydata[[y]] > 0, ]
  }

  mydata
}


# Methods -----------------------------------------------------------------
#
# Each method builds only the layers specific to it, and returns a list of:
#
# - `plot`: the ggplot so far
# - `data`: the data returned to the user
# - `fit`: linear model coefficients, if `linear = TRUE`
# - `axes`: the data and columns on the x and y axes (for scales and reference
#   lines)
# - `labs`: legend titles, passed to labs_openair()
# - `key.position`: overrides the legend position, if needed
# - `full_key`: should the legend key span the full height/width of the plot,
#   as in other openair functions? (Colourbars and filled bins, but not points)
#
# finish_scatter_plot() then adds everything common to all methods.

#' Build the layers for method = "scatter"
#' @noRd
scatter_scatter <- function(
  mydata,
  x,
  y,
  z,
  group,
  type,
  cols,
  plot.type,
  smooth,
  spline,
  linear,
  ci,
  windflow,
  key.position,
  key.title,
  key.columns,
  key.rows,
  limits,
  break_opts,
  trans,
  k,
  auto.text,
  extra.args
) {
  has_z <- !is.na(z)
  # a continuous `z` takes precedence over `group` for colour
  has_group <- !has_z && !is.null(group)

  if (has_group) {
    # numeric groups are binned by cutData() so are treated as ordered in the key
    group_is_binned <- is.numeric(mydata[[group]])
    mydata <- cutData(mydata, group)
  }

  ## bin a continuous `z` if `breaks` are given
  categorical <- has_z && !is.null(break_opts$breaks)
  z_labels <- if (!has_z || is.null(limits) || categorical) {
    ggplot2::waiver()
  } else {
    limits <- .fill_na_limits(limits, mydata[[z]])
    .scatter_limit_labels(mydata[[z]], limits)
  }
  if (categorical) {
    mydata[[z]] <- cut_plot_breaks(mydata[[z]], break_opts)
  }

  plt <- ggplot2::ggplot(mydata, ggplot2::aes(x = .data[[x]], y = .data[[y]]))

  ## points/lines, and the colour (and shape) scales
  if (has_z) {
    plt <- plt +
      .scatter_geoms(
        plot.type,
        ggplot2::aes(colour = .data[[z]]),
        extra.args,
        shape = extra.args$shape %||% 16L
      ) +
      scale_fill_openair(
        categorical,
        cols = cols,
        key.position = key.position,
        levels = levels(mydata[[z]]),
        key.columns = key.columns,
        key.rows = key.rows,
        limits = limits,
        labels = z_labels,
        transform = get_scale_transform(trans %||% "identity"),
        aesthetics = c("colour", "fill"),
        legend_aes = "colour"
      )
    labs <- list(colour = key.title)
  } else if (has_group) {
    group_levels <- levels(as.factor(mydata[[group]]))
    n_groups <- length(group_levels)
    group_labels <- quicktext_labels(group_levels, auto_text = auto.text)
    guide <- guide_openair(
      key.position,
      reverse = group_is_binned,
      ncol = key.columns,
      nrow = key.rows,
      var_text_position = FALSE
    )

    plt <- plt +
      .scatter_geoms(
        plot.type,
        ggplot2::aes(colour = .data[[group]], shape = .data[[group]]),
        extra.args
      ) +
      scale_discrete_openair(
        cols,
        labels = group_labels,
        guide = guide,
        aesthetics = c("colour", "fill")
      ) +
      ggplot2::scale_shape_manual(
        values = if (is.null(extra.args$shape)) {
          seq_len(n_groups) %% 25 + 1L
        } else {
          rep_len(extra.args$shape, n_groups)
        },
        labels = group_labels,
        guide = guide,
        drop = FALSE
      )
    labs <- list(colour = key.title, shape = key.title)
  } else {
    # a single series, in a fixed colour
    plt <- plt +
      .scatter_geoms(
        plot.type,
        ggplot2::aes(),
        extra.args,
        shape = extra.args$shape %||% 16L,
        fixed_colour = resolve_colour_opts(cols, 1L)[1L]
      )
    labs <- list()
  }

  ## smooth fit
  if (smooth) {
    gam_formula <- if (is.na(k)) {
      y ~ s(x, bs = "cs")
    } else {
      stats::as.formula(paste0("y ~ s(x, k=", k, ", bs='cs')"))
    }
    plt <- plt +
      ggplot2::geom_smooth(
        method = "gam",
        formula = gam_formula,
        se = ci,
        colour = "grey20"
      )
  }

  ## spline fit
  if (spline || plot.type %in% c("s", "S", "spline")) {
    plt <- plt +
      ggplot2::geom_smooth(
        method = "loess",
        formula = y ~ x,
        se = FALSE,
        colour = "grey20",
        linewidth = extra.args$linewidth
      )
  }

  ## linear fit
  fit <- NULL
  if (linear) {
    lm_fit <- layer_scatter_lm(
      mydata,
      x = x,
      y = y,
      group = if (has_group) group,
      type = type,
      ci = ci,
      auto.text = auto.text
    )
    plt <- plt + lm_fit$layers
    fit <- lm_fit$fit
  }

  ## windflow arrows
  if (windflow$windflow) {
    plt <- plt +
      layer_windflow_opts(
        data = NULL,
        windflow_opts = windflow,
        auto.text = auto.text
      )
  }

  list(
    plot = plt,
    data = mydata,
    fit = fit,
    axes = list(data = mydata, x = x, y = y),
    labs = labs,
    # stretch colourbars, but not legends of points
    full_key = has_z && !categorical,
    # a single series has no legend, unless the windflow legend needs one
    key.position = if (!has_z && !has_group && !isTRUE(windflow$legend)) {
      "none"
    }
  )
}

#' Build the layers for method = "hexbin"
#' @noRd
scatter_hexbin <- function(
  mydata,
  x,
  y,
  type,
  cols,
  linear,
  ci,
  key.position,
  key.title,
  key.columns,
  key.rows,
  break_opts,
  trans,
  auto.text,
  extra.args
) {
  # without hexbin, ggplot2 drops the layer with a warning, leaving a blank plot
  rlang::check_installed("hexbin", reason = "to use `method = \"hexbin\"`.")

  # counts only exist once binned, so `breaks` are applied in after_stat()
  categorical <- !is.null(break_opts$breaks)
  hex_aes <- if (categorical) {
    ggplot2::aes(
      fill = cut_plot_breaks(ggplot2::after_stat(.data$count), break_opts)
    )
  } else {
    ggplot2::aes()
  }

  plt <- ggplot2::ggplot(mydata, ggplot2::aes(x = .data[[x]], y = .data[[y]])) +
    ggplot2::geom_hex(
      hex_aes,
      bins = extra.args$bins %||% 30,
      colour = extra.args$border,
      show.legend = TRUE
    ) +
    scale_fill_openair(
      categorical,
      cols = cols,
      key.position = key.position,
      key.columns = key.columns,
      key.rows = key.rows,
      labels = scales::label_number(accuracy = 1),
      transform = get_scale_transform(trans %||% "log10")
    )

  fit <- NULL
  if (linear) {
    lm_fit <- layer_scatter_lm(
      mydata,
      x = x,
      y = y,
      group = NULL,
      type = type,
      ci = ci,
      auto.text = auto.text
    )
    plt <- plt + lm_fit$layers
    fit <- lm_fit$fit
  }

  list(
    plot = plt,
    data = mydata,
    fit = fit,
    axes = list(data = mydata, x = x, y = y),
    labs = list(fill = key.title),
    full_key = TRUE
  )
}

#' Build the layers for method = "level"
#' @noRd
scatter_level <- function(
  mydata,
  x,
  y,
  z,
  type,
  cols,
  statistic,
  smooth,
  x.inc,
  y.inc,
  limits,
  key.position,
  key.title,
  key.columns,
  key.rows,
  break_opts,
  trans,
  k,
  dist
) {
  # bin intervals
  pretty_gap <- function(x, n = 100) {
    diff(pretty(x, n))[1]
  }
  x.inc <- x.inc %||% pretty_gap(mydata[[x]])
  y.inc <- y.inc %||% pretty_gap(mydata[[y]])

  mydata$xgrid <- round_any(mydata[[x]], x.inc)
  mydata$ygrid <- round_any(mydata[[y]], y.inc)

  ## grid cells within each panel
  vars <- c("xgrid", "ygrid", type)

  ## aggregate only if needed (data not already gridded)
  if (nrow(unique(mydata[c("xgrid", "ygrid")])) != nrow(mydata)) {
    by_cols <- intersect(vars, names(mydata))
    mydata <- mydata |>
      dplyr::summarise(
        !!z := switch(
          statistic,
          frequency = length(.data[[z]]),
          median = stats::median(.data[[z]], na.rm = TRUE),
          mean(.data[[z]], na.rm = TRUE) # default: mean
        ),
        .by = dplyr::all_of(by_cols)
      ) |>
      dplyr::arrange(dplyr::across(dplyr::all_of(by_cols)))
  }

  ## smooth surface via GAM
  if (smooth) {
    k_val <- if (is.na(k)) 10L else k
    mydata <- map_type(
      mydata,
      type = type,
      fun = function(df) smooth_level_grid(df, z, k_val, dist)
    )
  }

  ## colour scale limits, or bins if `breaks` are given
  categorical <- !is.null(break_opts$breaks)
  z_labels <- ggplot2::waiver()
  if (categorical) {
    z_limits <- NULL
    mydata[[z]] <- cut_plot_breaks(mydata[[z]], break_opts)
  } else if (is.null(limits)) {
    z_limits <- range(mydata[[z]], na.rm = TRUE)
  } else {
    limits <- .fill_na_limits(limits, mydata[[z]])
    z_limits <- limits
    z_labels <- .scatter_limit_labels(mydata[[z]], limits)
    ## clip values to limits
    mydata[[z]] <- pmin(pmax(mydata[[z]], limits[1L]), limits[2L])
  }

  geom_fn <- if (smooth) ggplot2::geom_raster else ggplot2::geom_tile

  plt <- ggplot2::ggplot(
    mydata,
    ggplot2::aes(x = .data$xgrid, y = .data$ygrid, fill = .data[[z]])
  ) +
    geom_fn(show.legend = TRUE) +
    scale_fill_openair(
      categorical,
      cols = cols,
      key.position = key.position,
      levels = levels(mydata[[z]]),
      key.columns = key.columns,
      key.rows = key.rows,
      na.value = "transparent",
      limits = z_limits,
      labels = z_labels,
      transform = get_scale_transform(trans %||% "identity")
    )

  list(
    plot = plt,
    data = mydata,
    axes = list(data = mydata, x = "xgrid", y = "ygrid"),
    labs = list(fill = key.title),
    full_key = TRUE
  )
}

#' Fit smooth GAM surface for level plot
#' @noRd
smooth_level_grid <- function(mydata, z, k, dist) {
  res <- 201L
  mydata <- stats::na.omit(mydata)

  myform <- stats::as.formula(paste0(
    z,
    " ~ ti(xgrid, k=",
    k,
    ") + ti(ygrid, k=",
    k,
    ") + ti(xgrid, ygrid, k=",
    k,
    ")"
  ))

  Mgam <- mgcv::gam(myform, data = mydata)
  xseq <- seq(min(mydata$xgrid), max(mydata$xgrid), length.out = res)
  yseq <- seq(min(mydata$ygrid), max(mydata$ygrid), length.out = res)
  new.dat <- expand.grid(xgrid = xseq, ygrid = yseq)

  new.dat[[z]] <- as.vector(mgcv::predict.gam(Mgam, newdata = new.dat))

  ## exclude predictions too far from original data
  too_far <- mgcv::exclude.too.far(
    rep(xseq, res),
    rep(yseq, each = res),
    mydata$xgrid,
    mydata$ygrid,
    dist = dist
  )
  new.dat[[z]][too_far] <- NA_real_

  new.dat
}


# Density method ----------------------------------------------------------

#' Compute 2-D kernel density grid for one facet group
#' @noRd
#'
# Copied from grDevices (GPL-2), with attribution
.smooth_scatter_calc_density <- function(x, nbin, bandwidth, range.x) {
  rlang::check_installed(
    "KernSmooth",
    reason = "to use `method = \"density\"`."
  )

  if (length(nbin) == 1) {
    nbin <- c(nbin, nbin)
  }
  if (!is.numeric(nbin) || length(nbin) != 2) {
    cli::cli_abort("{.arg nbin} must be numeric of length 1 or 2.")
  }
  if (missing(bandwidth)) {
    bandwidth <- diff(apply(
      x,
      2,
      stats::quantile,
      probs = c(0.05, 0.95),
      na.rm = TRUE,
      names = FALSE
    )) /
      25
    bandwidth[bandwidth == 0] <- 1
  } else {
    if (!is.numeric(bandwidth)) {
      cli::cli_abort("{.arg bandwidth} must be numeric.")
    }
    if (any(bandwidth <= 0)) {
      cli::cli_abort("{.arg bandwidth} must be positive.")
    }
  }

  rv <- KernSmooth::bkde2D(
    x,
    bandwidth = bandwidth,
    gridsize = nbin,
    range.x = range.x
  )

  rv$bandwidth <- bandwidth
  rv
}

.density_kde_grid <- function(subdata, x, y) {
  xv <- subdata[[x]]
  yv <- subdata[[y]]
  xy <- grDevices::xy.coords(xv, yv)
  mat <- cbind(xy$x, xy$y)
  mat <- mat[is.finite(mat[, 1L]) & is.finite(mat[, 2L]), , drop = FALSE]
  n <- nrow(mat)

  Map <- .smooth_scatter_calc_density(mat, nbin = 256L)
  grid <- expand.grid(x = Map$x1, y = Map$x2)
  grid$z <- as.vector(Map$fhat) * n
  ## suppress near-zero KDE bleed — anything below 1 % of peak → transparent
  grid$z[grid$z < max(grid$z) * 0.001] <- NA_real_
  grid
}

#' Build the layers for method = "density"
#' @noRd
scatter_density <- function(
  mydata,
  x,
  y,
  type,
  cols,
  key.position,
  key.title,
  key.columns,
  key.rows,
  break_opts,
  trans
) {
  grid_data <- map_type(
    mydata,
    type = type,
    fun = function(df) .density_kde_grid(df, x, y)
  )

  categorical <- !is.null(break_opts$breaks)
  if (categorical) {
    grid_data$z <- cut_plot_breaks(grid_data$z, break_opts)
  }

  plt <- ggplot2::ggplot(
    grid_data,
    ggplot2::aes(x = .data$x, y = .data$y, fill = .data$z)
  ) +
    ggplot2::geom_tile(show.legend = TRUE) +
    scale_fill_openair(
      categorical,
      cols = cols,
      key.position = key.position,
      levels = levels(grid_data$z),
      key.columns = key.columns,
      key.rows = key.rows,
      na.value = "transparent",
      transform = get_scale_transform(trans %||% "identity")
    )

  list(
    plot = plt,
    data = grid_data,
    axes = list(data = grid_data, x = "x", y = "y"),
    labs = list(fill = key.title),
    full_key = TRUE
  )
}


# Shared helpers ----------------------------------------------------------

#' Add the layers common to all scatterPlot methods
#' @param built The output of one of the `scatter_*()` method functions.
#' @noRd
finish_scatter_plot <- function(
  built,
  x,
  y,
  type,
  theme,
  key.position,
  mod.line,
  ref.x,
  ref.y,
  log.x,
  log.y,
  auto.text,
  extra.args
) {
  x_vals <- built$axes$data[[built$axes$x]]
  y_vals <- built$axes$data[[built$axes$y]]

  plt <- built$plot

  ## model evaluation lines (FAC2)
  if (mod.line) {
    plt <- plt + gg_mod_lines()
  }

  plt +
    .layer_ref_scatter(ref.x, "x", x_vals, y_vals) +
    .layer_ref_scatter(ref.y, "y", y_vals, x_vals) +
    .scatter_axis_scale("x", log.x, x_vals, extra.args) +
    .scatter_axis_scale("y", log.y, y_vals, extra.args) +
    gg_coord_limits(extra.args) +
    get_facet(
      type,
      extra.args,
      auto.text = auto.text,
      drop = FALSE
    ) +
    theme_openair(
      theme = theme,
      coord = "cartesian",
      key.position = built$key.position %||% key.position,
      extra.args = extra.args
    ) +
    rlang::inject(labs_openair(
      extra.args,
      auto.text,
      x = x,
      y = y,
      !!!built$labs
    )) +
    if (isTRUE(built$full_key)) {
      theme_legend_key(built$key.position %||% key.position)
    }
}

#' Linear model fit lines and their equations
#'
#' Fits a linear model for each panel (and `group`, if given), and returns the
#' plot layers and a tidy table of the fitted coefficients.
#' @noRd
layer_scatter_lm <- function(mydata, x, y, group, type, ci, auto.text) {
  has_group <- !is.null(group)

  lm_labs <- compute_lm_labels(
    mydata = mydata,
    x = x,
    y = y,
    group_var = group,
    panel_cols = type,
    x_nam = x,
    y_nam = y,
    auto.text = auto.text
  )

  ## fit lines: one per group, coloured to match, or a single black line
  smooth_layer <- if (has_group) {
    ggplot2::geom_smooth(
      mapping = ggplot2::aes(colour = .data[[group]], fill = .data[[group]]),
      method = "lm",
      formula = y ~ x,
      se = ci,
      linewidth = 1,
      linetype = 5,
      show.legend = FALSE
    )
  } else {
    ggplot2::geom_smooth(
      method = "lm",
      formula = y ~ x,
      se = ci,
      colour = "black",
      fill = "grey80",
      linewidth = 1,
      linetype = 5
    )
  }

  ## equations in the top left of each panel, one line per group
  text_layer <- NULL
  if (!is.null(lm_labs) && nrow(lm_labs) > 0L) {
    text_mapping <- ggplot2::aes(
      x = I(0.025),
      y = I(.data$y),
      label = .data$label
    )
    if (has_group) {
      text_mapping$colour <- ggplot2::aes(colour = .data[[group]])$colour
    }
    text_layer <- rlang::exec(
      ggplot2::geom_text,
      data = dplyr::mutate(lm_labs, y = 0.98 - ((.data$g_idx - 1) * 0.05)),
      mapping = text_mapping,
      hjust = 0,
      vjust = 1,
      inherit.aes = FALSE,
      parse = TRUE,
      size = 2.5,
      show.legend = FALSE,
      !!!if (has_group) list() else list(colour = "black")
    )
  }

  list(
    layers = purrr::compact(list(smooth_layer, text_layer)),
    fit = tidy_lm_fit(lm_labs)
  )
}

#' Point and/or line layers, depending on `plot.type`
#' @noRd
.scatter_geoms <- function(
  plot.type,
  mapping,
  extra.args,
  shape = NULL,
  fixed_colour = NULL
) {
  alpha <- if (is.na(extra.args$alpha)) 1 else extra.args$alpha
  # NB: only pass `shape` and `colour` if set, so mapped aesthetics are used
  point_fixed <- purrr::compact(list(shape = shape, colour = fixed_colour))
  line_fixed <- purrr::compact(list(colour = fixed_colour))

  # lines can't use a `shape` aesthetic
  line_mapping <- mapping
  line_mapping$shape <- NULL

  # NB: functions, so only the layers that are needed are created
  point <- \() {
    rlang::exec(
      ggplot2::geom_point,
      mapping = mapping,
      size = extra.args$size,
      alpha = alpha,
      !!!point_fixed
    )
  }
  line <- \() {
    rlang::exec(
      ggplot2::geom_line,
      mapping = line_mapping,
      linewidth = extra.args$linewidth,
      linetype = extra.args$linetype,
      alpha = alpha,
      lineend = extra.args$lineend %||% "butt",
      linejoin = extra.args$linejoin %||% "round",
      linemitre = extra.args$linemitre %||% 10,
      !!!line_fixed
    )
  }

  switch(
    plot.type,
    "l" = list(line()),
    "b" = list(line(), point()),
    # "p", and the smooth fits ("s", "S", "spline") which are added separately
    list(point())
  )
}

#' x or y axis scale: log, date, or continuous
#' @noRd
.scatter_axis_scale <- function(which, log, vals, extra.args) {
  expand <- ggplot2::expansion(mult = c(0.02, 0.02))
  continuous <- switch(
    which,
    x = ggplot2::scale_x_continuous,
    y = ggplot2::scale_y_continuous
  )

  if (log) {
    return(continuous(transform = "log10", expand = expand))
  }

  if (inherits(vals, c("Date", "POSIXt"))) {
    date_type <- if (inherits(vals, "Date")) "date" else "datetime"
    if (which == "x") {
      return(scale_x_openair_date(
        date.breaks = extra.args$date.breaks,
        date.format = extra.args$date.format,
        type = date_type,
        expand = expand
      ))
    }
    y_scale <- switch(
      date_type,
      date = ggplot2::scale_y_date,
      datetime = ggplot2::scale_y_datetime
    )
    return(y_scale(expand = expand))
  }

  continuous(expand = expand)
}

#' Apply xlim/ylim via coord_cartesian so data outside limits is not dropped
#' @noRd
gg_coord_limits <- function(extra.args) {
  xlim <- extra.args$xlim
  ylim <- extra.args$ylim
  if (!is.null(xlim) || !is.null(ylim)) {
    ggplot2::coord_cartesian(xlim = xlim, ylim = ylim)
  } else {
    list()
  }
}

#' Set an `NA` colour limit (e.g., `c(0, NA)`) from the range of the data
#' @noRd
.fill_na_limits <- function(limits, z_vals) {
  missing_limit <- is.na(limits)
  limits[missing_limit] <- range(z_vals, na.rm = TRUE)[missing_limit]
  limits
}

#' Build custom labels for clipped colour limits
#' @noRd
.scatter_limit_labels <- function(z_vals, limits) {
  function(breaks) {
    labs <- as.character(breaks)
    if (max(limits) < max(z_vals, na.rm = TRUE)) {
      labs[which.max(breaks)] <- paste(">", labs[which.max(breaks)])
    }
    if (min(limits) > min(z_vals, na.rm = TRUE)) {
      labs[which.min(breaks)] <- paste("<", labs[which.min(breaks)])
    }
    labs
  }
}

#' FAC2 model evaluation lines
#'
#' Adds three reference lines for model evaluation (1:1, 1:2, 1:0.5). Correct
#' on any axis transformation as `geom_function` operates in data space.
#' @noRd
gg_mod_lines <- function() {
  list(
    ggplot2::geom_function(fun = identity, linetype = 1L, color = "black"),
    ggplot2::geom_function(
      fun = function(x) 2 * x,
      linetype = 5L,
      color = "black"
    ),
    ggplot2::geom_function(
      fun = function(x) x / 2,
      linetype = 5L,
      color = "black"
    )
  )
}

## A variable name as a plotmath string, to embed in the paste(...) plotmath
## rendered by geom_text(parse = TRUE): formatted by quickText() if `auto.text`,
## else as a quoted string.
.fmt_varname <- function(name, auto.text) {
  if (!auto.text) {
    return(deparse(name))
  }
  quicktext_format(name, parse = FALSE)
}

## Returns a data frame with one row per (panel × group) combination
## containing the fitted equation, R² and positioning info for geom_text.
## @noRd
compute_lm_labels <- function(
  mydata,
  x,
  y,
  group_var,
  panel_cols,
  x_nam,
  y_nam,
  auto.text
) {
  by_cols <- c(
    panel_cols,
    if (!is.null(group_var)) group_var else character(0L)
  )

  ## fit lm for a single subset; returns NULL on failure or < 3 obs
  fit_one <- function(df, g_idx = 1L) {
    lm_dat <- stats::na.omit(data.frame(xv = df[[x]], yv = df[[y]]))
    if (nrow(lm_dat) < 3L) {
      return(NULL)
    }
    tryCatch(
      {
        mod <- stats::lm(yv ~ xv, data = lm_dat)
        b <- stats::coef(mod)
        mod_summary <- summary(mod)
        se <- mod_summary$coefficients[, "Std. Error"]
        r2 <- mod_summary$r.squared
        symb <- if (b[1L] >= 0) "+" else ""
        ## Build a plotmath string: variable names are deparsed quickText
        ## expressions embedded in paste(...); geom_text uses parse = TRUE.
        x_pm <- .fmt_varname(x_nam, auto.text)
        y_pm <- .fmt_varname(y_nam, auto.text)
        lbl <- paste0(
          "paste(",
          y_pm,
          ", '=",
          sprintf("%.2f", b[2L]),
          "[', ",
          x_pm,
          ", ']",
          symb,
          sprintf("%.2f", b[1L]),
          " ', R^2, '=",
          sprintf("%.2f", r2),
          "')"
        )
        data.frame(
          x_pos = -Inf,
          y_pos = Inf,
          g_idx = g_idx,
          label = lbl,
          intercept = unname(b[1L]),
          intercept.se = unname(se[1L]),
          slope = unname(b[2L]),
          slope.se = unname(se[2L]),
          r.squared = r2,
          n = nrow(lm_dat),
          stringsAsFactors = FALSE
        )
      },
      error = function(e) NULL
    )
  }

  ## add group index within each panel for y-offset
  has_group <- !is.null(group_var)
  if (has_group) {
    panel_only <- setdiff(by_cols, group_var)
    if (length(panel_only) > 0L) {
      mydata <- mydata |>
        dplyr::group_by(dplyr::across(dplyr::all_of(panel_only))) |>
        dplyr::mutate(
          .g_idx = match(.data[[group_var]], unique(.data[[group_var]]))
        ) |>
        dplyr::ungroup()
    } else {
      mydata <- dplyr::mutate(
        mydata,
        .g_idx = match(.data[[group_var]], unique(.data[[group_var]]))
      )
    }
  } else {
    mydata <- dplyr::mutate(mydata, .g_idx = 1L)
  }

  if (length(by_cols) == 0L) {
    return(fit_one(mydata))
  }

  ## split by panel + group, fit lm for each subset
  split_cols <- c(by_cols, ".g_idx")
  grouped <- dplyr::group_by(mydata, dplyr::across(dplyr::all_of(split_cols)))
  keys <- dplyr::group_keys(grouped)
  groups <- dplyr::group_split(grouped)

  results <- lapply(seq_along(groups), function(i) {
    r <- fit_one(groups[[i]], g_idx = keys$.g_idx[[i]])
    if (is.null(r)) {
      return(NULL)
    }
    key_row <- keys[i, setdiff(names(keys), ".g_idx"), drop = FALSE]
    rownames(key_row) <- NULL
    rownames(r) <- NULL
    cbind(key_row, r)
  })

  dplyr::bind_rows(Filter(Negate(is.null), results))
}

## Drops the plotting columns from compute_lm_labels() output, leaving a tidy
## table of linear model coefficients to be returned to the user.
## @noRd
tidy_lm_fit <- function(lm_labs) {
  if (is.null(lm_labs) || nrow(lm_labs) == 0L) {
    return(NULL)
  }
  lm_labs |>
    dplyr::select(-dplyr::any_of(c("x_pos", "y_pos", "g_idx", "label"))) |>
    dplyr::tibble()
}

# handle ref layers for scatterplot
.layer_ref_scatter <- function(ref, which, vec, vec2) {
  tz <- NULL
  if (lubridate::is.POSIXct(vec)) {
    tz <- lubridate::tz(vec)
  } else if (lubridate::is.POSIXct(vec2)) {
    tz <- lubridate::tz(vec2)
  }

  type <- "numeric"
  if (lubridate::is.POSIXct(vec)) {
    type <- "datetime"
  } else if (lubridate::is.Date(vec)) {
    type <- "date"
  }

  other <- "numeric"
  if (lubridate::is.POSIXct(vec2)) {
    other <- "datetime"
  } else if (lubridate::is.Date(vec2)) {
    other <- "date"
  }

  layer_ref(
    ref,
    which,
    type = type,
    other_type = other,
    tz = tz
  )
}
