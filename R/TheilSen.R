#' Tests for trends using Theil-Sen estimates
#'
#' Theil-Sen slope estimates and tests for trend. The `TheilSen` function is
#' flexible in the sense that it can be applied to data in many ways e.g. by day
#' of the week, hour of day and wind direction. This flexibility makes it much
#' easier to draw inferences from data e.g. why is there a strong downward trend
#' in concentration from one wind sector and not another, or why trends on one
#' day of the week or a certain time of day are unexpected.
#'
#' For data that are strongly seasonal, perhaps from a background site, or a
#' pollutant such as ozone, it will be important to deseasonalise the data
#' (using the option `deseason = TRUE`.Similarly, for data that increase, then
#' decrease, or show sharp changes it may be better to use [smoothTrend()].
#'
#' A minimum of 6 points are required for trend estimates to be made.
#'
#' Note! that since version 0.5-11 openair uses Theil-Sen to derive the p values
#' also for the slope. This is to ensure there is consistency between the
#' calculated p value and other trend parameters i.e. slope estimates and
#' uncertainties. The p value and all uncertainties are calculated through
#' bootstrap simulations.
#'
#' Note that the symbols shown next to each trend estimate relate to how
#' statistically significant the trend estimate is: p $<$ 0.001 =
#' ***, p $<$ 0.01 = **, p $<$ 0.05 = * and p $<$ 0.1 = $+$.
#'
#' Some of the code used in `TheilSen` is based on that from Rand Wilcox. This
#' mostly relates to the Theil-Sen slope estimates and uncertainties. Further
#' modifications have been made to take account of correlated data based on
#' Kunsch (1989). The basic function has been adapted to take account of
#' auto-correlated data using block bootstrap simulations if `autocor = TRUE`
#' (Kunsch, 1989). We follow the suggestion of Kunsch (1989) of setting the
#' block length to n(1/3) where n is the length of the time series.
#'
#' The slope estimate and confidence intervals in the slope are plotted and
#' numerical information presented.
#'
#' @inheritParams shared_openair_params
#'
#' @param mydata A data frame containing the field `date` and at least one other
#'   parameter for which a trend test is required; typically (but not
#'   necessarily) a pollutant.
#'
#' @param pollutant The parameter for which a trend test is required. Mandatory.
#'
#' @param deseason Should the data be deseasonalised first? If `TRUE` the
#'   function `stl` is used (seasonal trend decomposition using loess). This
#'   requires monthly data (`avg.time = "month"`) and more than 2 years of it;
#'   otherwise, a warning is given and the data are not deseasonalised. Note
#'   that if `TRUE` missing data are first imputed using a linear regression by
#'   month because `stl` cannot handle missing data. In this case the plot shows
#'   where the missing data have been imputed as a grey filled circle.
#'
#' @param avg.time Can be `"month"` (the default), `"season"` or
#'   `"year"`. Determines the time over which data should be averaged. Note
#'   that for `"year"`, six or more years are required. For `"season"`
#'   the data are split up into spring: March, April, May etc. Note that
#'   December is considered as belonging to winter of the following year.
#'
#' @param statistic Statistic used for calculating the averaged (by default,
#'   monthly) values. Default is `"mean"`; any statistic accepted by
#'   [timeAverage()] can be used (e.g., `"median"`, `"max"` or `"percentile"`).
#'
#' @param percentile A single percentile value to use with `statistic =
#'   "percentile"`. Supplying `percentile` sets `statistic = "percentile"`
#'   automatically.
#'
#' @param data.thresh The data capture threshold to use (%) when aggregating the
#'   data using `avg.time`. A value of zero means that all available data will
#'   be used in a particular period regardless if of the number of values
#'   available. Conversely, a value of 100 will mean that all data will need to
#'   be present for the average to be calculated, else it is recorded as `NA`.
#'
#' @param alpha For the confidence interval calculations of the slope. The
#'   default is 0.05. To show 99% confidence intervals for the value of the
#'   trend, choose alpha = 0.01 etc.
#'
#' @param dec.place The number of decimal places to display the trend estimate
#'   at. The default is 2.
#'
#' @param group The grouping variable to use, if any. Setting this to a variable
#'   in the data frame has the effect of fitting and plotting a separate trend
#'   for each group in the same panel using different colours, with the trend
#'   estimates (labelled with each group's name) stacked at the top of each
#'   panel. If set to a variable that is a
#'   character or factor, those categories or factor levels will be used
#'   directly. If set to a numeric variable, it will split that variable in to
#'   quantiles.
#'
#' @param lab.frac Fraction along the y-axis that the trend information should
#'   be printed at, default 0.99. When `group` is used, the trend information
#'   for each group is stacked downwards from this position.
#'
#' @param lab.cex Size of text for trend information.
#'
#' @param trend A named list controlling the appearance of the trend line and
#'   its confidence interval lines. Can contain `linetype`, `linewidth` and
#'   `alpha`. Each can be a single value, applied to all lines, or two values;
#'   the first for the main trend line and the second for the confidence
#'   interval lines. Any options not provided use the defaults, so (e.g.)
#'   `trend = list(linewidth = 2)` only changes the line widths. The colour of
#'   the lines is set using `cols`.
#'
#' @param ci Should the confidence interval lines of the trend be shown? The
#'   default is `TRUE`.
#'
#' @param slope.text The text shown for the slope (default is
#'   "units/year").
#'
#' @param cols Colours to use for the data, trend lines and trend estimates.
#'   One colour is used per `group`. See [openColours()] for more details.
#'
#' @param autocor Should autocorrelation be considered in the trend uncertainty
#'   estimates? The default is `FALSE`. Generally, accounting for
#'   autocorrelation increases the uncertainty of the trend estimate ---
#'   sometimes by a large amount.
#'
#' @param slope.percent Should the slope and the slope uncertainties be
#'   expressed as a percentage change per year? The default is `FALSE` and the
#'   slope is expressed as an average units/year change e.g. ppb. Percentage
#'   changes can often be confusing and should be clearly defined. Here the
#'   percentage change is expressed as 100 * (C.end/C.start - 1) / (end.year -
#'   start.year). Where C.start is the concentration at the start date and C.end
#'   is the concentration at the end date.
#'
#'   For `avg.time = "year"` (end.year - start.year) will be the total number of
#'   years - 1. For example, given a concentration in year 1 of 100 units and a
#'   percentage reduction of 5%/yr, after 5 years there will be 75 units but the
#'   actual time span will be 6 years i.e. year 1 is used as a reference year.
#'   Things are slightly different for monthly values e.g. `avg.time = "month"`,
#'   which will use the total number of months as a basis of the time span and
#'   is therefore able to deal with partial years. There can be slight
#'   differences in the %/yr trend estimate therefore, depending on whether
#'   monthly or annual values are considered.
#'
#' @param progress Show progress bars while the data are averaged and the
#'   trends are bootstrapped? Defaults to `TRUE`. Replaces the deprecated
#'   `silent` argument (`silent = TRUE` is equivalent to `progress = FALSE`).
#'
#' @export TheilSen
#'
#' @return an [openair][openair-package] object. The `data` component of the
#'   `TheilSen` output includes two subsets: `main.data`, the monthly data
#'   `res2` the trend statistics. For `output <- TheilSen(mydata, "nox")`, these
#'   can be extracted as `object$data$main.data` and `object$data$res2`,
#'   respectively. Note: In the case of the intercept, it is assumed the y-axis
#'   crosses the x-axis on 1/1/1970.
#'
#' @author David Carslaw with some trend code from Rand Wilcox
#' @family time series and trend functions
#' @references
#'
#' Helsel, D., Hirsch, R., 2002. Statistical methods in water resources. US
#' Geological Survey. Note that this is a very good resource for statistics as
#' applied to environmental data.
#'
#' Hirsch, R. M., Slack, J. R., Smith, R. A., 1982. Techniques of trend analysis
#' for monthly water-quality data. Water Resources Research 18 (1), 107-121.
#'
#' Kunsch, H. R., 1989. The jackknife and the bootstrap for general stationary
#' observations. Annals of Statistics 17 (3), 1217-1241.
#'
#' Sen, P. K., 1968. Estimates of regression coefficient based on Kendall's tau.
#' Journal of the American Statistical Association 63(324).
#'
#' Theil, H., 1950. A rank invariant method of linear and polynomial regression
#' analysis, i, ii, iii. Proceedings of the Koninklijke Nederlandse Akademie
#' Wetenschappen, Series A - Mathematical Sciences 53, 386-392, 521-525,
#' 1397-1412.
#'
#' See also several of the Air Quality Expert Group (AQEG) reports for
#' the use of similar tests applied to UK/European air quality data.
#' @examples
#' # trend plot for nox
#' TheilSen(mydata, pollutant = "nox")
#'
#' # trend plot for ozone with p=0.01 i.e. uncertainty in slope shown at
#' # 99 % confidence interval
#'
#' \dontrun{
#' TheilSen(mydata, pollutant = "o3", ylab = "o3 (ppb)", alpha = 0.01)
#' }
#'
#' # trend plot by each of 8 wind sectors
#' \dontrun{
#' TheilSen(mydata, pollutant = "o3", type = "wd", ylab = "o3 (ppb)")
#' }
#'
#' # separate trends for weekdays and weekends in the same panel
#' \dontrun{
#' TheilSen(mydata, pollutant = "nox", group = "weekend")
#' }
#'
#' # and for a subset of data (from year 2000 onwards)
#' \dontrun{
#' TheilSen(selectByDate(mydata, year = 2000:2005), pollutant = "o3", ylab = "o3 (ppb)")
#' }
TheilSen <- function(
  mydata,
  pollutant = "nox",
  type = NULL,
  group = NULL,
  avg.time = "month",
  statistic = "mean",
  percentile = NULL,
  data.thresh = 0,
  deseason = FALSE,
  alpha = 0.05,
  slope.percent = FALSE,
  autocor = FALSE,
  ci = TRUE,
  trend = list(linetype = c(1, 5), linewidth = c(1.25, 0.75), alpha = 1),
  dec.place = 2,
  slope.text = NULL,
  lab.frac = 0.99,
  lab.cex = 0.8,
  ref.x = NULL,
  ref.y = NULL,
  cols = "brewer1",
  theme = "default",
  key.title = NULL,
  key.columns = NULL,
  key.rows = NULL,
  key.position = "bottom",
  date.breaks = 7,
  date.format = NULL,
  auto.text = TRUE,
  progress = TRUE,
  plot = TRUE,
  key = NULL,
  ...
) {
  check_data_frame(mydata)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # NA is deprecated in favour of NULL
  percentile <- na_to_null(percentile)

  check_flags(deseason, auto.text, autocor, slope.percent, plot, progress)
  check_string(pollutant)
  check_fraction(alpha, single = TRUE)

  # 1. Input Checking & Argument Setup
  rlang::arg_match(avg.time, c("year", "month", "season"))

  # deseasonalising treats the data as a monthly time series (frequency = 12)
  if (deseason && avg.time != "month") {
    cli::cli_warn(
      c(
        "!" = "{.arg deseason} requires monthly data, but {.arg avg.time} is {.val {avg.time}}; the data have not been deseasonalised.",
        "i" = "Use {.code avg.time = \"month\"} to deseasonalise."
      )
    )
    deseason <- FALSE
  }

  # a single percentile; supplying one sets the statistic, as in smoothTrend()
  if (length(percentile) > 1L) {
    cli::cli_abort(
      c(
        "x" = "{.fun TheilSen} takes a single {.arg percentile}.",
        "i" = "Use {.arg type} or {.fun smoothTrend} to compare several percentiles."
      )
    )
  }
  if (!is.null(percentile) && statistic != "percentile") {
    cli::cli_inform(
      "{.arg percentile} provided ({.val {percentile}}); setting {.arg statistic} to {.val percentile}."
    )
    statistic <- "percentile"
  }

  # check key.position
  key.position <- check_key_position(key.position, key)

  # default colour based on theme
  cols_missing <- missing(cols)
  if (cols_missing) {
    cols <- get_theme_cols(cols, theme, "qual")
  }

  check_type(type, max = 2)

  # extra.args setup
  extra.args <- capture_dots(...)

  # deprecated colour arguments
  if ("data.col" %in% names(extra.args)) {
    cli::cli_warn(
      "{.arg data.col} is deprecated. Please use {.arg cols} to set the colour of the data and trend."
    )
    if (cols_missing) {
      cols <- extra.args$data.col
    }
  }
  if ("text.col" %in% names(extra.args)) {
    cli::cli_warn(
      "{.arg text.col} is deprecated and will be ignored. The trend estimates now use the colours given by {.arg cols}."
    )
  }
  extra.args[c("data.col", "text.col")] <- NULL

  # `silent` has been replaced by `progress`, in line with smoothTrend()
  if ("silent" %in% names(extra.args)) {
    deprecate_arg("3.3.0", "silent", with = "progress")
    if (missing(progress)) {
      progress <- !isTRUE(extra.args$silent)
    }
    extra.args$silent <- NULL
  }

  # style of the data, as in smoothTrend(); each can be one value per group
  extra.args$linetype <- extra.args$linetype %||% 1L
  extra.args$linewidth <- extra.args$linewidth %||% 1L
  extra.args$shape <- extra.args$shape %||% 1L
  extra.args$size <- extra.args$size %||% 5L

  trend <- resolve_theilsen_trend(trend)

  # validate group
  if (!is.null(group)) {
    if (length(group) != 1L) {
      cli::cli_abort("{.arg group} must be a single variable name.")
    }
    if (group %in% type) {
      cli::cli_abort(
        "{.arg group} variable {.val {group}} is also used in {.arg type}. Choose one or the other."
      )
    }
  }

  # "variable" names the pollutant in the returned data, as in smoothTrend(),
  # so move a `type` or `group` column of that name out of the way
  if ("variable" %in% c(type, group)) {
    mydata <- dplyr::rename(mydata, theVar = "variable")
    type[type == "variable"] <- "theVar"
    if (identical(group, "variable")) group <- "theVar"
  }

  # all variables the data are split by
  vars <- c(type, group)

  # 2. Time Interval & Data Preparation
  interval <- find_time_interval(mydata$date)
  days <- as.numeric(strsplit(interval, split = " ")[[1]][1]) / 24 / 3600

  if (floor(days) == 31) {
    interval <- "month"
  }
  if (floor(days) %in% c(365, 366)) {
    interval <- "year"
  }

  mydata <- check_prep(
    mydata,
    c("date", pollutant),
    vars,
    require_data = TRUE
  ) |>
    check_data_numeric(vars = pollutant)

  # numeric groups are binned by cutData() so are treated as ordered in the key
  group_is_binned <- !is.null(group) && is.numeric(mydata[[group]])
  mydata <- cutData(mydata, vars, ...)

  mydata <- timeAverage(
    mydata,
    type = vars,
    avg.time = avg.time,
    statistic = statistic,
    percentile = percentile,
    data.thresh = data.thresh,
    interval = interval,
    progress = progress
  )

  # `variable` names the series of each trend, as in smoothTrend()
  mydata$variable <- factor(pollutant)
  vars <- c(vars, "variable")

  # 3. Calculate Theil-Sen statistics (Bootstrap)
  # NB: calculated outside of mutate() so that any warnings aren't wrapped
  split.data <- mydata |>
    dplyr::group_by(dplyr::across(dplyr::all_of(vars))) |>
    tidyr::nest() |>
    dplyr::ungroup()
  split.data$data <- purrr::map(
    split.data$data,
    process_theilsen_subset,
    pollutant = pollutant,
    avg.time = avg.time,
    deseason = deseason,
    alpha = alpha,
    autocor = autocor,
    .progress = if (progress) "Taking Bootstrap Samples" else FALSE
  )
  split.data <- tidyr::unnest(split.data, cols = c("data"))

  if (nrow(split.data) < 2) {
    cli::cli_abort(
      c(
        "x" = "There are too few data to calculate a trend.",
        "i" = "After averaging to {.val {avg.time}}, fewer than 2 values remain."
      )
    )
  }

  split.data <- dplyr::mutate(
    split.data,
    slope = 365 * .data$b,
    intercept = .data$a,
    intercept.lower = .data$lower.a,
    intercept.upper = .data$upper.a,
    lower = 365 * .data$lower.b,
    upper = 365 * .data$upper.b
  )

  # tell the user (once) about any panels with too few data for a trend
  warn_theilsen_no_trend(split.data, vars)

  # 4. Aggregate Results & Calculate Percentage Trends
  res2 <- dplyr::summarise(
    split.data,
    dplyr::across(dplyr::everything(), ~ mean(.x, na.rm = TRUE)),
    .by = dplyr::all_of(c(vars, "p.stars"))
  ) |>
    tidyr::drop_na()

  percent_data <- add_percentage_change(split.data, vars)
  split.data <- join_by_type(dplyr::left_join, split.data, percent_data, vars)
  res2 <- join_by_type(dplyr::left_join, res2, percent_data, vars)

  # 5. Build and output plot
  thePlot <- build_theilsen_plot(
    split.data = split.data,
    res2 = res2,
    type = type,
    group = group,
    group_is_binned = group_is_binned,
    slope.percent = slope.percent,
    dec.place = dec.place,
    slope.text = slope.text,
    lab.cex = lab.cex,
    lab.frac = lab.frac,
    trend = trend,
    ci = ci,
    cols = cols,
    key.title = key.title,
    key.columns = key.columns,
    key.rows = key.rows,
    key.position = key.position,
    extra.args = extra.args,
    pollutant = pollutant,
    ref.x = ref.x,
    ref.y = ref.y,
    auto.text = auto.text,
    date.breaks = date.breaks,
    date.format = date.format,
    theme = theme
  )

  new_openair(
    plot = thePlot,
    data = list(
      main.data = dplyr::tibble(split.data),
      res2 = dplyr::tibble(res2),
      subsets = c("main.data", "res2")
    ),
    draw = plot
  )
}

# -----------------------------------------------------------------------------
# Helper Functions
# -----------------------------------------------------------------------------

# Process individual subsets for Theil-Sen calculations and deseasonalization
process_theilsen_subset <- function(
  mydata,
  pollutant,
  avg.time,
  deseason,
  alpha,
  autocor
) {
  if (all(is.na(mydata[[pollutant]]))) {
    return(data.frame(
      b = NA,
      a = NA,
      lower.a = NA,
      upper.a = NA,
      lower.b = NA,
      upper.b = NA,
      p.stars = NA
    ))
  }

  min.idx <- min(which(!is.na(mydata[, pollutant])))
  max.idx <- max(which(!is.na(mydata[, pollutant])))
  mydata <- mydata[min.idx:max.idx, ]

  start.year <- get_first_year(mydata$date)
  end.year <- get_last_year(mydata$date)
  start.month <- get_first_month(mydata$date)
  end.month <- get_last_month(mydata$date)

  if (avg.time == "month") {
    mydata$date <- lubridate::as_date(mydata$date)
    deseas <- mydata[[pollutant]]
    was_na <- rep(FALSE, nrow(mydata))

    # can't deseason less than 2 years of data
    if (deseason && nrow(mydata) <= 24) {
      cli::cli_warn(
        "{.arg deseason} needs more than 2 years of monthly data; trend fitted to data that have not been deseasonalised."
      )
      deseason <- FALSE
    }

    if (deseason) {
      myts <- stats::ts(
        mydata[[pollutant]],
        start = c(start.year, start.month),
        end = c(end.year, end.month),
        frequency = 12
      )

      was_na <- is.na(myts)
      if (anyNA(myts)) {
        myts <- fill_ts_gaps(myts, pollutant)
      }

      ssd <- stats::stl(myts, s.window = 11, robust = TRUE, s.degree = 1)
      deseas <- as.vector(
        ssd$time.series[, "trend"] + ssd$time.series[, "remainder"]
      )
    }

    all.results <- data.frame(
      date = mydata$date,
      conc = deseas,
      imputed = was_na,
      stringsAsFactors = FALSE
    )
  } else {
    all.results <- data.frame(
      date = lubridate::as_date(mydata$date),
      conc = mydata[[pollutant]],
      imputed = FALSE,
      stringsAsFactors = FALSE
    )
  }

  results <- stats::na.omit(all.results)

  if (nrow(results) < 6) {
    return(dplyr::mutate(
      results,
      b = NA,
      a = NA,
      lower.a = NA,
      upper.a = NA,
      lower.b = NA,
      upper.b = NA,
      p.stars = NA
    ))
  }

  MKresults <- mk_stats(
    results$date,
    results$conc,
    alpha,
    autocor
  )
  dplyr::full_join(all.results, MKresults, by = "date")
}

# Warn once about any panels with too few data for a trend
warn_theilsen_no_trend <- function(split.data, vars) {
  no_trend <- split.data |>
    dplyr::summarise(none = all(is.na(.data$b)), .by = dplyr::all_of(vars)) |>
    dplyr::filter(.data$none)

  if (nrow(no_trend) == 0) {
    return(invisible())
  }

  # name panels by their type and series, as smoothTrend() does
  panels <- no_trend |>
    dplyr::select(dplyr::all_of(vars)) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    purrr::pmap_chr(\(...) paste(c(...), collapse = ", "))

  cli::cli_warn(
    c(
      "!" = "Too few data to calculate a trend for {length(panels)} panel{?s}: {.val {panels}}.",
      "i" = "A trend needs at least 6 averaged values."
    )
  )
}

# Add percentage change per year
add_percentage_change <- function(split.data, type) {
  start <- dplyr::slice_head(split.data, n = 1, by = dplyr::all_of(type))
  end <- dplyr::slice_tail(split.data, n = 1, by = dplyr::all_of(type))

  join_by_type(
    dplyr::full_join,
    start,
    end,
    type,
    suffix = c(".start", ".end")
  ) |>
    dplyr::mutate(
      slope.percent = pct_per_year(
        .data$slope.start,
        .data$intercept.start,
        .data$date.start,
        .data$date.end
      ),
      lower.percent = pct_per_year(
        .data$lower.start,
        .data$intercept.lower.start,
        .data$date.start,
        .data$date.end
      ),
      upper.percent = pct_per_year(
        .data$upper.start,
        .data$intercept.upper.start,
        .data$date.start,
        .data$date.end
      )
    ) |>
    dplyr::select(dplyr::all_of(c(
      type,
      "slope.percent",
      "lower.percent",
      "upper.percent"
    )))
}

# Formula for % change per year
pct_per_year <- function(slope, intercept, date_start, date_end) {
  d_start <- as.numeric(date_start)
  d_end <- as.numeric(date_end)
  c_start <- slope * d_start / 365 + intercept
  c_end <- slope * d_end / 365 + intercept
  100 * 365 * (c_end / c_start - 1) / (d_end - d_start)
}

# Merge user `trend` options with the defaults, mapping the legacy lattice names
# and recycling each option to length 2 (main trend, confidence lines)
resolve_theilsen_trend <- function(trend) {
  if (
    !rlang::is_list(trend) || (length(trend) > 0 && !rlang::is_named(trend))
  ) {
    cli::cli_abort(
      "{.arg trend} must be a named list, e.g., {.code list(linetype = c(1, 5), linewidth = c(1.25, 0.5))}."
    )
  }

  if ("col" %in% names(trend)) {
    cli::cli_warn(
      "{.code trend$col} is no longer used and will be ignored. The trend lines now use the colours given by {.arg cols}."
    )
  }

  # lattice lwd was previously halved to give the ggplot2 linewidth
  trend$linetype <- trend$linetype %||% trend$lty
  if (!is.null(trend$lwd)) {
    trend$linewidth <- trend$linewidth %||% (trend$lwd / 2)
  }

  defaults <- list(linetype = c(1, 5), linewidth = c(1.25, 0.75), alpha = 1)
  purrr::imap(defaults, \(default, nm) rep_len(trend[[nm]] %||% default, 2L))
}

# Predicted trend and upper/lower confidence lines over the data period of each
# subset
build_theilsen_fit <- function(split.data, res2, vars) {
  date_range <- split.data |>
    dplyr::filter(!is.na(.data$conc)) |>
    dplyr::summarise(
      start = min(.data$date),
      end = max(.data$date),
      .by = dplyr::all_of(vars)
    )

  res2 |>
    dplyr::select(dplyr::all_of(c(
      vars,
      "a",
      "b",
      "upper.a",
      "upper.b",
      "lower.a",
      "lower.b"
    ))) |>
    dplyr::inner_join(date_range, by = vars) |>
    dplyr::mutate(
      date = purrr::map2(.data$start, .data$end, \(s, e) c(s, e))
    ) |>
    tidyr::unnest("date") |>
    dplyr::mutate(
      x = as.numeric(.data$date),
      pred = .data$a + .data$b * .data$x,
      upper = .data$upper.a + .data$upper.b * .data$x,
      lower = .data$lower.a + .data$lower.b * .data$x
    )
}

# Function to calculate Theil-Sen slope estimates, confidence intervals, and p values
mk_stats <- function(x, y, alpha, autocor) {
  # Run the bootstrap regression on the RAW uncentered data
  estimates <- regci(
    as.numeric(x),
    y,
    alpha = alpha,
    autocor = autocor
  )$regci
  p <- estimates[2, 5]

  stars <- dplyr::case_when(
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    p < 0.1 ~ "+",
    .default = ""
  )

  data.frame(
    date = x,
    a = estimates[1, 3],
    b = estimates[2, 3],
    upper.a = estimates[1, 1], # Lower intercept paired with...
    upper.b = estimates[2, 2], # Upper slope
    lower.a = estimates[1, 2], # Upper intercept paired with...
    lower.b = estimates[2, 1], # Lower slope
    p = p,
    p.stars = stars,
    stringsAsFactors = FALSE
  )
}

# Centralised ggplot construction
build_theilsen_plot <- function(
  split.data,
  res2,
  type,
  group,
  group_is_binned,
  slope.percent,
  dec.place,
  slope.text,
  lab.cex,
  lab.frac,
  trend,
  ci,
  cols,
  key.title,
  key.columns,
  key.rows,
  key.position,
  extra.args,
  pollutant,
  ref.x,
  ref.y,
  auto.text,
  date.breaks,
  date.format,
  theme
) {
  slope_var <- if (slope.percent) "slope.percent" else "slope"
  lower_var <- if (slope.percent) "lower.percent" else "lower"
  upper_var <- if (slope.percent) "upper.percent" else "upper"
  units_str <- if (slope.percent) "%" else "units"

  x_type <- if (lubridate::is.Date(split.data$date)) "date" else "datetime"

  # without a group, use a single dummy group so the plot is built the same way
  has_group <- !is.null(group)
  group_var <- group %||% ".group"
  if (!has_group) {
    split.data[[group_var]] <- "all"
    res2[[group_var]] <- "all"
  }

  group_levels <- levels(as.factor(split.data[[group_var]]))
  n_groups <- length(group_levels)
  split.data[[group_var]] <- factor(split.data[[group_var]], group_levels)
  res2[[group_var]] <- factor(res2[[group_var]], group_levels)

  # trend labels are plotmath strings so that group names are formatted the
  # same way as in the legend; the group name is included so the labels don't
  # rely on colour alone
  trend_text <- paste0(
    round(res2[[slope_var]], dec.place),
    " [",
    round(res2[[lower_var]], dec.place),
    ", ",
    round(res2[[upper_var]], dec.place),
    "] ",
    slope.text %||% paste0(units_str, "/year"),
    " ",
    res2$p.stars
  )
  trend_text <- vapply(trend_text, deparse, character(1), USE.NAMES = FALSE)
  res2$.label <- if (has_group) {
    group_text <- vapply(
      as.character(res2[[group_var]]),
      .fmt_varname,
      character(1),
      auto.text = auto.text,
      USE.NAMES = FALSE
    )
    # quickText() pads its output with a trailing space
    group_text <- sub(" \"\\)$", "\")", group_text)
    paste0("paste(", group_text, ", ': ', ", trend_text, ")")
  } else {
    trend_text
  }
  # fontface is ignored by parsed labels, so embolden in plotmath
  res2$.label <- paste0("bold(", res2$.label, ")")

  # binned groups are reversed in side legends; stack labels in the same order
  reverse_key <- group_is_binned && key.position %in% c("left", "right")

  # stack trend labels within each panel, one line per group
  res2 <- dplyr::mutate(
    res2,
    .g_idx = dplyr::dense_rank(
      as.integer(.data[[group_var]]) * if (reverse_key) -1L else 1L
    ),
    .by = dplyr::all_of(type)
  )

  theGuide <- guide_openair(
    key.position,
    reverse = group_is_binned,
    ncol = key.columns,
    nrow = key.rows,
    var_text_position = FALSE
  )

  # one legend entry per group, shared by the colour, shape, size, etc. scales
  group_labels <- lapply(group_levels, \(x) {
    label_openair(x, auto_text = auto.text)
  })
  group_scale <- function(fn, values) {
    fn(
      values = rep(values, length.out = n_groups),
      breaks = group_levels,
      labels = group_labels,
      drop = FALSE,
      guide = theGuide
    )
  }

  # trend and confidence lines, drawn over the period of each group's data
  fit_data <- build_theilsen_fit(split.data, res2, c(type, group_var))

  # the data are styled as in smoothTrend(); the trend lines are bolder
  ggplot2::ggplot() +
    ggplot2::geom_line(
      data = split.data,
      mapping = ggplot2::aes(
        x = .data$date,
        y = .data$conc,
        colour = .data[[group_var]],
        linetype = .data[[group_var]],
        linewidth = ggplot2::stage(
          .data[[group_var]],
          after_scale = .data$linewidth * 1 / 2
        )
      ),
      show.legend = FALSE,
      lineend = extra.args$lineend %||% "butt",
      linejoin = extra.args$linejoin %||% "round",
      linemitre = extra.args$linemitre %||% 10,
      # NB: missing averaged values (e.g., gaps in the data) are expected
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = split.data,
      mapping = ggplot2::aes(
        x = .data$date,
        y = .data$conc,
        colour = .data[[group_var]],
        shape = .data[[group_var]],
        size = .data[[group_var]]
      ),
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(split.data, .data$imputed),
      mapping = ggplot2::aes(x = .data$date, y = .data$conc),
      # NB: `cex` is remapped to `size` by capture_dots()
      size = max(extra.args$size, na.rm = TRUE),
      shape = 21,
      fill = "grey50",
      colour = "grey20",
      show.legend = FALSE
    ) +
    {
      if (ci) {
        purrr::map(c("upper", "lower"), \(bound) {
          ggplot2::geom_line(
            data = fit_data,
            mapping = ggplot2::aes(
              x = .data$date,
              y = .data[[bound]],
              colour = .data[[group_var]]
            ),
            linewidth = trend$linewidth[2],
            linetype = trend$linetype[2],
            alpha = trend$alpha[2],
            show.legend = FALSE,
            na.rm = TRUE
          )
        })
      }
    } +
    ggplot2::geom_line(
      data = fit_data,
      mapping = ggplot2::aes(
        x = .data$date,
        y = .data$pred,
        colour = .data[[group_var]]
      ),
      linewidth = trend$linewidth[1],
      linetype = trend$linetype[1],
      alpha = trend$alpha[1],
      show.legend = FALSE,
      # NB: no trend (NA) in panels with too few data
      na.rm = TRUE
    ) +
    layer_ref(
      ref = ref.x,
      which = "x",
      type = x_type,
      other_type = "numeric",
      tz = lubridate::tz(split.data$date)
    ) +
    layer_ref(
      ref = ref.y,
      which = "y",
      type = "numeric",
      other_type = x_type,
      tz = lubridate::tz(split.data$date)
    ) +
    ggplot2::geom_text(
      data = res2,
      mapping = ggplot2::aes(
        label = .data$.label,
        colour = .data[[group_var]],
        vjust = 1 + (.data$.g_idx - 1) * 1.5
      ),
      size = lab.cex * 5,
      y = I(lab.frac),
      x = I(0.5),
      parse = TRUE,
      show.legend = FALSE
    ) +
    ggplot2::scale_colour_manual(
      values = resolve_colour_opts(cols, n_groups),
      breaks = group_levels,
      labels = group_labels,
      drop = FALSE,
      guide = theGuide
    ) +
    group_scale(ggplot2::scale_shape_manual, extra.args$shape) +
    group_scale(ggplot2::scale_size_manual, extra.args$size) +
    group_scale(ggplot2::scale_linetype_manual, extra.args$linetype) +
    group_scale(ggplot2::scale_linewidth_manual, extra.args$linewidth) +
    theme_openair(
      theme = theme,
      coord = "cartesian",
      key.position = if (has_group) key.position else "none",
      extra.args
    ) +
    get_facet(
      type,
      extra.args,
      auto.text = auto.text,
      drop = TRUE
    ) +
    scale_x_openair_date(
      date.breaks = date.breaks,
      date.format = date.format,
      type = x_type,
      limits = extra.args$xlim
    ) +
    ggplot2::scale_y_continuous(limits = extra.args$ylim) +
    labs_openair(
      extra.args,
      auto.text,
      y = pollutant,
      colour = key.title,
      shape = key.title,
      size = key.title,
      linetype = key.title,
      linewidth = key.title
    )
}
