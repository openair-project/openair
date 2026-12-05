#' Calculate nonparametric smooth trends
#'
#' Use non-parametric methods to calculate time series trends
#'
#' The [smoothTrend()] function provides a flexible way of estimating the trend
#' in the concentration of a pollutant or other variable. The data are first
#' averaged (by default, monthly means; see `avg.time` and `statistic`) from an
#' hourly (or higher resolution) or daily time series. There is the option to
#' deseasonalise monthly data if there is evidence of a seasonal cycle.
#'
#' [smoothTrend()] uses a Generalized Additive Model (GAM) fitted with
#' [mgcv::gam()] to find the most appropriate level of smoothing. The function
#' is particularly suited to situations where trends are not monotonic (see
#' discussion with [TheilSen()] for more details on this). The [smoothTrend()]
#' function is particularly useful as an exploratory technique e.g. to check
#' how linear or non-linear trends are.
#'
#' 95% confidence intervals are shown by shading (see `ci`). Bootstrap
#' estimates of the confidence intervals are also available through the
#' `simulate` option. Residual resampling is used.
#'
#' Trends can be considered in a very wide range of ways, controlled by setting
#' `type` - see examples below.
#'
#' @inheritParams timePlot
#' @inheritParams timeAverage
#'
#' @param deseason Should the data be deseasonalised first? If `TRUE` the
#'   function `stl` is used (seasonal trend decomposition using loess). This
#'   requires monthly data (`avg.time = "month"`) and more than 2 years of it;
#'   with less, a warning is given and the data are not deseasonalised. Note
#'   that if `TRUE` missing data are first imputed using a linear regression by
#'   month because `stl` cannot handle missing data. In this case the plot shows
#'   where the missing data have been imputed as a grey filled circle.
#'
#' @param statistic Statistic used for calculating the averaged (by default,
#'   monthly) values. Default is `"mean"`; any statistic accepted by
#'   [timeAverage()] can be used (e.g., `"median"`, `"max"` or `"percentile"`).
#'
#' @param percentile Percentile value(s) to use with `statistic =
#'   "percentile"`. Supplying `percentile` sets `statistic = "percentile"`
#'   automatically. Can be a vector of numbers e.g. `percentile = c(5, 50, 95)`
#'   will plot the 5th, 50th and 95th percentile values together on the same
#'   plot (only with a single `pollutant`).
#'
#' @param avg.time The period the data are averaged to before the trend is
#'   fitted. Can be any `avg.time` accepted by [timeAverage()], e.g., `"month"`
#'   (the default), `"season"` or `"year"`. Note that `deseason = TRUE`
#'   requires monthly data.
#'
#' @param simulate Should bootstrap simulations (residual resampling) be used to
#'   estimate the confidence intervals of the trend? The default is `FALSE`,
#'   which uses the standard errors of the GAM.
#'
#' @param n Number of bootstrap simulations if `simulate = TRUE`.
#'
#' @param autocor Should autocorrelation be considered in the trend uncertainty
#'   estimates? The default is `FALSE`. If `TRUE`, a block bootstrap is used,
#'   which generally increases the uncertainty of the trend estimate, sometimes
#'   by a large amount. Only used when `simulate = TRUE`.
#'
#' @param ci Should confidence intervals be plotted? The default is `TRUE`.
#'
#' @param progress Show progress bars while the data are averaged? Defaults to
#'   `TRUE`.
#'
#' @param group The grouping variable to use, if any. Setting this to a
#'   variable in the data frame fits and plots a separate trend for each group in
#'   the same panel, in different colours. If set to a variable that is a
#'   character or factor, those categories or factor levels will be used
#'   directly. If set to a numeric variable, it will split that variable in to
#'   quantiles. `group` can only be used with a single `pollutant` and
#'   `percentile`.
#'
#' @param k The basis dimension of the smooth fitted by [mgcv::gam()], which
#'   sets the maximum flexibility ("wiggliness") of the trend. By default `k` is
#'   chosen by `mgcv` (10), and the amount of smoothing within that limit is
#'   optimised automatically. Setting a lower `k` forces a smoother trend. `k`
#'   must be smaller than the number of averaged values in each panel. If a GAM
#'   cannot be fitted (e.g., too few data for `k`), a loess smooth is used
#'   instead, with a warning.
#'
#' @export
#' @return an [openair][openair-package] object. Its `data` is a list of two
#'   data frames: `data`, the averaged (and, if `deseason = TRUE`,
#'   deseasonalised) values that are plotted, with an `imputed` column flagging
#'   gap-filled values; and `fit`, the fitted trend (`pred`) and its confidence
#'   interval (`lower`, `upper`), with a `method` column recording whether a
#'   `"gam"` or `"loess"` smooth was used (or `"none"` if neither could be
#'   fitted). With `group`, both also include a column named after the `group`
#'   variable.
#' @author David Carslaw
#' @family time series and trend functions
#' @examples
#' # trend plot for nox
#' smoothTrend(mydata, pollutant = "nox")
#'
#' # trend plot by each of 8 wind sectors
#' \dontrun{
#' smoothTrend(mydata, pollutant = "o3", type = "wd", ylab = "o3 (ppb)")
#'
#' # separate trends for weekdays and weekends in the same panel
#' smoothTrend(mydata, pollutant = "nox", group = "weekend")
#'
#' # several pollutants, no plotting symbol
#' smoothTrend(mydata, pollutant = c("no2", "o3", "pm10", "pm25"), shape = NA)
#'
#' # percentiles
#' smoothTrend(mydata,
#'   pollutant = "o3", statistic = "percentile",
#'   percentile = 95
#' )
#'
#' # several percentiles with control over lines used
#' smoothTrend(mydata,
#'   pollutant = "o3", statistic = "percentile",
#'   percentile = c(5, 50, 95), linewidth = c(1, 2, 1), linetype = c(5, 1, 5)
#' )
#' }
smoothTrend <- function(
  mydata,
  pollutant = "nox",
  type = NULL,
  group = NULL,
  avg.time = "month",
  statistic = "mean",
  percentile = NULL,
  data.thresh = 0,
  deseason = FALSE,
  k = NULL,
  simulate = FALSE,
  n = 200,
  autocor = FALSE,
  ci = TRUE,
  ref.x = NULL,
  ref.y = NULL,
  cols = "brewer1",
  theme = "default",
  key.title = NULL,
  key.columns = NULL,
  key.rows = NULL,
  key.position = "bottom",
  name.pol = NULL,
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

  check_flags(deseason, simulate, autocor, auto.text, ci, progress, plot)
  check_number(k, min = 3, whole = TRUE, null = TRUE)
  check_number(n, min = 1, whole = TRUE)

  # check key.position
  key.position <- check_key_position(key.position, key)

  # default colour based on theme
  if (missing(cols)) {
    cols <- get_theme_cols(cols, theme, "qual")
  }

  check_type(type, max = 2)

  # validate group; groups take the place of pollutants in the legend, so only
  # one pollutant (and percentile) can be used with them
  if (!is.null(group)) {
    check_string(group)
    if (group %in% type) {
      cli::cli_abort(
        "{.arg group} variable {.val {group}} is also used in {.arg type}. Choose one or the other."
      )
    }
    if (length(pollutant) > 1L || length(percentile) > 1L) {
      cli::cli_abort(
        c(
          "x" = "{.arg group} can only be used with a single {.arg pollutant} and {.arg percentile}.",
          "i" = "Use {.arg type} to show several pollutants by {.val {group}} in separate panels."
        )
      )
    }
  }

  # "variable" is used internally for the pollutant names, so move a `type` or
  # `group` column of that name out of the way
  if ("variable" %in% c(type, group)) {
    mydata <- dplyr::rename(mydata, theVar = "variable")
    type[type == "variable"] <- "theVar"
    if (identical(group, "variable")) group <- "theVar"
  }

  # numeric groups are binned by cutData() so are treated as ordered in the key
  group_is_binned <- !is.null(group) && is.numeric(mydata[[group]])

  # extra.args setup
  extra.args <- capture_dots(...)

  # validation checks
  # deseasonalising treats the data as a monthly time series (frequency = 12).
  # seasonal and yearly data are left as-is with a warning (as in `TheilSen()`);
  # anything else used to crash, so error
  if (deseason && !avg.time %in% c("month", "1 month")) {
    if (avg.time %in% c("season", "year", "1 year")) {
      cli::cli_warn(
        c(
          "!" = "{.arg deseason} requires monthly data, but {.arg avg.time} is {.val {avg.time}}; the data have not been deseasonalised.",
          "i" = "Use {.code avg.time = \"month\"} to deseasonalise."
        )
      )
      deseason <- FALSE
    } else {
      cli::cli_abort(
        c(
          "x" = "{.arg deseason} requires monthly data, but {.arg avg.time} is {.val {avg.time}}.",
          "i" = "Use {.code avg.time = \"month\"} or {.code deseason = FALSE}."
        )
      )
    }
  }

  if (length(pollutant) > 1 && length(percentile) > 1) {
    cli::cli_warn(
      "You cannot choose multiple values of both {.arg percentile} and {.arg pollutant}; using {.code percentile = {percentile[1]}}."
    )
    percentile <- percentile[1]
  }

  # set stat to percentile if user provides some
  if (!is.null(percentile) && statistic != "percentile") {
    cli::cli_inform(
      "{.arg percentile} provided ({.val {percentile}}); setting {.arg statistic} to {.val percentile}."
    )
    statistic <- "percentile"
  }

  # Style controls w/ defaults
  extra.args$linetype <- extra.args$linetype %||% 1L
  extra.args$linewidth <- extra.args$linewidth %||% 1L
  extra.args$shape <- extra.args$shape %||% 1L
  extra.args$size <- extra.args$size %||% 5L

  # find time interval
  # need this because if user has a data capture threshold, need to know
  # original time interval. better to do this before conditioning
  interval <- find_time_interval(mydata$date)

  # equivalent number of days, used to refine interval for month/year
  days <- floor(as.numeric(strsplit(interval, split = " ")[[1]][1]) / 24 / 3600)

  # better interval, most common interval in a year
  interval <-
    dplyr::recode_values(
      days,
      31 ~ "month",
      c(365, 366) ~ "year",
      default = interval
    )

  # prepare data
  mydata <-
    prepare_smoothtrend_data(
      mydata,
      pollutant = pollutant,
      type = c(type, group),
      avg.time = avg.time,
      statistic = statistic,
      percentile = percentile,
      data.thresh = data.thresh,
      interval = interval,
      progress = progress,
      ...
    )

  # each group is fitted and shown as a separate "variable", as for pollutants
  if (!is.null(group)) {
    mydata$variable <- as.factor(mydata[[group]])
  }

  # set new variables
  vars <- c(type, "variable")

  # prep data for modelling
  newdata <-
    map_type(
      mydata,
      type = vars,
      fun = \(df) {
        deseason_smoothtrend_data(
          df,
          deseason = deseason,
          pollutant = pollutant
        )
      }
    )

  # fit a smooth model
  fit <-
    map_type(
      newdata,
      type = vars,
      fun = \(df) {
        fit_smoothtrend_gam(
          df,
          x = "date",
          y = "conc",
          k = k,
          ...,
          simulate = simulate,
          n.sim = n,
          autocor = autocor
        )
      }
    )

  # set fit date to be POSIXct for plotting
  class(fit$date) <- c("POSIXct", "POSIXt")
  attr(fit$date, "tzone") <- lubridate::tz(newdata$date)

  # tell the user (once) about any panels where a GAM couldn't be fitted
  warn_smoothtrend_fallback(fit, vars)

  # create a guide for both fill and colour using openair styling
  color_guide <- guide_openair(
    key.position,
    reverse = group_is_binned,
    var_text_position = FALSE,
    ncol = key.columns,
    nrow = key.rows
  )

  # groups are fitted as the "variable"; also name them after `group`
  if (!is.null(group)) {
    newdata[[group]] <- newdata$variable
    fit[[group]] <- fit$variable
  }

  # one legend entry per pollutant, shared by the colour, shape, size, etc. scales
  pol_levels <- levels(newdata$variable)
  n_pol <- length(pol_levels)
  # (named by level, as ggplot2 matches named labels to the breaks by name)
  pol_labels <- stats::setNames(
    quicktext_labels(name.pol %||% pol_levels, auto_text = auto.text),
    pol_levels
  )

  # create plot
  thePlot <-
    ggplot2::ggplot(mapping = ggplot2::aes(x = .data$date)) +
    ggplot2::geom_line(
      data = newdata,
      ggplot2::aes(
        color = .data$variable,
        linetype = .data$variable,
        linewidth = ggplot2::stage(
          .data$variable,
          after_scale = .data$linewidth * 1 / 2
        ),
        y = .data$conc
      ),
      show.legend = FALSE,
      # NB: e.g., months outside a season are NA with type = "season"
      na.rm = TRUE,
      lineend = extra.args$lineend %||% "butt",
      linejoin = extra.args$linejoin %||% "round",
      linemitre = extra.args$linemitre %||% 10
    ) +
    ggplot2::geom_point(
      data = newdata,
      ggplot2::aes(
        color = .data$variable,
        shape = .data$variable,
        size = .data$variable,
        y = .data$conc
      ),
      show.legend = n_pol > 1,
      na.rm = TRUE
    ) +
    ggplot2::geom_point(
      data = dplyr::filter(newdata, .data$imputed),
      ggplot2::aes(y = .data$conc),
      # NB: `cex` is remapped to `size` by capture_dots()
      size = max(extra.args$size, na.rm = TRUE),
      shape = 21,
      fill = "grey50",
      colour = "grey20",
      show.legend = FALSE
    ) +
    ggplot2::geom_ribbon(
      data = fit,
      ggplot2::aes(
        fill = .data$variable,
        ymax = .data$upper,
        ymin = .data$lower
      ),
      alpha = ifelse(ci, extra.args$alpha %||% 1 / 3, 0),
      show.legend = FALSE,
      na.rm = TRUE
    ) +
    ggplot2::geom_line(
      data = fit,
      ggplot2::aes(
        color = .data$variable,
        y = .data$pred,
        linewidth = .data$variable,
        linetype = .data$variable
      ),
      show.legend = FALSE,
      na.rm = TRUE,
      lineend = extra.args$lineend %||% "butt",
      linejoin = extra.args$linejoin %||% "round",
      linemitre = extra.args$linemitre %||% 10
    ) +
    layer_ref(
      ref = ref.x,
      which = "x",
      type = "datetime",
      other_type = "numeric",
      tz = lubridate::tz(newdata$date)
    ) +
    layer_ref(
      ref = ref.y,
      which = "y",
      type = "numeric",
      other_type = "datetime",
      tz = lubridate::tz(newdata$date)
    ) +
    theme_openair(
      theme = theme,
      coord = "cartesian",
      key.position,
      extra.args = extra.args
    ) +
    scale_discrete_openair(
      cols,
      breaks = pol_levels,
      labels = pol_labels,
      aesthetics = c("colour", "fill")
    ) +
    ggplot2::scale_shape_manual(
      values = rep(
        extra.args$shape,
        length.out = n_pol
      ),
      breaks = pol_levels,
      labels = pol_labels,
      drop = FALSE
    ) +
    ggplot2::scale_size_manual(
      values = rep(
        extra.args$size,
        length.out = n_pol
      ),
      breaks = pol_levels,
      labels = pol_labels,
      drop = FALSE
    ) +
    ggplot2::scale_linewidth_manual(
      values = rep(
        extra.args$linewidth,
        length.out = n_pol
      ),
      breaks = pol_levels,
      labels = pol_labels,
      drop = FALSE
    ) +
    ggplot2::scale_linetype_manual(
      values = rep(
        extra.args$linetype,
        length.out = n_pol
      ),
      breaks = pol_levels,
      labels = pol_labels,
      drop = FALSE
    ) +
    scale_x_openair_date(
      date.breaks = date.breaks,
      date.format = date.format,
      type = "datetime",
      limits = extra.args$xlim
    ) +
    ggplot2::scale_y_continuous(
      limits = extra.args$ylim
    ) +
    get_facet(
      type = type,
      extra.args = extra.args,
      auto.text = auto.text,
      drop = TRUE
    ) +
    labs_openair(
      extra.args,
      auto.text,
      y = paste(pollutant, collapse = ", "),
      colour = key.title,
      fill = key.title,
      shape = key.title,
      linetype = key.title,
      linewidth = key.title,
      size = key.title
    ) +
    ggplot2::guides(
      fill = color_guide,
      color = color_guide,
      linetype = color_guide,
      linewidth = color_guide,
      shape = color_guide,
      size = color_guide
    )

  # plot

  # return
  new_openair(
    plot = thePlot,
    data = list(data = newdata, fit = fit, subsets = c("data", "fit")),
    draw = plot
  )
}

#' Prepares smoothtrend data - check, cut, timeavg, reshape
#' @noRd
prepare_smoothtrend_data <- function(
  mydata,
  pollutant,
  type,
  avg.time,
  statistic,
  percentile,
  data.thresh,
  interval,
  progress,
  ...
) {
  # default checks
  vars <- c("date", pollutant)
  mydata <- check_prep(
    mydata,
    vars,
    type,
    require_data = TRUE,
    call = rlang::caller_env()
  ) |>
    check_data_numeric(vars = pollutant, call = rlang::caller_env())

  # cutData depending on type
  mydata <- cutData(mydata, type, ...)

  # in the case of multiple percentiles, these are assinged and treated
  # like multiple pollutants
  mydata <- tidyr::pivot_longer(
    mydata,
    cols = dplyr::all_of(pollutant),
    names_to = "variable",
    values_to = "value",
    # keep the order the pollutants were given in, rather than alphabetical
    names_transform = list(
      variable = \(x) factor(x, levels = pollutant)
    )
  )

  if (length(percentile) > 1) {
    vars <- c(type, "variable")

    prefix <- paste0(pollutant, " percentile ")

    mydata <- calcPercentile(
      mydata,
      type = vars,
      pollutant = "value",
      avg.time = avg.time,
      percentile = percentile,
      data.thresh = data.thresh,
      prefix = prefix
    )

    vars <- paste0(prefix, percentile)

    mydata <-
      tidyr::pivot_longer(
        dplyr::select(mydata, -"variable"),
        cols = dplyr::all_of(vars),
        names_to = "variable",
        values_to = "value"
      ) |>
      dplyr::arrange(.data$variable) |>
      dplyr::mutate(variable = factor(.data$variable, levels = vars))
  } else {
    mydata <- suppressWarnings(timeAverage(
      mydata,
      type = c(type, "variable"),
      avg.time = avg.time,
      percentile = percentile,
      statistic = statistic,
      data.thresh = data.thresh,
      interval = interval,
      progress = progress
    ))
  }

  # return data
  mydata
}

#' Apply deaseason, if requested
#' @noRd
deseason_smoothtrend_data <- function(mydata, deseason, pollutant) {
  # return if nothing to analyse
  if (all(is.na(mydata$value))) {
    return(data.frame(date = NA, conc = NA))
  }

  # sometimes data have long trailing NAs, so start and end at
  # first and last data
  min.idx <- min(which(!is.na(mydata[, "value"])))
  max.idx <- max(which(!is.na(mydata[, "value"])))
  mydata <- mydata[min.idx:max.idx, ]

  # these subsets may have different dates to overall
  start.year <- get_first_year(mydata$date)
  end.year <- get_last_year(mydata$date)
  start.month <- get_first_month(mydata$date)
  end.month <- get_last_month(mydata$date)

  # can't deseason less than 2 years of data
  if (deseason && nrow(mydata) <= 24) {
    cli::cli_warn(
      "{.arg deseason} needs more than 2 years of monthly data; trend fitted to data that have not been deseasonalised."
    )
    deseason <- FALSE
  }

  if (deseason) {
    myts <- stats::ts(
      mydata[["value"]],
      start = c(start.year, start.month),
      end = c(end.year, end.month),
      frequency = 12
    )

    was_na <- is.na(myts)
    if (anyNA(myts)) {
      myts <- fill_ts_gaps(myts, pollutant)
    }

    ssd <- stats::stl(myts, s.window = 11, robust = TRUE, s.degree = 1)

    deseas <- ssd$time.series[, "trend"] + ssd$time.series[, "remainder"]
    deseas <- as.vector(deseas)

    results <- data.frame(
      date = mydata$date,
      conc = as.vector(deseas),
      imputed = was_na,
      stringsAsFactors = FALSE
    )
  } else {
    results <- data.frame(
      date = mydata$date,
      conc = mydata[["value"]],
      imputed = FALSE,
      stringsAsFactors = FALSE
    )
  }

  results
}

#' Warn once about any smoothTrend panels that didn't get a GAM
#' @noRd
warn_smoothtrend_fallback <- function(fit, vars) {
  failed <- fit |>
    dplyr::filter(.data$method != "gam") |>
    dplyr::distinct(dplyr::across(dplyr::any_of(c(vars, "method"))))

  if (nrow(failed) == 0) {
    return(invisible())
  }

  panels <- failed |>
    dplyr::select(dplyr::any_of(vars)) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.character)) |>
    purrr::pmap_chr(\(...) paste(c(...), collapse = ", "))

  cli::cli_warn(
    c(
      "!" = "A GAM could not be fitted for {length(panels)} panel{?s}: {.val {panels}}.",
      "i" = "This is usually because there are too few data for the smoothing parameter {.arg k} (default 10).",
      "i" = "A loess smooth was used instead where possible (see the {.field method} column of the returned {.field fit} data)."
    )
  )
}

#' Fit a GAM for smoothTrend
#' @noRd
fit_smoothtrend_gam <- function(
  thedata,
  x = "date",
  y = "conc",
  k = k,
  ...,
  simulate = FALSE,
  n.sim = 200,
  autocor = FALSE,
  se = TRUE,
  level = 0.95,
  n = 100
) {
  ## panel function to add a smooth line to a plot
  ## Uses a GAM (mgcv) to fit smooth
  ## Optionally can plot 95% confidence intervals and run bootstrap simulations
  ## to estimate uncertainties. Simple block bootstrap is also available for correlated data

  data.orig <- thedata ## return this if all else fails

  id <- which(names(thedata) == x)
  names(thedata)[id] <- "x"
  id <- which(names(thedata) == y)
  names(thedata)[id] <- "y"

  # can only fit numeric, so convert back after fitting (keeping the timezone)
  class_x <- class(thedata$x)
  tz_x <- attr(thedata$x, "tzone")

  thedata$x <- as.numeric(thedata$x)

  # the same model is used for the fit and any bootstrap refits
  gam_formula <- if (is.null(k)) y ~ s(x) else y ~ s(x, k = k)

  tryCatch(
    {
      if (!simulate) {
        mod <- suppressWarnings(mgcv::gam(
          gam_formula,
          select = TRUE,
          data = thedata,
          ...
        ))

        xseq <- seq(
          min(thedata$x, na.rm = TRUE),
          max(thedata$x, na.rm = TRUE),
          length = n
        )

        ## for uncertainties
        std <- stats::qnorm(level / 2 + 0.5)

        pred <- stats::predict(mod, data.frame(x = xseq), se = se)

        results <- data.frame(
          date = xseq,
          pred = pred$fit,
          lower = pred$fit - std * pred$se,
          upper = pred$fit + std * pred$se
        )
      } else {
        ## simulations required

        sam.size <- nrow(thedata)

        xseq <- seq(
          min(thedata$x, na.rm = TRUE),
          max(thedata$x, na.rm = TRUE),
          length = n
        )

        boot.pred <- matrix(nrow = n, ncol = n.sim) # fix: n rows, not sam.size

        ## set up bootstrap
        block.length <- 1

        if (autocor) {
          block.length <- round(sam.size^(1 / 3))
        }
        index <- samp_boot_block(sam.size, n.sim, block.length)

        ## predict first
        mod <- mgcv::gam(gam_formula, data = thedata, ...)

        residuals <- stats::residuals(mod) ## residuals of the model

        pred.input <- stats::predict(mod, thedata)

        for (i in 1:n.sim) {
          new.data <- data.frame(
            x = thedata$x,
            y = pred.input + residuals[index[, i]]
          )

          # NB: same formula (incl. `k`) as the original fit
          mod <- mgcv::gam(gam_formula, data = new.data, ...)

          pred <- stats::predict(mod, data.frame(x = xseq))

          boot.pred[, i] <- as.vector(pred)
        }

        ## calculate percentiles
        percentiles <- apply(
          boot.pred,
          1,
          function(x) stats::quantile(x, probs = c(0.025, 0.975))
        )

        results <- as.data.frame(cbind(
          date = xseq,
          pred = rowMeans(boot.pred),
          lower = percentiles[1, ],
          upper = percentiles[2, ]
        ))
      }

      # convert class back to original
      class(results[[x]]) <- class_x
      attr(results[[x]], "tzone") <- tz_x
      results$method <- "gam"
      return(results)
    },
    error = function(e) {
      # NB: the caller warns once about any panels that fall back (see the
      # `method` column), rather than once per panel here
      if (nrow(thedata) >= 6) {
        xseq <- seq(
          min(thedata$x, na.rm = TRUE),
          max(thedata$x, na.rm = TRUE),
          length = n
        )
        mod_lo <- stats::loess(y ~ x, data = thedata)
        pred_lo <- stats::predict(
          mod_lo,
          newdata = data.frame(x = xseq),
          se = TRUE
        )
        std <- stats::qnorm(level / 2 + 0.5)
        results <- data.frame(
          tmp = xseq,
          pred = pred_lo$fit,
          lower = pred_lo$fit - std * pred_lo$se.fit,
          upper = pred_lo$fit + std * pred_lo$se.fit,
          method = "loess"
        )
      } else {
        results <- data.frame(
          tmp = thedata$x,
          pred = NA_real_,
          lower = NA_real_,
          upper = NA_real_,
          method = "none",
          stringsAsFactors = FALSE
        )
      }
      names(results)[1] <- x
      class(results[[x]]) <- class_x
      attr(results[[x]], "tzone") <- tz_x
      results
    }
  )
}
