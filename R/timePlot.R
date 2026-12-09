#' Plot time series, perhaps for multiple pollutants, grouped or in separate
#' panels
#'
#' The [timePlot()] is the basic time series plotting function in `openair`. Its
#' purpose is to make it quick and easy to plot time series for pollutants and
#' other variables. The other purpose is to plot potentially many variables
#' together in as compact a way as possible.
#'
#' The function is flexible enough to plot more than one variable at once. If
#' more than one variable is chosen it can either show all variables on
#' the same plot (with different line types) *on the same scale*, or (if `group
#' = FALSE`) each variable in its own panels with its own scale.
#'
#' The general preference is not to plot two variables on the same graph with
#' two different y-scales. It can be misleading to do so and difficult with more
#' than two variables. If there is an interest in plotting several variables
#' together that have very different scales, then it can be useful to normalise
#' the data first, which can be done by setting the `normalise` option.
#'
#' The user has fine control over the choice of colours, line width and line
#' types used. This is useful for example, to emphasise a particular variable
#' with a specific line type/colour/width.
#'
#' [timePlot()] works very well with [selectByDate()], which is used for
#' selecting particular date ranges quickly and easily. See examples below.
#'
#' @inheritParams shared_openair_params
#' @inheritParams timeAverage
#'
#' @param mydata A data frame of time series. Must include a `date` field and at
#'   least one variable to plot.
#'
#' @param pollutant Name of variable to plot. Two or more pollutants can be
#'   plotted, in which case a form like `pollutant = c("nox", "co")` should be
#'   used.
#'
#' @param group Controls how multiple lines/series are grouped. Three options
#'   are available:
#'
#'   - `FALSE` (default): each pollutant is plotted in its own panel with its
#'   own scale.
#'   - `TRUE`: all pollutants are plotted together on the same panel and scale,
#'   coloured by pollutant name.
#'   - A character string giving the name of a column in `mydata` (e.g.
#'   `group = "site"` or `group = "pollutant"`): lines are coloured by the
#'   values in that column. With a single `pollutant` all groups appear in one
#'   panel; with multiple `pollutant`s each pollutant gets its own panel and
#'   lines within each panel are coloured by the group column. This is
#'   particularly useful for long-format data where multiple species are stored
#'   in one column.
#'
#' @param stack If `TRUE` the time series will be stacked by year. This option
#'   can be useful if there are several years worth of data making it difficult
#'   to see much detail when plotted on a single plot. The returned data keep
#'   their real dates, with a `year` column for the panels.
#'
#' @param normalise Should variables be normalised? The default, `NULL`, is not
#'   to normalise the data. `normalise` can be either `"mean"` or a date. If
#'   `normalise = "mean"` then each time series is divided by its mean value. If
#'   a date is chosen, then values at that date are set to 100 and the rest of
#'   the data scaled accordingly. The date can be a `Date`, a `POSIXct`, or a
#'   string, e.g., `"1998-01-01"` or `"1/1/1998"` (dd/mm/yyyy), and is read in
#'   the time zone of the data. Each series (i.e., each pollutant, `type` panel
#'   and `group`) is normalised separately; if a series has no data near the
#'   date, its nearest value is used, with a warning. Choosing a date (say at
#'   the beginning of a time series) is very useful for showing how trends
#'   diverge over time. Setting `group = TRUE` is often useful too to show all
#'   time series together in one panel.
#'
#' @param percentile The percentile level in percent used when `statistic =
#'   "percentile"` and when aggregating the data with `avg.time`. More than one
#'   percentile level can be given for a single `pollutant`, e.g., `percentile
#'   = c(50, 95)`. Not used if `avg.time = "default"`.
#'
#' @param date.pad Should missing data be padded-out? This is useful where a
#'   data frame consists of two or more "chunks" of data with time gaps between
#'   them. By setting `date.pad = TRUE` the time gaps between the chunks are
#'   shown properly, rather than with a line connecting each chunk. For
#'   irregular data, set to `FALSE`. Data are padded separately for each `type`
#'   and, if it is a column in the data, each `group`.
#'
#' @param step If `TRUE`, will create a "stairstep" plot which more clearly
#'   highlights where changes occur. This is likely most useful for low
#'   resolution data or for multi-day measurement techniques (e.g., diffusion
#'   tubes). Can also be any of `"vh"`, `"hv"` or `"mid"`, passed to the
#'   `direction` argument of [ggplot2::geom_step()].
#'
#' @param log Should the y-axis appear on a log scale? The default is `FALSE`.
#'   If `TRUE` a well-formatted log10 scale is used. This can be useful for
#'   plotting data for several different pollutants that exist on very different
#'   scales. It is therefore useful to use `log = TRUE` together with `group =
#'   TRUE`.
#'
#' @param smooth Should a smooth line be applied to the data? The default is
#'   `FALSE`.
#'
#' @param smooth_k A whole number (at least 3) controlling the number of basis functions used in
#'   the GAM smooth. In a GAM, `k` sets the maximum degrees of freedom for the
#'   smooth term: larger values allow more flexibility and can capture finer
#'   structure in the data, while smaller values produce smoother, less wiggly
#'   fits. The default (`NULL`) lets `ggplot2` choose automatically (typically
#'   `k = 10`). Increase `k` if the smooth appears too rigid; decrease it to
#'   avoid over-fitting.
#'
#' @param ci If a smooth fit line is applied, then `ci` determines whether the
#'   95 percent confidence intervals are shown.
#'
#' @param name.pol This option can be used to give alternative names for the
#'   variables plotted. Instead of taking the column headings as names, the user
#'   can supply replacements. For example, if a column had the name "nox" and
#'   the user wanted a different description, then setting `name.pol = "nox
#'   before change"` can be used. If more than one pollutant is plotted then use
#'   `c` e.g. `name.pol = c("nox here", "o3 there")`.
#'
#' @export
#' @return an [openair][openair-package] object
#' @author David Carslaw
#' @author Jack Davison
#' @family time series and trend functions
#' @examples
#' # basic use, single pollutant
#' timePlot(mydata, pollutant = "nox")
#'
#' # two pollutants in separate panels
#' \dontrun{
#' timePlot(mydata, pollutant = c("nox", "no2"))
#'
#' # two pollutants in the same panel with the same scale
#' timePlot(mydata, pollutant = c("nox", "no2"), group = TRUE)
#'
#' # group by a column (e.g. long-format data with a 'site' column)
#' d <- rbind(
#'   cbind(mydata[, c("date", "nox")], site = "London"),
#'   cbind(transform(mydata[, c("date", "nox")], nox = nox * 1.5), site = "Manchester")
#' )
#' timePlot(d, pollutant = "nox", group = "site")
#'
#' # alternative by normalising concentrations and plotting on the same scale
#' timePlot(
#'   mydata,
#'   pollutant = c("nox", "co", "pm10", "so2"),
#'   group = TRUE,
#'   avg.time = "year",
#'   normalise = "1/1/1998",
#'   linewidth = 3,
#'   linetype = 1
#' )
#'
#' # examples of selecting by date
#'
#' # plot for nox in 1999
#' timePlot(selectByDate(mydata, year = 1999), pollutant = "nox")
#'
#' # select specific date range for two pollutants
#' timePlot(
#'   selectByDate(mydata, start = "6/8/2003", end = "13/8/2003"),
#'   pollutant = c("no2", "o3")
#' )
#'
#' # choose different line styles etc
#' timePlot(mydata, pollutant = c("nox", "no2"), linetype = 1)
#'
#' # choose different line styles etc
#' timePlot(
#'   selectByDate(mydata, year = 2004, month = 6),
#'   pollutant = c("nox", "no2"),
#'   linewidth = c(1, 2),
#'   col = "black"
#' )
#'
#' # different averaging times
#'
#' # daily mean O3
#' timePlot(mydata, pollutant = "o3", avg.time = "day")
#'
#' # daily mean O3 ensuring each day has data capture of at least 75%
#' timePlot(mydata, pollutant = "o3", avg.time = "day", data.thresh = 75)
#'
#' # 2-week average of O3 concentrations
#' timePlot(mydata, pollutant = "o3", avg.time = "2 week")
#' }
#'
timePlot <- function(
  mydata,
  pollutant = "nox",
  group = FALSE,
  stack = FALSE,
  normalise = NULL,
  avg.time = "default",
  data.thresh = 0,
  statistic = "mean",
  percentile = NA,
  date.pad = FALSE,
  type = NULL,
  cols = "brewer1",
  theme = "default",
  log = FALSE,
  step = FALSE,
  windflow = NULL,
  smooth = FALSE,
  smooth_k = NULL,
  ci = TRUE,
  ref.x = NULL,
  ref.y = NULL,
  key.columns = NULL,
  key.rows = NULL,
  key.position = "bottom",
  key.title = NULL,
  name.pol = pollutant,
  date.breaks = 7,
  date.format = NULL,
  auto.text = TRUE,
  plot = TRUE,
  key = NULL,
  ...
) {
  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # check key.position
  key.position <- check_key_position(key.position, key)

  # default colour based on theme
  if (missing(cols)) {
    cols <- get_theme_cols(cols, theme, "qual")
  }

  # Args setup
  extra.args <- capture_dots(...)

  # check if deprecated key.header / key.footer are being used
  if (uses_key_header(extra.args)) {
    key.title <- check_key_header(key.title, extra.args)
  }

  # detect if group is a column name rather than a boolean
  group_is_col <- is.character(group) && length(group) == 1

  # warning messages and other checks
  if (length(percentile) > 1 && length(pollutant) > 1) {
    cli::cli_abort(
      "Only one {.arg pollutant} allowed when considering more than one {.arg percentile}."
    )
  }

  if (stack && length(type) > 1) {
    cli::cli_abort(
      "Cannot {.arg stack} and have more than one {.arg type}."
    )
  }

  if (
    isFALSE(group) &&
      length(type) > 1 &&
      (length(pollutant) > 1 || length(percentile) > 1)
  ) {
    cli::cli_abort(
      "{.arg group} cannot be {FALSE} and have more than one {.arg type}."
    )
  }

  check_type(type, max = 2)

  if (
    !is.null(smooth_k) &&
      (!rlang::is_integerish(smooth_k, n = 1, finite = TRUE) || smooth_k < 3)
  ) {
    cli::cli_abort(
      "{.arg smooth_k} should be a whole number of at least {.val {3}}."
    )
  }

  if (!missing(statistic) && missing(avg.time)) {
    cli::cli_inform("No {.arg avg.time} specified; using {.val month}.")
    avg.time <- "month"
  }

  # `variable` and `value` are used internally once the data are made longer
  reserved <- intersect(
    c(type, if (group_is_col) group),
    c("variable", "value")
  )
  if (length(reserved) > 0L) {
    cli::cli_abort(
      c(
        "x" = "{.arg type} and {.arg group} can't use a column called {.val {reserved}}.",
        "i" = "Rename the column in {.arg mydata} first."
      )
    )
  }

  if (group_is_col) {
    if (!group %in% names(mydata) && !group %in% date_types) {
      cli::cli_abort("Column {.val {group}} not found in {.arg mydata}.")
    }
    if (group %in% type) {
      cli::cli_abort(
        "{.arg group} column {.val {group}} is also used in {.arg type}. Choose one or the other."
      )
    }
    if (length(type) > 1 && length(pollutant) > 1) {
      cli::cli_abort(
        "Cannot combine multiple {.arg pollutant}s, multiple {.arg type}s, and a {.arg group} column simultaneously."
      )
    }
  }

  # ensure windflow is a list
  windflow <- resolve_windflow_opts(windflow)

  # style controls
  extra.args$shape <- extra.args$shape %||% NA

  # check & cut data
  prepped <- prepare_timeplot_data(
    mydata = mydata,
    pollutant = pollutant,
    type = type,
    avg.time = avg.time,
    date.pad = date.pad,
    windflow = windflow,
    group = group,
    ...
  )
  mydata <- prepped$data
  type <- prepped$type

  # time average & reshape data
  mydata <- time_average_timeplot_data(
    mydata = mydata,
    pollutant = pollutant,
    type = type,
    statistic = statistic,
    avg.time = avg.time,
    data.thresh = data.thresh,
    percentile = percentile,
    windflow = windflow,
    group = group,
    ...
  )
  pollutant <- mydata$pollutant
  mydata <- mydata$data

  # NB: checked here, as `pollutant` (and so the default `name.pol`) changes
  # with more than one `percentile`
  if (length(name.pol) != length(pollutant)) {
    cli::cli_abort(
      c(
        "x" = "{.arg name.pol} must have one name for each series plotted.",
        "i" = "Expected {length(pollutant)} name{?s} ({.val {pollutant}}), not {length(name.pol)}."
      )
    )
  }

  # normalise data (if required)
  # (separately within each panel and group)
  mydata <- normalise_timeplot_data(
    mydata,
    normalise = normalise,
    by = c(type, if (group_is_col) group)
  )

  # need to group pollutants if conditioning
  if (avg.time != "default" && length(percentile) > 1L && missing(group)) {
    group <- TRUE
  }

  # default y axis label
  default_ylab <- dplyr::case_when(
    !is.null(normalise) ~
      paste("normalised", paste(name.pol, collapse = ", ")),
    .default = paste(name.pol, collapse = ", ")
  )

  # if stacking of plots by year is needed
  # (the real dates are kept, so they can be restored in the returned data)
  real_dates <- mydata$date
  if (stack || identical(type, "year")) {
    mydata$year <- as.character(lubridate::year(mydata$date))
    if (is.null(extra.args$nrow) && is.null(extra.args$ncol)) {
      extra.args$ncol <- 1
      extra.args$nrow <- length(unique(mydata$year))
    }
    # use clock times in UTC, so no times are lost to daylight saving changes,
    # and a leap year, so that 29 February isn't lost
    if (lubridate::is.POSIXct(mydata$date)) {
      mydata$date <- lubridate::force_tz(mydata$date, "UTC")
    }
    lubridate::year(mydata$date) <- 2000L
    date.format <- date.format %||% "%b"
  }

  # make sure order is correct
  mydata$variable <- factor(
    mydata$variable,
    levels = pollutant,
    labels = name.pol
  )

  # x-axis scale type
  x_type <- if (lubridate::is.Date(mydata$date)) "date" else "datetime"

  # number of distinct pollutants (for faceting)
  npol <- length(unique(mydata$variable))

  # when a single pollutant is plotted with type conditioning, colour by the
  # type column so each facet gets a distinct colour
  colour_by_type <- !group_is_col &&
    !isTRUE(group) &&
    npol == 1 &&
    !is.null(type)
  type_colour_col <- if (colour_by_type) {
    type[1L]
  } else {
    NULL
  }

  # number of groups used for colour/linetype/linewidth aesthetics
  if (group_is_col) {
    group_levels <- unique(as.character(mydata[[group]]))
    mydata[[group]] <- factor(mydata[[group]], levels = group_levels)
    n_groups <- length(group_levels)
  } else if (colour_by_type) {
    n_groups <- length(unique(mydata[[type_colour_col]]))
  } else {
    n_groups <- npol
  }

  extra.args$linetype <- rep(extra.args$linetype %||% 1, length.out = n_groups)
  extra.args$linewidth <- rep(
    extra.args$linewidth %||% 0.5,
    length.out = n_groups
  )

  use_shape <- !all(is.na(extra.args$shape))
  if (use_shape) {
    extra.args$shape <- rep(extra.args$shape, length.out = n_groups)
  }

  # stack vertically
  if (
    is.null(extra.args$nrow) &&
      is.null(extra.args$ncol) &&
      !isTRUE(group) &&
      !stack &&
      is.null(type)
  ) {
    extra.args$ncol <- 1L
    extra.args$nrow <- npol
  }

  # deal with type
  # when group is a string, !isTRUE(group) is TRUE, so multiple pollutants
  # still get their own panels (coloured by the group column within each)
  if (!isTRUE(group) && npol > 1) {
    type <- c(type, "variable")
  }

  if (stack) {
    type <- c(type, "year")
  }


  # no legend for a single series, but keep the legend area if the windflow
  # legend needs it
  theGuide <- if (n_groups == 1) {
    "none"
  } else {
    guide_openair(
      key.position,
      var_text_position = FALSE,
      ncol = key.columns,
      nrow = key.rows
    )
  }
  show_key <- n_groups > 1 || isTRUE(windflow$legend)

  # aesthetic column: group column name when group is a string, the type column
  # when colouring by type (single pollutant + conditioning), else "variable"
  aes_col <- if (group_is_col) {
    group
  } else if (colour_by_type) {
    type_colour_col
  } else {
    "variable"
  }
  # legend title
  if (missing(key.title)) {
    legend_title <-
      if (group_is_col) {
        group
      } else if (colour_by_type) {
        type_colour_col
      } else {
        NULL
      }
  } else {
    legend_title <- key.title
  }

  if (rlang::is_logical(step)) {
    use_step <- step
    step_direction <- "hv"
  } else {
    use_step <- TRUE
    step_direction <- rlang::arg_match(step, c("hv", "vh", "mid"))
  }

  if (use_step) {
    geom <- function(...) ggplot2::geom_step(..., direction = step_direction)
  } else {
    geom <- ggplot2::geom_line
  }

  # built plot
  thePlot <-
    ggplot2::ggplot(
      mydata,
      ggplot2::aes(
        x = .data$date,
        y = .data$value,
        color = .data[[aes_col]],
        fill = .data[[aes_col]],
        linetype = .data[[aes_col]]
      )
    ) +
    geom(
      ggplot2::aes(linewidth = .data[[aes_col]]),
      lineend = extra.args$lineend %||% "butt",
      linejoin = extra.args$linejoin %||% "round",
      linemitre = extra.args$linemitre %||% 10,
      # keep out of the windflow legend
      show.legend = c(
        colour = TRUE,
        fill = TRUE,
        linetype = TRUE,
        linewidth = TRUE,
        ws = FALSE
      )
    ) +
    {
      if (use_shape) {
        ggplot2::geom_point(ggplot2::aes(shape = .data[[aes_col]]))
      }
    } +
    layer_ref(
      ref = ref.x,
      which = "x",
      type = x_type,
      other_type = "numeric",
      tz = lubridate::tz(mydata$date)
    ) +
    layer_ref(
      ref = ref.y,
      which = "y",
      type = "numeric",
      other_type = x_type,
      tz = lubridate::tz(mydata$date)
    ) +
    theme_openair(
      theme = theme,
      coord = "cartesian",
      key.position = if (show_key) key.position else "none",
      extra.args = extra.args
    ) +
    labs_openair(
      extra.args,
      auto.text,
      y = default_ylab,
      fill = legend_title,
      colour = legend_title,
      linetype = legend_title,
      linewidth = legend_title,
      shape = if (use_shape) legend_title
    ) +
    get_facet(
      type,
      extra.args,
      auto.text = auto.text,
      drop = FALSE,
      wd.res = extra.args$wd.res %||% 8
    ) +
    ggplot2::coord_cartesian(
      xlim = extra.args$xlim,
      ylim = extra.args$ylim
    ) +
    scale_x_openair_date(
      date.breaks = date.breaks,
      date.format = date.format,
      type = x_type
    ) +
    ggplot2::scale_y_continuous(
      expand = if (is.null(extra.args$ylim)) {
        ggplot2::expansion(mult = c(0.1, 0.1))
      } else {
        ggplot2::expansion()
      },
      transform = ifelse(log, "log10", "identity")
    ) +
    scale_discrete_openair(
      cols,
      labels = \(x) label_openair(x, auto_text = auto.text),
      aesthetics = c("fill", "colour")
    ) +
    ggplot2::scale_linetype_manual(
      values = extra.args$linetype,
      drop = FALSE,
      label = \(x) label_openair(x, auto_text = auto.text)
    ) +
    ggplot2::scale_linewidth_manual(
      values = extra.args$linewidth,
      drop = FALSE,
      label = \(x) label_openair(x, auto_text = auto.text)
    ) +
    {
      if (use_shape) {
        ggplot2::scale_shape_manual(
          values = extra.args$shape,
          drop = FALSE,
          label = \(x) label_openair(x, auto_text = auto.text)
        )
      }
    } +
    ggplot2::guides(
      fill = theGuide,
      color = theGuide,
      linetype = theGuide,
      linewidth = theGuide,
      shape = if (use_shape) theGuide else "none"
    )

  if (stack) {
    thePlot <-
      thePlot +
      ggplot2::theme(
        panel.spacing.y = ggplot2::unit(0, "cm")
      )
  }

  if (smooth) {
    smooth_formula <- if (!is.null(smooth_k)) {
      stats::as.formula(paste0("y ~ s(x, k = ", smooth_k, ")"))
    } else {
      y ~ s(x)
    }
    thePlot <- thePlot +
      ggplot2::stat_smooth(method = "gam", formula = smooth_formula, se = ci)
  }

  if (windflow$windflow) {
    thePlot <-
      thePlot +
      layer_windflow_opts(
        data = NULL,
        windflow_opts = windflow,
        auto.text = auto.text
      )
  }

  # return the real dates, not those shifted into one year for stacking
  mydata$date <- real_dates

  new_openair(
    plot = thePlot,
    data = mydata,
    draw = plot
  )
}

#' Prepare data for the timeplot function
#' @noRd
prepare_timeplot_data <- function(
  mydata,
  pollutant,
  type,
  avg.time,
  date.pad,
  windflow,
  group = FALSE,
  ...
) {
  # determine necessary variables
  vars <- c("date", pollutant)
  if (windflow$windflow) {
    vars <- unique(c(vars, "wd", "ws"))
  }
  if (is.character(group)) {
    if (!group %in% date_types) {
      vars <- unique(c(vars, group))
    }
  }

  # standard data checks
  mydata <- check_prep(
    mydata,
    vars,
    type,
    require_data = TRUE,
    call = rlang::caller_env()
  ) |>
    check_numeric(
      vars = setdiff(vars, c("date", group)),
      call = rlang::caller_env()
    )

  # pad out any missing date/times so that line don't extend between areas of missing data
  # (separately for each group, if `group` is a column in the data)
  if (date.pad) {
    pad_type <- type
    if (is.character(group) && group %in% names(mydata)) {
      pad_type <- c(pad_type, group)
    }
    mydata <- datePad(mydata, type = pad_type)
  }

  # cut data
  names <- type
  # NB: guard against NULL `type`, which would become `character(0)`
  if (windflow$windflow && !is.null(type)) {
    names[names == "ws"] <- "ws_type"
    names[names == "wd"] <- "wd_type"
  }
  mydata <- cutData(mydata, type, names = names, ...)

  # ensure date groups are cut before duplicate checking
  if (is.character(group) && !group %in% names(mydata)) {
    mydata <- cutData(mydata, group, ...)
  }

  # check for duplicates - can't really have duplicate data in a timeplot
  # when group is a column, duplicate check must also split by that column
  if (avg.time == "default") {
    check_type <- if (is.character(group)) c(type, group) else type
    check_duplicate_rows(mydata, check_type, fn = cli::cli_abort)
  }

  # return data
  return(list(data = mydata, type = names))
}

#' timeAverage and reshape timeplot data
#' @noRd
time_average_timeplot_data <- function(
  mydata,
  pollutant,
  type,
  statistic,
  avg.time,
  data.thresh,
  percentile,
  windflow,
  group = FALSE,
  ...
) {
  # when group is a column name, average within each group separately
  avg_type <- if (is.character(group)) c(type, group) else type

  # average the data if necessary (default does nothing)
  if (avg.time != "default") {
    # deal with multiple percentile values

    if (length(percentile) > 1) {
      prefix <- paste(pollutant, "percentile ")

      mydata <-
        calcPercentile(
          mydata,
          type = avg_type,
          pollutant = pollutant,
          avg.time = avg.time,
          data.thresh = data.thresh,
          percentile = percentile,
          prefix = prefix,
          ...
        )

      pollutant <- paste0(prefix, percentile)
    } else {
      mydata <- timeAverage(
        mydata,
        pollutant = pollutant,
        type = avg_type,
        statistic = statistic,
        avg.time = avg.time,
        data.thresh = data.thresh,
        percentile = percentile,
        ...
      )
    }
  }


  # need to flag if ws/wd are being plotted *and* used for windflow
  flag_wind_pollutant <- windflow$windflow &&
    ("ws" %in% c(type, pollutant) || "wd" %in% c(type, pollutant))

  # retain ws/wd if needed later
  if (flag_wind_pollutant) {
    # only select what is being pivoted, as it will need joining back on
    met_vars <- c("ws", "wd")
    met_vars <- met_vars[met_vars %in% pollutant]
    # join keys must include type/group columns, else rows are duplicated
    met_keys <- intersect(c("date", avg_type), names(mydata))
    met_data <- dplyr::select(mydata, dplyr::all_of(c(met_keys, met_vars)))
  }

  # reshape
  mydata <-
    tidyr::pivot_longer(
      mydata,
      cols = dplyr::all_of(pollutant),
      names_to = "variable",
      values_to = "value"
    )

  # bind on ws/wd if needed for windflow
  if (flag_wind_pollutant) {
    mydata <- dplyr::left_join(
      mydata,
      met_data,
      by = met_keys
    ) |>
      dplyr::relocate(dplyr::any_of(c("ws", "wd")), .after = "date")
  }

  # need to return pollutant as it can change
  return(list(
    data = mydata,
    pollutant = pollutant
  ))
}

#' Apply normalisation to timeplot data
#' @noRd
normalise_timeplot_data <-
  function(mydata, normalise, by = NULL, call = rlang::caller_env()) {
    by <- c("variable", by)

    # preserve order of pollutants
    mydata <- dplyr::mutate(
      mydata,
      variable = factor(.data$variable, levels = unique(.data$variable))
    )

    # if normalise isn't given, just return the data
    if (is.null(normalise)) {
      return(mydata)
    }

    # handle normalisation
    if (identical(normalise, "mean")) {
      ref_values <-
        dplyr::summarise(
          mydata,
          ref_value = mean(.data$value, na.rm = TRUE),
          .by = dplyr::all_of(by)
        )

      warn_zero_reference(ref_values, by, call = call)

      mydata <-
        dplyr::left_join(mydata, ref_values, by = by) |>
        dplyr::mutate(value = .data$value / .data$ref_value) |>
        dplyr::select(-"ref_value")
    } else {
      # read the date in the time zone of the data
      target_date <- rlang::try_fetch(
        as_strict_datetime(
          normalise,
          formats = date_formats,
          tz = lubridate::tz(mydata$date),
          arg = "normalise",
          call = call
        ),
        error = function(cnd) {
          cli::cli_abort(
            c(
              "x" = "{.arg normalise} option not recognised.",
              "i" = "{.arg normalise} must be {.val mean} or a date, e.g., {.val 1998-01-01} or {.val 1/1/1998}."
            ),
            parent = cnd,
            call = call
          )
        }
      )

      # find the nearest value to the date in each series, and the typical
      # time step between values (works for both Date and POSIXct)
      as_secs <- function(x) as.numeric(lubridate::as_datetime(x))
      ref_values <-
        dplyr::filter(mydata, !is.na(.data$value)) |>
        dplyr::mutate(
          dist = abs(as_secs(.data$date) - as_secs(target_date)),
          step = stats::median(diff(sort(unique(as_secs(.data$date))))),
          .by = dplyr::all_of(by)
        ) |>
        dplyr::slice_min(
          .data$dist,
          n = 1L,
          with_ties = FALSE,
          by = dplyr::all_of(by)
        ) |>
        dplyr::select(
          dplyr::all_of(by),
          "ref_value" = "value",
          "dist",
          "step"
        )

      # warn if the nearest value isn't close to the date
      far <- dplyr::filter(ref_values, .data$dist > .data$step)
      if (nrow(far) > 0L) {
        cli::cli_warn(
          c(
            "!" = "No data near {.arg normalise} date {.val {format(target_date)}} for {.val {label_series(far, by)}}.",
            "i" = "Using the nearest value instead, which is more than one time step away."
          ),
          call = call
        )
      }

      warn_zero_reference(ref_values, by, call = call)

      # scale value to 100 at specific date
      mydata <-
        dplyr::left_join(
          mydata,
          dplyr::select(ref_values, -"dist", -"step"),
          by = by
        ) |>
        dplyr::mutate(value = 100 * .data$value / .data$ref_value) |>
        dplyr::select(-"ref_value")
    }

    # return input data
    return(mydata)
  }

#' Warn if any series is normalised by zero
#' @noRd
warn_zero_reference <- function(ref_values, by, call = rlang::caller_env()) {
  zero <- dplyr::filter(ref_values, .data$ref_value == 0)
  if (nrow(zero) > 0L) {
    cli::cli_warn(
      c(
        "!" = "Normalising by zero for {.val {label_series(zero, by)}}.",
        "i" = "These series will have infinite or missing values."
      ),
      call = call
    )
  }
}

#' Label series by their pollutant and grouping columns, e.g., "nox, site A"
#' @noRd
label_series <- function(data, by) {
  tidyr::unite(data, ".label", dplyr::all_of(by), sep = ", ")$.label
}
