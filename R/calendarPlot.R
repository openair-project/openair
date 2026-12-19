#' Plot time series values in a conventional calendar format
#'
#' This function will plot data by month laid out in a conventional calendar
#' format. The main purpose is to help rapidly visualise potentially complex
#' data in a familiar way. Users can also choose to show daily mean wind vectors
#' if wind speed and direction are available.
#'
#' [calendarPlot()] will plot data in a conventional calendar format, i.e., by
#' month and day of the week. Daily statistics are calculated using
#' [timeAverage()], which by default will calculate the daily mean
#' concentration.
#'
#' If wind direction is available it is then possible to plot the wind direction
#' vector on each day. This is very useful for getting a feel for the
#' meteorological conditions that affect pollutant concentrations. Note that if
#' hourly or higher time resolution are supplied, then [calendarPlot()] will
#' calculate daily averages using [timeAverage()], which ensures that wind
#' directions are vector-averaged.
#'
#' If wind speed is also available, then using the `windflow` option will plot
#' the wind vectors whose length is scaled to the wind speed. Thus information
#' on the daily mean wind speed and direction are available.
#'
#' It is also possible to plot categorical scales. This is useful where, for
#' example, an air quality index defines concentrations as bands, e.g., "good",
#' "poor". In these cases users must supply `labels` and corresponding `breaks`.
#'
#' Note that it is possible to pre-calculate concentrations in some way before
#' passing the data to [calendarPlot()]. For example [rollingMean()] could be
#' used to calculate rolling 8-hour mean concentrations. The data can then be
#' passed to [calendarPlot()] and `statistic = "max"` chosen, which will plot
#' maximum daily 8-hour mean concentrations.
#'
#' @inheritParams shared_openair_params
#' @inheritParams timePlot
#'
#' @param pollutant Mandatory. A pollutant name corresponding to a variable in a
#'   data frame should be supplied e.g. `pollutant = "nox"`.
#'
#' @param year Year to plot e.g. `year = 2003`. If not supplied and `mydata`
#'   contains more than one year, the earliest year of the data will be
#'   automatically selected. Manually setting `year` to `NULL` will use all
#'   available years.
#'
#' @param month If only certain months are required. To only plot certain months
#'   use the `month` option where month is a numeric 1:12 e.g. `month = c(1,
#'   12)` to only plot January and December.
#'
#' @param annotate This option controls what appears on each day of the
#'   calendar. Can be:
#'   - `"date"` --- shows day of the month
#'   - `"value"` --- shows the daily value of `statistic`
#'   - `"none"` --- shows no label
#'
#'   Labels can't be shown alongside wind vectors, so `annotate` is ignored
#'   (with a warning, if set) when `windflow` is used.
#'
#' @param type `type` determines how the data are split, i.e., conditioned, and
#'   then plotted. Usually only one type can be used with this function, as one
#'   faceting 'direction' is reserved by the month of the year. If a single
#'   `type` is given, its levels will form the columns of the resulting grid,
#'   with the months as rows. Alternatively, `c("month", type)` can be specified
#'   to swap these, so the months form the columns and `type` the rows.
#'
#'   If only one month is plotted (e.g., selected using `month` and `year`), the
#'   month is shown as the plot title rather than a facet. A single `type` is
#'   then wrapped (with `"wd"` laid out like a compass), and two types can be
#'   given, such as `c("site", "weekend")`, the first forming the columns and
#'   the second the rows.
#'
#'   `type = "year"` is a special case for [calendarPlot()] and will
#'   automatically prevent a single year from being selected (unless specified
#'   using the `year` argument) and set `show.year` to `FALSE`.
#'
#' @param statistic Statistic passed to [timeAverage()]. Note that if `statistic
#'   %in% c("max", "min")` and `windflow` is used, the hour corresponding to
#'   the maximum/minimum concentration of `pollutant` is used to provide the
#'   associated `ws` and `wd`, and not the maximum/minimum daily `ws` or `wd`.
#'
#' @param percentile The percentile level (0-100) used when `statistic =
#'   "percentile"`. Defaults to `95`.
#'
#' @param lim A threshold value to help differentiate values above and below
#'   `lim`. It is used when `annotate = "value"`. See `col.lim`, `font.lim` and
#'   `cex.lim` for control over the labels used.
#'
#' @param col.lim For the annotation of concentration labels on each day. The
#'   first sets the colour of the text below `lim` and the second sets the
#'   colour of the text above `lim`.
#'
#' @param col.na Colour to be used to show missing data.
#'
#' @param font.lim For the annotation of concentration labels on each day. The
#'   first sets the font of the text below `lim` and the second sets the font of
#'   the text above `lim`. Note that font = 1 is normal text and font = 2 is
#'   bold text.
#'
#' @param cex.lim For the annotation of concentration labels on each day. The
#'   first sets the size of the text below `lim` and the second sets the size of
#'   the text above `lim`.
#'
#' @param cex.date The base size of the annotation text for the date.
#'
#' @param digits The number of digits used to display concentration values when
#'   `annotate = "value"`.
#'
#' @param w.shift Controls the order of the days of the week. By default the
#'   plot shows Saturday first (`w.shift = 0`). To change this so that it starts
#'   on a Monday for example, set `w.shift = 2`, and so on.
#'
#' @param w.abbr.len The default (`1`) abbreviates the days of the week to a
#'   single letter (e.g., in English, S/S/M/T/W/T/F). `w.abbr.len` defines the
#'   number of letters to abbreviate until. For example, `w.abbr.len = 3` will
#'   abbreviate "Monday" to "Mon".
#'
#' @param remove.empty Should months with no data present be removed? Default is
#'   `TRUE`. If `FALSE`, every month from the first to the last year of the
#'   data is shown (or only those in `month`, if given), including months with
#'   no data at all. For example, `year = c(2001, 2003)` also shows every month
#'   of 2002.
#'
#' @param show.year If only a single year is being plotted, should the calendar
#'   labels include the year label? `TRUE` creates labels like "January-2000",
#'   `FALSE` labels just as "January". If multiple years of data are detected,
#'   this option is forced to be `TRUE`.
#'
#' @export
#' @return an [openair][openair-package] object
#' @author David Carslaw
#' @family time series and trend functions
#' @examples
#' # basic plot
#' calendarPlot(mydata, pollutant = "o3", year = 2003)
#'
#' # show wind vectors
#' calendarPlot(mydata, pollutant = "o3", year = 2003, windflow = TRUE)
#' \dontrun{
#' # show wind vectors scaled by wind speed and different colours
#' calendarPlot(
#'   mydata,
#'   pollutant = "o3",
#'   year = 2003,
#'   windflow = TRUE,
#'   cols = "heat"
#' )
#'
#' # show only specific months with selectByDate
#' calendarPlot(
#'   selectByDate(mydata, month = c(3, 6, 10), year = 2003),
#'   pollutant = "o3",
#'   year = 2003,
#'   windflow = TRUE,
#'   cols = "heat"
#' )
#'
#' # categorical scale example
#' calendarPlot(
#'   mydata,
#'   pollutant = "no2",
#'   breaks = breakOpts(
#'     c(0, 50, 100, 150, 1000),
#'     labels = c("Very low", "Low", "High", "Very High")
#'   ),
#'   cols = c("lightblue", "green", "yellow", "red"),
#'   statistic = "max"
#' )
#'
#' # UK daily air quality index
#' pm10.breaks <- c(0, 17, 34, 50, 59, 67, 75, 84, 92, 100, 1000)
#' calendarPlot(
#'   mydata,
#'   "pm10",
#'   year = 1999,
#'   breaks = breakOpts(
#'     pm10.breaks,
#'     labels = c(1:10)
#'   ),
#'   cols = "daqi",
#'   statistic = "mean",
#'   key.title = "PM10 DAQI"
#' )
#' }
calendarPlot <-
  function(
    mydata,
    pollutant = "nox",
    year = NULL,
    month = NULL,
    type = "month",
    statistic = "mean",
    data.thresh = 0,
    percentile = 95,
    annotate = "date",
    windflow = NULL,
    cols = "heat",
    theme = "default",
    limits = NULL,
    breaks = NULL,
    trans = FALSE,
    lim = NULL,
    col.lim = c("grey30", "black"),
    col.na = "white",
    font.lim = c(1, 2),
    cex.lim = c(0.6, 0.9),
    cex.date = 0.6,
    digits = 0,
    w.shift = 0,
    w.abbr.len = 1,
    remove.empty = TRUE,
    show.year = TRUE,
    key.title = paste(statistic, pollutant, sep = " "),
    key.columns = NULL,
    key.rows = NULL,
    key.position = "right",
    auto.text = TRUE,
    plot = TRUE,
    key = NULL,
    ...
  ) {
    # record before `annotate` is reassigned, which makes missing() FALSE
    annotate_set <- !missing(annotate)

    # correct use of annotate
    if (annotate %in% c("ws", "wd")) {
      lifecycle::deprecate_warn(
        "3.0.0",
        I(
          '`calendarPlot(annotate = "ws")` and `calendarPlot(annotate = "wd")`'
        ),
        "calendarPlot(windflow)",
        details = "Setting `windflow = TRUE`."
      )
      annotate <- "none"
      windflow <- windflowOpts(range = c(0.01, 0.5), linewidth = 0.75)
    }

    check_type(type, max = 2)

    # "month" is always used to build the calendars, so only matters for the
    # layout: c("month", type) puts the months in the columns, otherwise they
    # form the rows. The layout is worked out by calendar_facets()
    months_as_cols <- length(type) == 2L && identical(type[1], "month")
    type <- normalise_type(setdiff(type, "month"))

    annotate <- rlang::arg_match(annotate, c("date", "value", "none"))

    # resolve windflow
    windflow <- resolve_windflow_opts(
      windflow,
      range = c(0.01, 0.5),
      linewidth = 0.75
    )
    # can't annotate with windflow
    if (windflow$windflow) {
      if (annotate_set && annotate != "none") {
        cli::cli_warn(c(
          "!" = "{.arg annotate} can't be used with {.arg windflow}, so {.code annotate = {.val {annotate}}} has been ignored.",
          "i" = "Set {.arg windflow} to {.val {FALSE}} to show labels."
        ))
      }
      annotate <- "none"
    }

    # check key.position
    key.position <- check_key_position(key.position, key)

    # default colour based on theme
    if (missing(cols)) {
      cols <- get_theme_cols(cols, theme, "seq")
    }
    if (missing(col.na)) {
      col.na <- get_theme_col_na(col.na, theme)
    }

    # check w.shift
    if (
      !rlang::is_integerish(w.shift, n = 1, finite = TRUE) ||
        w.shift < 0 ||
        w.shift > 6
    ) {
      cli::cli_abort(
        "{.arg w.shift} should be a whole number between {.val {0}} and {.val {6}}."
      )
    }

    # default key title, e.g. "95th percentile o3"
    if (missing(key.title) && statistic == "percentile") {
      key.title <- paste(ordinal(percentile), "percentile", pollutant)
    }

    # extra args
    extra.args <- capture_dots(...)

    # if no axes set, use all_x for a nice default
    extra.args$axes <- extra.args$axes %||% "all_x"

    # resolve breaks
    break_opts <- resolve_break_opts(breaks, extra.args)

    # check if key.header / key.footer are being used
    key.title <- check_key_header(key.title, extra.args)

    if ("col.arrow" %in% names(extra.args)) {
      lifecycle::deprecate_warn(
        "3.0.0",
        "calendarPlot(col.arrow)",
        "calendarPlot(windflow)",
        details = "Use `windflow = windflowOpts(colour = ...)` to set the colour of the windflow arrows."
      )
      windflow$colour <- extra.args$col.arrow
      extra.args$col.arrow <- NULL
    }

    # check a single year
    if (missing(year) && !"year" %in% type) {
      unique_years <- unique(stats::na.omit(lubridate::year(mydata$date)))
      if (length(unique_years) > 1) {
        year <- min(unique_years)
        cli::cli_warn(
          c(
            "!" = "Multiple years of data detected. Setting {.arg year} to {year}.",
            "i" = "Set {.arg year} in {.fun openair::calendarPlot} to select a different or multiple years."
          )
        )
      }
    }

    # if type is year, don't show years
    if ("year" %in% type) {
      show.year <- FALSE
    }

    # filter and check data
    mydata <- prepare_calendar_data(
      mydata,
      year = year,
      month = month,
      pollutant = pollutant,
      type = type,
      windflow = windflow,
      ...
    )

    # need to rename type "wd" to retain the "wd" col
    if ("wd" %in% type) {
      type[type == "wd"] <- "wd_cuts"
    }

    # every day of every year in the data - to be bound later. Whole years are
    # used so that `remove.empty = FALSE` shows all twelve months; empty months
    # are otherwise dropped below
    date_range <- range(lubridate::as_date(mydata$date), na.rm = TRUE)
    all_dates <- seq(
      lubridate::make_date(lubridate::year(date_range[1]), 1, 1),
      lubridate::make_date(lubridate::year(date_range[2]), 12, 31),
      by = "day"
    )

    # if statistic is max/min we want the corresponding ws/wd for the pollutant,
    # not simply the max ws/wd
    if (statistic %in% c("max", "min")) {
      if (statistic == "max") {
        which.fun <- which.max
      } else if (statistic == "min") {
        which.fun <- which.min
      }

      # max ws/wd for hour with max pollutant value
      maxes <- mydata |>
        dplyr::mutate(date = lubridate::as_date(.data$date)) |>
        dplyr::slice(
          which.fun(.data[[pollutant]]),
          .by = dplyr::all_of(c("date", type))
        )

      # averaged data, make sure Date format (max returns POSIXct)
      mydata <- timeAverage(
        mydata,
        "day",
        type = type,
        statistic = statistic,
        data.thresh = data.thresh,
        ...
      ) |>
        dplyr::mutate(date = lubridate::as_date(.data$date))

      # replace with parallel max
      mydata <- dplyr::left_join(
        dplyr::select(mydata, !dplyr::any_of(c("ws", "wd"))),
        dplyr::select(maxes, !dplyr::any_of(pollutant)),
        by = c("date", type)
      )
    } else {
      # calculate daily means
      mydata <- timeAverage(
        mydata,
        "day",
        type = type,
        statistic = statistic,
        data.thresh = data.thresh,
        percentile = percentile,
        ...
      )

      mydata$date <- lubridate::as_date(mydata$date)
    }

    # make sure all days are available, for every level of `type` (if any);
    # "year" follows from the date, so isn't crossed with every date
    all_rows <- data.frame(date = all_dates)
    if ("year" %in% type) {
      all_rows <- cutData(all_rows, "year")
    }
    cross_type <- setdiff(type, "year")
    if (length(cross_type) > 0L) {
      all_rows <- tidyr::crossing(
        all_rows,
        dplyr::distinct(mydata, dplyr::across(dplyr::all_of(cross_type)))
      )
    }
    mydata <- dplyr::left_join(all_rows, mydata, by = c("date", type))

    # split by year-month, and set 'type' to this
    if (show.year) {
      mydata <- dplyr::mutate(
        mydata,
        cuts = format(.data$date, "%B-%Y"),
        cuts = ordered(.data$cuts, levels = unique(.data$cuts))
      )
    } else {
      # cut just by month - although check duplicate years
      mydata <- dplyr::mutate(
        mydata,
        cuts = format(.data$date, "%B"),
        years = format(.data$date, "%Y"),
        cuts = ordered(.data$cuts, levels = unique(.data$cuts))
      )

      # check duplicates
      verify_duplicates <-
        mydata |>
        dplyr::count(.data$cuts, .data$years) |>
        dplyr::add_count(.data$cuts, name = "month_counts")

      # if any duplicates, set show.year = TRUE
      if (
        (any(verify_duplicates$month_counts > 1L) ||
          dplyr::n_distinct(verify_duplicates$years) > 1L) &&
          !"year" %in% type
      ) {
        mydata <- dplyr::mutate(
          mydata,
          cuts = format(.data$date, "%B-%Y"),
          cuts = ordered(.data$cuts, levels = unique(.data$cuts))
        )
      }

      mydata <- dplyr::select(mydata, -"years")
    }

    # drop empty months?
    if (remove.empty) {
      mydata <- mydata |>
        dplyr::group_by(.data$cuts) |>
        dplyr::mutate(
          empty = all(is.na(dplyr::across(dplyr::all_of(pollutant))))
        ) |>
        dplyr::filter(!.data$empty) |>
        dplyr::ungroup()
    }

    # snapshot data for later
    original_data <- mydata

    # timeAverage will pad-out missing months
    if (!is.null(month)) {
      mydata <- selectByDate(mydata, month = month)
    }

    # facets and title, now the months to plot are known
    layout <- calendar_facets(
      type,
      months_as_cols = months_as_cols,
      months = unique(as.character(mydata$cuts))
    )

    # transform data into a calendar grid, one for each month of each type
    mydata <- map_type(
      mydata,
      type = c(type, "cuts"),
      fun = \(df) prepare_calendar_grid(df, pollutant, w.shift)
    ) |>
      # retain actual numerical value (retain for categorical scales)
      dplyr::mutate(value = .data$conc.mat)

    # handle breaks
    categorical <- !is.null(break_opts$breaks)
    mydata$conc.labs <- mydata$conc.mat
    mydata$conc.mat <- cut_plot_breaks(
      mydata$conc.mat,
      break_opts
    )

    # add in ws and wd if there
    newdata <-
      dplyr::left_join(
        mydata,
        dplyr::select(
          original_data,
          dplyr::any_of(c("date", "ws", "wd", type))
        ),
        by = c("date", type)
      )

    # get weekday abbreviation for axis
    weekday.abb <-
      substr(format(ISOdate(2000, 1, 2:8), "%A"), 1, w.abbr.len)[
        ((6:12) +
          w.shift) %%
          7 +
          1
      ]

    thePlot <-
      ggplot2::ggplot(
        newdata,
        ggplot2::aes(
          x = .data$x,
          y = .data$y
        )
      ) +
      ggplot2::geom_tile(
        ggplot2::aes(
          fill = .data[["conc.mat"]]
        ),
        colour = extra.args$border %||% "grey90",
        # keep out of the windflow legend
        show.legend = c(fill = TRUE, ws = FALSE)
      ) +
      ggplot2::geom_text(
        data = newdata[is.na(newdata$conc.mat), ],
        colour = extra.args$border %||% "grey80",
        ggplot2::aes(
          label = .data[["date.mat"]]
        ),
        size = cex.date * 11,
        fontface = font.lim[1],
        size.unit = "pt"
      ) +
      get_facet(
        layout$facet,
        extra.args,
        auto.text = auto.text,
        drop = remove.empty,
        # a wrapped wd is laid out like a compass
        wd_layout = identical(layout$facet, "wd_cuts")
      ) +
      ggplot2::coord_cartesian(expand = FALSE, ratio = 1) +
      theme_openair(
        theme = theme,
        coord = "cartesian",
        key.position = key.position,
        extra.args = extra.args
      ) +
      ggplot2::theme(
        axis.ticks = ggplot2::element_blank(),
        axis.text.y = ggplot2::element_blank()
      ) +
      labs_openair(
        extra.args,
        auto.text,
        title = layout$title,
        fill = key.title
      ) +
      ggplot2::scale_x_continuous(
        labels = weekday.abb,
        breaks = 1:7
      )

    # colours
    thePlot <- thePlot +
      scale_fill_openair(
        categorical,
        cols = cols,
        key.position = key.position,
        levels = levels(newdata$conc.mat),
        key.columns = key.columns,
        key.rows = key.rows,
        na.value = col.na,
        limits = limits,
        transform = get_scale_transform(trans)
      )

    # make key full width/height
    thePlot <- thePlot + theme_legend_key(key.position)

    if (annotate == "date") {
      thePlot <- thePlot +
        ggplot2::geom_text(
          data = dplyr::filter(newdata, !is.na(.data$conc.mat)),
          ggplot2::aes(
            label = .data[["date.mat"]]
          ),
          size = cex.date * 11,
          size.unit = "pt",
          fontface = font.lim[1],
          color = col.lim[2]
        )
    }

    if (annotate == "value") {
      lim <- lim %||% Inf
      thePlot <- thePlot +
        ggplot2::geom_text(
          data = dplyr::filter(newdata, .data$conc.labs < lim),
          ggplot2::aes(
            label = round(.data[["conc.labs"]], digits = digits)
          ),
          size = cex.lim[1] * 11,
          size.unit = "pt",
          fontface = font.lim[1],
          color = col.lim[ifelse(is.infinite(lim), 2, 1)]
        ) +
        ggplot2::geom_text(
          data = dplyr::filter(newdata, .data$conc.labs >= lim),
          ggplot2::aes(
            label = round(.data[["conc.labs"]], digits = digits)
          ),
          size = cex.lim[2] * 11,
          size.unit = "pt",
          fontface = font.lim[2],
          color = col.lim[2]
        )
    }

    # windflow arrow
    if (windflow$windflow) {
      thePlot <- thePlot +
        layer_windflow_opts(
          data = tidyr::drop_na(newdata, "ws", "wd"),
          windflow_opts = windflow,
          auto.text = auto.text
        )
    }

    new_openair(
      plot = thePlot,
      data = newdata |> dplyr::select(-dplyr::any_of("conc.labs")),
      draw = plot
    )
  }

#' Work out the facets and title of a calendarPlot
#'
#' @param type The non-month `type`(s), or `NULL`.
#' @param months_as_cols `TRUE` if months should form the columns of a grid.
#' @param months The months to be plotted, as labelled in the `cuts` column.
#' @returns A list of `facet`, passed to `get_facet()`, and `title`.
#' @noRd
calendar_facets <- function(
  type,
  months_as_cols,
  months,
  call = rlang::caller_env()
) {
  # one month is shown as the title, unless there's nothing else to facet by
  if (length(months) == 1L && !is.null(type)) {
    return(list(facet = type, title = months))
  }

  if (length(type) == 2L) {
    cli::cli_abort(
      c(
        "x" = "Two {.arg type} values without {.val month} need data for one month, not {length(months)}.",
        "i" = "Use {.arg month} and {.arg year} to select a single month, or include {.val month} in {.arg type}."
      ),
      call = call
    )
  }

  # get_facet() puts the first type in the columns
  facet <- if (months_as_cols) c("cuts", type) else c(type, "cuts")
  list(facet = facet, title = NULL)
}

#' @noRd
prepare_calendar_data <- function(
  mydata,
  year,
  month,
  pollutant,
  type,
  windflow,
  ...
) {
  # filter by year
  if (!is.null(year)) {
    mydata <- selectByDate(mydata, year = year)
  }

  # filter by month
  if (!is.null(month)) {
    mydata <- selectByDate(mydata, month = month)
  }

  # if no data left, error
  if (nrow(mydata) == 0) {
    cli::cli_abort(c(
      "x" = "No data to plot.",
      "i" = "Check {.arg year} and {.arg month}."
    ))
  }

  # extract variables of interest
  vars <- c("date", pollutant)
  if (windflow$windflow) {
    vars <- c(vars, "wd", "ws")
  }

  # need to extract wd if using for cuts
  cut_names <- NULL
  if ("wd" %in% type) {
    cut_names <- replace(type, type == "wd", "wd_cuts")
  }

  # check input data
  mydata <- check_prep(
    mydata,
    vars,
    type,
    require_data = TRUE,
    call = rlang::caller_env()
  ) |>
    check_numeric(vars = setdiff(vars, "date"), call = rlang::caller_env()) |>
    cutData(type, names = cut_names, ...)

  return(mydata)
}

#' @noRd
prepare_calendar_grid <- function(mydata, pollutant, w.shift) {
  # number of blank cells at beginning to get calendar format
  pad.start <-
    (as.numeric(format(mydata$date[1], "%w")) - w.shift + 1) %% 7

  # need to do in reverse to plot easily
  conc <- rev(mydata[[pollutant]])
  actual_date <- rev(mydata$date)

  # day of the month
  theDates <- rev(as.numeric(format(mydata$date, "%d")))

  # get number of days left over at end of 7x6 regular grid
  daysAtEnd <- (7 * 6) - pad.start - nrow(mydata)

  # get relevant days in previous and next month, like a real calendar
  if (daysAtEnd > 0) {
    endDates <- mydata$date[nrow(mydata)] + (1:daysAtEnd)
    endDates <- rev(as.numeric(format(endDates, "%d")))
    conc <- c(rep(NA, daysAtEnd), conc)
    actual_date <- c(rep(NA, daysAtEnd), actual_date)
    theDates <- c(endDates, theDates)
  }

  if (pad.start > 0) {
    beginDates <- -1 * (1:pad.start) + mydata$date[1]
    beginDates <- as.numeric(format(beginDates, "%d"))
    conc <- c(conc, rep(NA, pad.start))
    actual_date <- c(actual_date, rep(NA, pad.start))
    theDates <- c(theDates, beginDates)
  }

  # create and reverse matrix for data
  reversed_matrix <- function(data) {
    mat <- matrix(data, ncol = 7, byrow = TRUE)
    as.vector(apply(mat, 1, rev))
  }

  # Create all matrices
  conc.mat <- reversed_matrix(conc)
  date.mat <- reversed_matrix(theDates)
  actual_date.mat <- reversed_matrix(actual_date)

  # Create grid and results
  grid <- data.frame(expand.grid(x = 1:7, y = 1:6))

  results <- dplyr::tibble(
    x = grid$x,
    y = grid$y,
    conc.mat,
    date.mat = date.mat,
    date = lubridate::as_date(actual_date.mat)
  )
  results
}
