#' Function to calculate time averages for data frames
#'
#' Function to flexibly aggregate or expand data frames by different time
#' periods, calculating vector-averaged wind direction where appropriate. The
#' averaged periods can also take account of data capture rates.
#'
#' This function calculates time averages for a data frame. It also treats wind
#' direction correctly through vector-averaging. For example, the average of 350
#' degrees and 10 degrees is either 0 or 360 - not 180. The calculations
#' therefore average the wind components.
#'
#' When a data capture threshold is set through `data.thresh` it is necessary
#' for [timeAverage()] to know what the original time interval of the input time
#' series is. The function will try and calculate this interval based on the
#' most common time gap (and will print the assumed time gap to the screen).
#' This works fine most of the time but there are occasions where it may not
#' e.g. when very few data exist in a data frame or the data are monthly (i.e.
#' non-regular time interval between months). In this case the user can
#' explicitly specify the interval through `interval` in the same format as
#' `avg.time` e.g. `interval = "month"`. It may also be useful to set
#' `start.date` and `end.date` if the time series do not span the entire period
#' of interest. For example, if a time series ended in October and annual means
#' are required, setting `end.date` to the end of the year will ensure that the
#' whole period is covered and that `data.thresh` is correctly calculated. The
#' same also goes for a time series that starts later in the year where
#' `start.date` should be set to the beginning of the year.
#'
#' [timeAverage()] should be useful in many circumstances where it is necessary
#' to work with different time average data. For example, hourly air pollution
#' data and 15-minute meteorological data. To merge the two data sets
#' [timeAverage()] can be used to make the meteorological data 1-hour means
#' first. Alternatively, [timeAverage()] can be used to expand the hourly data
#' to 15 minute data - see example below.
#'
#' For the research community [timeAverage()] should be useful for dealing with
#' outputs from instruments where there are a range of time periods used.
#'
#' It is also very useful for plotting data using [timePlot()]. Often the data
#' are too dense to see patterns and setting different averaging periods easily
#' helps with interpretation.
#'
#' @param mydata A data frame containing a `date` field . Can be class `POSIXct`
#'   or `Date`.
#'
#' @param avg.time This defines the time period to average to. Can be `"sec"`,
#'   `"min"`, `"hour"`, `"day"`, `"DSTday"`, `"week"`, `"month"`, `"quarter"` or
#'   `"year"`. For much increased flexibility a number can precede these options
#'   followed by a space. For example, an average of 2 months would be
#'   `avg.time = "2 month"`. In addition, `avg.time` can equal `"season"`, in
#'   which case 3-month seasonal values are calculated with spring defined as
#'   March, April, May and so on.
#'
#'   **Period boundary behaviour:** how bin boundaries are determined depends on
#'   the type of period:
#'
#'   - *Single-unit periods* (`"hour"`, `"day"`, `"week"`, etc.) are floored to
#'   the start of the enclosing unit in the data's timezone (e.g. `"day"`
#'   floors to midnight). `"DSTday"` is treated as `"day"`.
#'
#'   - *Multi-unit fixed-length periods* (`"3 day"`, `"6 hour"`, `"2 week"`,
#'   etc.) use epoch-aligned arithmetic: bin boundaries are fixed multiples of
#'   the period length counted from 1970-01-01, so the same calendar dates
#'   always fall in the same bin regardless of where the data starts, and bins
#'   run continuously across month boundaries without resetting at the start of
#'   each month. For example, with `avg.time = "3 day"` a bin that begins on
#'   29 January will end on 31 January, and the next bin begins on 1 February
#'   — the month boundary does not start a new bin.
#'
#'   - *Calendar periods* (`"month"`, `"quarter"`, `"year"`) are floored to the
#'   start of the enclosing calendar unit, so they correctly respect variable
#'   month and year lengths.
#'
#'   Note that `avg.time` can be *less* than the time interval of the original
#'   series, in which case the series is expanded to the new time interval. This
#'   is useful, for example, for calculating a 15-minute time series from an
#'   hourly one where an hourly value is repeated for each new 15-minute period.
#'   Note that when expanding data in this way it is necessary to ensure that
#'   the time interval of the original series is an exact multiple of `avg.time`
#'   e.g. hour to 10 minutes, day to hour. Also, the input time series must have
#'   consistent time gaps between successive intervals so that [timeAverage()]
#'   can work out how much 'padding' to apply. To pad-out data in this way
#'   choose `fill = TRUE`.
#'
#' @param data.thresh The data capture threshold to use (%). A value of zero
#'   means that all available data will be used in a particular period
#'   regardless if of the number of values available. Conversely, a value of 100
#'   will mean that all data will need to be present for the average to be
#'   calculated, else it is recorded as `NA`. See also `interval`, `start.date`
#'   and `end.date` to see whether it is advisable to set these other options.
#'
#' @param statistic The statistic to apply when aggregating the data; default is
#'   the mean. Can be one of `"mean"`, `"max"`, `"min"`, `"median"`,
#'   `"frequency"`, `"sum"`, `"sd"`, `"percentile"`. Note that `"sd"` is the
#'   standard deviation, `"frequency"` is the number (frequency) of valid
#'   records in the period and `"data.cap"` is the proportion (0-1) of valid
#'   records in the period.
#'   `"percentile"` is the percentile level (%) between 0-100, which can be set
#'   using the `"percentile"` option --- see below. Not used if `avg.time =
#'   "default"`.
#'
#'   Wind direction (`wd`) is vector-averaged for `"mean"` and `"median"`, i.e.,
#'   calculated from the averaged wind components. It is returned as `NA` for
#'   `"sd"`, `"percentile"` and `"sum"`, which have no meaningful equivalent
#'   for a circular variable. For other statistics `wd` is treated like any
#'   other variable.
#'
#' @param type `type` allows [timeAverage()] to be applied to cases where there
#'   are groups of data that need to be split and the function applied to each
#'   group. The most common example is data with multiple sites identified with
#'   a column representing site name e.g. `type = "site"`. More generally,
#'   `type` should be used where the date repeats for a particular grouping
#'   variable. However, if type is not supplied the data will still be averaged
#'   but the grouping variables (character or factor) will be dropped.
#'
#' @param percentile The percentile level used when `statistic = "percentile"`.
#'   Must be given for this `statistic`, and is otherwise ignored.
#'
#' @param start.date A start date to use. This is sometimes useful if a time
#'   series starts between obvious intervals. Can be a `Date`, a `POSIXct`, or a
#'   string in the format yyyy-mm-dd, yyyy/mm/dd or dd/mm/yyyy, optionally
#'   followed by HH:MM or HH:MM:SS. Note that this option does not truncate a
#'   time series if it already starts earlier than `start.date`; see
#'   [selectByDate()] for that functionality.
#'
#' @param end.date An end date to use. This is sometimes useful
#'   to make sure a time series extends to a known end point and is useful when
#'   `data.thresh > 0` but the input time series does not extend up to the final
#'   full interval. For example, if a time series ends sometime in October but
#'   annual means are required with a data capture of >75 % then it is necessary
#'   to extend the time series up until the end of the year. Accepts the same
#'   inputs as `start.date`. Note that this option does not truncate a time
#'   series if it already ends later than `end.date`; see [selectByDate()] for
#'   that functionality.
#'
#' @param interval The [timeAverage()] function tries to determine the interval
#'   of the original time series (e.g. hourly) by calculating the most common
#'   interval between time steps. The interval is needed for calculations where
#'   the `data.thresh` >0. For the vast majority of regular time series this
#'   works fine. However, for data with very poor data capture or irregular time
#'   series the automatic detection may not work. Also, for time series such as
#'   monthly time series where there is a variable difference in time between
#'   months users should specify the time interval explicitly e.g. `interval =
#'   "month"`. Users can also supply a time interval to
#'   *force* on the time series. See `avg.time` for the format.
#'
#'   This option can sometimes be useful with `start.date` and `end.date` to
#'   ensure full periods are considered e.g. a full year when `avg.time =
#'   "year"`.
#'
#' @param vector.ws Should vector averaging be carried out on wind speed if
#'   available? The default is `FALSE` and scalar averages are calculated.
#'   Vector averaging of the wind speed is carried out on the u and v wind
#'   components. For example, consider the average of two hours where the wind
#'   direction and speed of the first hour is 0 degrees and 2m/s and 180 degrees
#'   and 2m/s for the second hour. The scalar average of the wind speed is
#'   simply the arithmetic average = 2m/s and the vector average is 0m/s.
#'   Vector-averaged wind speeds will always be lower than scalar-averaged
#'   values. Only used when `statistic` is `"mean"` or `"median"`.
#'
#' @param fill When time series are expanded, i.e., when a time interval is less
#'   than the original time series, data are 'padded out' with `NA`. To
#'   'pad-out' the additional data with the first row in each original time
#'   interval, choose `fill = TRUE`.
#'
#' @param progress Show a progress bar when many groups make up `type`? Defaults
#'   to `TRUE`.
#'
#' @param ... Additional arguments for other functions calling [timeAverage()].
#'
#' @export
#' @return Returns a data frame with date in class `POSIXct`.
#' @author David Carslaw
#' @seealso [timePlot()] that plots time series data and uses [timeAverage()] to
#'   aggregate data where necessary.
#' @seealso [calcPercentile()] that wraps [timeAverage()] to allow multiple
#'   percentiles to be calculated at once.
#' @examples
#' # daily average values
#' daily <- timeAverage(mydata, avg.time = "day")
#'
#' # daily average values ensuring at least 75 % data capture
#' # i.e., at least 18 valid hours
#' \dontrun{
#' daily <- timeAverage(mydata, avg.time = "day", data.thresh = 75)
#' }
#'
#' # 2-weekly averages
#' \dontrun{
#' fortnight <- timeAverage(mydata, avg.time = "2 week")
#' }
#'
#' # make a 15-minute time series from an hourly one
#' \dontrun{
#' min15 <- timeAverage(mydata, avg.time = "15 min", fill = TRUE)
#' }
#'
#' # average by grouping variable
#' \dontrun{
#' dat <- importAURN(c("kc1", "my1"), year = 2011:2013)
#' timeAverage(dat, avg.time = "year", type = "site")
#'
#' # can also retain site code
#' timeAverage(dat, avg.time = "year", type = c("site", "code"))
#'
#' # or just average all the data, dropping site/code
#' timeAverage(dat, avg.time = "year")
#' }
timeAverage <- function(
  mydata,
  avg.time = "day",
  data.thresh = 0,
  statistic = "mean",
  type = NULL,
  percentile = NULL,
  start.date = NULL,
  end.date = NULL,
  interval = NULL,
  vector.ws = FALSE,
  fill = FALSE,
  progress = TRUE,
  ...
) {
  check_data_frame(mydata)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # NA is deprecated in favour of NULL
  percentile <- na_to_null(percentile)
  start.date <- na_to_null(start.date)
  end.date <- na_to_null(end.date)
  interval <- na_to_null(interval)

  check_flags(vector.ws, fill, progress)

  # validate function inputs
  inputs <- validate_timeaverage_inputs(
    data.thresh = data.thresh,
    percentile = percentile,
    statistic = statistic
  )
  data.thresh <- inputs$data.thresh
  percentile <- inputs$percentile

  if (statistic == "percentile" && is.null(percentile)) {
    cli::cli_abort(
      "No {.arg percentile} value supplied."
    )
  }

  # "DSTday" is the same as "day", which is already floored to local midnight
  avg.time <- sub("DSTday", "day", avg.time, fixed = TRUE)
  avg <- parse_avg_time(avg.time)

  # extract variables of interest
  vars <- unique(c("date", names(mydata)))
  mydata <- check_prep(mydata, vars, type = NULL)

  # time zone of data (replace missing w/ GMT)
  TZ <- attr(mydata$date, "tzone") %||% "GMT"

  # read start/end dates strictly, in the time zone of the data
  if (!is.null(start.date)) {
    start.date <- as_strict_datetime(
      start.date,
      formats = date_formats,
      tz = TZ
    )
  }
  if (!is.null(end.date)) {
    end.date <- as_strict_datetime(end.date, formats = date_formats, tz = TZ)
  }

  # cut data into intervals
  mydata <- cutData(mydata, type, ...)

  # check for duplicate dates
  check_data_duplicates(mydata, type, fn = cli::cli_warn)

  # select date, type, and all non-factor/character columns
  mydata <-
    dplyr::select(
      mydata,
      dplyr::all_of(c("date", type)),
      dplyr::where(function(x) {
        !is.character(x) && !is.factor(x)
      })
    )

  if (progress) {
    progress <- "Calculating Time Averages"
  }

  map_type(
    mydata,
    type = type,
    fun = \(df) {
      time_average_group(
        df,
        avg = avg,
        avg.time = avg.time,
        type = type,
        statistic = statistic,
        data.thresh = data.thresh,
        percentile = percentile,
        start.date = start.date,
        end.date = end.date,
        interval = interval,
        vector.ws = vector.ws,
        fill = fill,
        tz = TZ
      )
    },
    .progress = progress
  )
}

#' Checks relevant timeAverage inputs
#' @noRd
validate_timeaverage_inputs <- function(
  data.thresh,
  percentile,
  statistic,
  call = rlang::caller_env()
) {
  # Percentile
  if (!is.null(percentile)) {
    check_number(percentile, min = 0, max = 100, call = call)
    percentile <- percentile / 100
  }

  # Data Threshold
  check_percentage(data.thresh, call = call)
  data.thresh <- data.thresh / 100

  # Statistic
  valid_stats <-
    c(
      "mean",
      "median",
      "frequency",
      "max",
      "min",
      "sum",
      "sd",
      "percentile",
      "data.cap"
    )
  statistic <- rlang::arg_match(statistic, valid_stats)

  return(list(data.thresh = data.thresh, percentile = percentile))
}

# Length of each `avg.time` unit in seconds. Fixed-length units are exact and
# are used for epoch-aligned binning of multi-unit periods (e.g., "3 day").
# Calendar units use their longest length (31-day month, 366-day year); for
# these the value is only used to decide whether `avg.time` is shorter than the
# interval of the data, i.e., whether to expand rather than aggregate.
avg_time_unit_seconds <- c(
  sec = 1,
  min = 60,
  hour = 3600,
  day = 86400,
  week = 7 * 86400,
  month = 31 * 86400,
  quarter = 3 * 31 * 86400,
  season = 3 * 31 * 86400,
  year = 366 * 86400
)

#' Parse and validate `avg.time`, e.g., "day" or "3 day"
#' @return A list with `n` (number of units), `unit`, `seconds` (see
#'   `avg_time_unit_seconds`) and `fixed_length` (`TRUE` for sec to week).
#' @noRd
parse_avg_time <- function(avg.time, call = rlang::caller_env()) {
  parts <- strsplit(avg.time, " ", fixed = TRUE)[[1]]
  n <- if (length(parts) > 1L) as.numeric(parts[1L]) else 1
  unit <- parts[length(parts)]

  if (!unit %in% names(avg_time_unit_seconds)) {
    cli::cli_abort(
      c(
        "x" = "Date unit {.val {unit}} not recognised.",
        "i" = "Possible options: {.code {names(avg_time_unit_seconds)}}."
      ),
      call = call
    )
  }

  list(
    n = n,
    unit = unit,
    seconds = n * avg_time_unit_seconds[[unit]],
    fixed_length = unit %in% c("sec", "min", "hour", "day", "week")
  )
}

#' Average (or expand) the data for a single `type` group
#'
#' Arguments are as for [timeAverage()], after validation: `avg` is the output
#' of `parse_avg_time()`, `data.thresh` and `percentile` are proportions (0-1),
#' and `tz` is the time zone of `mydata$date`.
#' @noRd
time_average_group <- function(
  mydata,
  avg,
  avg.time,
  type,
  statistic,
  data.thresh,
  percentile,
  start.date,
  end.date,
  interval,
  vector.ws,
  fill,
  tz
) {
  mydata <- bind_start_and_end_dates(
    mydata,
    type = type,
    start.date = start.date,
    end.date = end.date,
    tz = tz
  )

  # expand rather than aggregate if avg.time is shorter than the data interval
  seconds_data_interval <- find_time_interval(
    mydata$date,
    return_seconds = TRUE
  )
  if (is.na(seconds_data_interval)) {
    seconds_data_interval <- avg$seconds # only one distinct date
  }
  if (avg$seconds < seconds_data_interval) {
    return(datePad(mydata, type = type, interval = avg.time, fill = fill))
  }

  # pad to a regular series so data capture is calculated correctly, using
  # `interval` if given, otherwise the detected interval of the data
  if (!is.null(interval)) {
    mydata <- pad_dates_timeavg(mydata, type = type, interval = interval)
  }
  mydata <- calculate_wind_components(mydata, vector.ws)
  if (is.null(interval) && data.thresh != 0) {
    mydata <- datePad(mydata, type = type)
  }

  mydata$date <- bin_dates(mydata$date, avg = avg, avg.time = avg.time, tz = tz)

  avmet <- aggregate_by_date(
    mydata,
    statistic = statistic,
    threshold = data.thresh,
    # C++ can't take NULL
    probs = percentile %||% NA_real_,
    tz = tz
  )

  avmet <- average_wind_direction(
    avmet,
    has_wd = "wd" %in% names(mydata) && is.numeric(mydata$wd),
    has_ws = "ws" %in% names(mydata),
    statistic = statistic,
    vector.ws = vector.ws
  )

  # add NA rows for missing periods, stepping in the same way as the bins
  if (avg.time != "season") {
    avmet <- pad_dates_timeavg(
      avmet,
      type = type,
      interval = pad_step(avg, avg.time)
    )
  }

  avmet
}

#' Add rows for `start.date` and `end.date` (if given and not already present)
#' to a single `type` group, so that padding covers the full period
#' @noRd
bind_start_and_end_dates <- function(mydata, type, start.date, end.date, tz) {
  add_row <- function(df, date, at_start) {
    if (is.null(date) || any(df$date == date)) {
      return(df)
    }
    newline <- data.frame(date = lubridate::with_tz(date, tz))
    newline[type] <- df[1, type]
    if (at_start) {
      dplyr::bind_rows(newline, df)
    } else {
      dplyr::bind_rows(df, newline)
    }
  }

  mydata <- add_row(mydata, start.date, at_start = TRUE)
  mydata <- add_row(mydata, end.date, at_start = FALSE)

  # bind_rows() can drop the time zone if `mydata` was empty
  mydata$date <- lubridate::as_datetime(mydata$date, tz = tz)
  mydata
}

#' Pad the data
#' @noRd
pad_dates_timeavg <- function(mydata, type = NULL, interval = "month") {
  # assume by the time we get here the data have been split into types
  # This means we just need to pad out the missing types based on first
  # line.

  start.date <- min(mydata$date, na.rm = TRUE)
  end.date <- max(mydata$date, na.rm = TRUE)

  # interval is in seconds, so convert to days if Date class and not POSIXct
  if (class(mydata$date)[1] == "Date" && is.character(interval)) {
    interval <- paste(
      as.numeric(strsplit(interval, " ")[[1]][1]) / 3600 / 24,
      "days"
    )
  }

  all.dates <- data.frame(date = seq(start.date, end.date, by = interval))
  mydata <- dplyr::full_join(mydata, all.dates, by = "date")

  # add in missing types if gaps are made
  if (!is.null(type)) {
    mydata[type] <- mydata[1, type]
  }

  # make sure order is correct
  mydata <- dplyr::arrange(mydata, date)

  return(mydata)
}

#' The `seq()` step that generates every period start made by `bin_dates()`
#'
#' Multi-unit fixed-length periods are epoch-aligned, so step in seconds. Days
#' and weeks are floored to local midnight, so step in local days ("DSTday";
#' `seq()` treats "day" and "week" as fixed numbers of seconds, which drift by
#' an hour across a DST change). Other units step by `avg.time` itself.
#' @noRd
pad_step <- function(avg, avg.time) {
  if (avg$fixed_length && avg$n > 1) {
    return(avg$seconds)
  }
  switch(avg$unit, day = "DSTday", week = "7 DSTday", avg.time)
}

#' Calculate Uu and Vv if wd & ws are in the data
#' @noRd
calculate_wind_components <- function(mydata, vector.ws) {
  if ("wd" %in% names(mydata)) {
    if (is.numeric(mydata$wd)) {
      if ("ws" %in% names(mydata) && vector.ws) {
        mydata <- dplyr::mutate(
          mydata,
          Uu = .data$ws * sin(2 * pi * .data$wd / 360),
          Vv = .data$ws * cos(2 * pi * .data$wd / 360)
        )
      } else {
        mydata <- dplyr::mutate(
          mydata,
          Uu = sin(2 * pi * .data$wd / 360),
          Vv = cos(2 * pi * .data$wd / 360)
        )
      }
    }
  }

  return(mydata)
}

#' Assign each date to the start of its `avg.time` period
#'
#' Multi-unit fixed-length periods (e.g., "3 day") are aligned to the epoch so
#' that bins run continuously across month boundaries; everything else is
#' floored to the enclosing unit in the data's time zone.
#' @noRd
bin_dates <- function(date, avg, avg.time, tz) {
  if (avg$fixed_length && avg$n > 1) {
    lubridate::as_datetime(
      floor(as.numeric(date) / avg$seconds) * avg$seconds,
      tz = tz
    )
  } else {
    lubridate::floor_date(date, unit = avg.time)
  }
}

#' Aggregate all numeric columns of `mydata` by its (already binned) `date`
#'
#' Groups on the numeric value of `date`, not its printed form, so that
#' repeated clock times (e.g., 01:00 BST and 01:00 GMT when clocks go back)
#' stay separate. Output is sorted by date.
#' @noRd
aggregate_by_date <- function(mydata, statistic, threshold, probs, tz) {
  date_num <- as.numeric(mydata$date)
  bins <- sort(unique(date_num))
  group <- match(date_num, bins)

  # double and integer columns, matching what the C++ code accepts
  is_value <- vapply(mydata, typeof, character(1)) %in% c("double", "integer")
  is_value[names(mydata) == "date"] <- FALSE

  stats <- groupAggregate(
    as.list(mydata[is_value]),
    group = group,
    n_groups = length(bins),
    statistic = statistic,
    threshold = threshold,
    probs = probs
  )

  # one original date per bin keeps its class (Date or POSIXct)
  dates <- mydata$date[match(bins, date_num)]
  dplyr::as_tibble(c(
    list(date = lubridate::as_datetime(dates, tz = tz)),
    stats
  ))
}

#' Post-process aggregated wind direction (and optionally wind speed)
#'
#' - `"mean"` and `"median"`: `wd` (and `ws` if `vector.ws = TRUE`) are
#' recalculated from the aggregated wind components `Uu` and `Vv`.
#' - `"sd"`, `"percentile"` and `"sum"` have no meaningful equivalent for a
#' circular variable, so `wd` is `NA`. (Applying them to the components gave,
#' e.g., `sd` directions that were always between 0 and 90 degrees.)
#' - `"max"`, `"min"`, `"frequency"` and `"data.cap"` are left as the statistic
#' of `wd` itself.
#'
#' `Uu` and `Vv` are then dropped.
#' @noRd
average_wind_direction <- function(
  avmet,
  has_wd,
  has_ws,
  statistic,
  vector.ws
) {
  if (has_wd) {
    if (statistic %in% c("mean", "median")) {
      avmet$wd <- (atan2(avmet$Uu, avmet$Vv) * 180 / pi) %% 360
      if (has_ws && vector.ws) {
        avmet$ws <- (avmet$Uu^2 + avmet$Vv^2)^0.5
      }
    } else if (statistic %in% c("sd", "percentile", "sum")) {
      avmet$wd <- NA_real_
    }
  }
  dplyr::select(avmet, -dplyr::any_of(c("Uu", "Vv")))
}
