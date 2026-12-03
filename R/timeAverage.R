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
#'   floors to midnight).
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
#'   records in the period and `"data.cap"` is the percentage data capture.
#'   `"percentile"` is the percentile level (%) between 0-100, which can be set
#'   using the `"percentile"` option --- see below. Not used if `avg.time =
#'   "default"`.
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
#'   The default is 95%.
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
#'   values.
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
  percentile = NA,
  start.date = NA,
  end.date = NA,
  interval = NA,
  vector.ws = FALSE,
  fill = FALSE,
  progress = TRUE,
  ...
) {
  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # validate function inputs
  inputs <- validate_timeaverage_inputs(
    data.thresh = data.thresh,
    percentile = percentile,
    statistic = statistic
  )
  data.thresh <- inputs$data.thresh
  percentile <- inputs$percentile

  if (statistic == "percentile" && is.na(percentile)) {
    cli::cli_abort(
      "No {.arg percentile} value supplied."
    )
  }

  # flag whether a time series has already been padded to fill time gaps
  padded <- FALSE

  # extract variables of interest
  vars <- unique(c("date", names(mydata)))
  mydata <- check_prep(mydata, vars, type = NULL)

  # time zone of data (replace missing w/ GMT)
  TZ <- attr(mydata$date, "tzone") %||% "GMT"

  # read start/end dates strictly, in the time zone of the data
  if (!is.null(start.date) && !all(is.na(start.date))) {
    start.date <- as_strict_datetime(start.date, formats = date_formats, tz = TZ)
  }
  if (!is.null(end.date) && !all(is.na(end.date))) {
    end.date <- as_strict_datetime(end.date, formats = date_formats, tz = TZ)
  }

  # get an appropriate function for the statistic
  # FUN <- get_statistic_function(statistic = statistic, percentile = percentile)

  # function to calculate means
  #
  # need to check whether avg.time is > or < actual time gap of data
  # then data will be expanded or aggregated accordingly
  calc.mean <- function(mydata, start.date, end.date) {
    # deal with start/end date arguments
    mydata <- bind_start_and_end_dates(
      mydata = mydata,
      type = type,
      start.date = start.date,
      end.date = end.date,
      TZ = TZ
    )

    # obtain time parameters; seconds in the avg.time interval and seconds in
    # the data interval
    time_params <- get_time_parameters(mydata = mydata, avg.time = avg.time)
    seconds_data_interval <- time_params$seconds_data_interval
    seconds_avgtime_interval <- time_params$seconds_avgtime_interval

    # check to see if we need to expand data rather than aggregate it
    # i.e., chosen time interval less than that of data

    if (seconds_avgtime_interval < seconds_data_interval) {
      mydata <- datePad(mydata, type = type, interval = avg.time, fill = fill)
      return(mydata)
    }

    # if interval specified, then use it to pad the data
    if (!is.na(interval)) {
      mydata <-
        map_type(
          mydata,
          type = type,
          fun = \(df) pad_dates_timeavg(df, type = type, interval = interval)
        )

      padded <- TRUE
    }

    # calculate Uu & Vv if "wd" (& "ws") are in mydata
    mydata <- calculate_wind_components(mydata = mydata, vector.ws)

    # if a data threshold has been set and data hasn't already been padded,
    # pad the data to ensure that DC% calculation is accurate
    if (data.thresh != 0 && !padded) {
      mydata <- datePad(mydata, type = type)
    }

    ## variables to split by
    vars <- c(type, "date")

    # bin date column into periods

    by2 <- strsplit(avg.time, " ", fixed = TRUE)[[1]]
    n_units <- if (length(by2) > 1L) as.numeric(by2[1L]) else 1L
    unit_name <- by2[length(by2)]
    secs_per_unit <- switch(
      unit_name,
      "sec" = 1,
      "min" = 60,
      "hour" = 3600,
      "day" = 86400,
      "DSTday" = 86400,
      "week" = 604800,
      NULL
    )
    if (!is.null(secs_per_unit) && n_units > 1L) {
      # Multi-unit fixed-length period: use epoch-aligned arithmetic so bins
      # run continuously across month boundaries (floor_date resets monthly)
      period_secs <- n_units * secs_per_unit
      mydata$date <- lubridate::as_datetime(
        floor(as.numeric(mydata$date) / period_secs) * period_secs,
        tz = TZ
      )
    } else {
      # Single-unit or calendar period (month, quarter, year): floor_date is correct
      mydata$date <- lubridate::floor_date(mydata$date, unit = avg.time)
    }

    avmet <- aggregate_by_date(
      mydata,
      statistic = statistic,
      threshold = data.thresh,
      probs = percentile,
      tz = TZ
    )

    # need to add season back in if used - FIX ME

    #  if (avg.time == "season") {
    #   avmet <- cutData(avmet, type = "season")
    #  }

    if ("wd" %in% names(mydata)) {
      # vector avergaing is only need for some statistics
      if (!statistic %in% c("data.cap", "max", "min", "sum", "frequency")) {
        if (is.numeric(mydata$wd)) {
          ## mean wd
          avmet <-
            avmet |>
            dplyr::mutate(
              wd = (atan2(.data$Uu, .data$Vv) * 180 / pi) %% 360
            )

          ## vector average ws
          if ("ws" %in% names(mydata) && vector.ws) {
            avmet <- dplyr::mutate(avmet, ws = (.data$Uu^2 + .data$Vv^2)^0.5)
          }
        }
      }
      avmet <- dplyr::select(avmet, -dplyr::any_of(c("Uu", "Vv")))
    }

    ## fill missing gaps - but only for non-dst data
    if (avg.time != "season" && !any(lubridate::dst(avmet$date))) {
      avmet <- pad_dates_timeavg(avmet, type = type, interval = avg.time)
    }

    avmet
  }

  # cut data into intervals
  mydata <- cutData(mydata, type, ...)

  # check for duplicate dates
  check_duplicate_rows(mydata, type, fn = cli::cli_warn)

  # select date, type, and all non-factor/character columns
  mydata <-
    dplyr::select(
      mydata,
      dplyr::all_of(c("date", type)),
      dplyr::where(function(x) {
        !is.character(x) && !is.factor(x)
      })
    )

  # calculate stats split by type
  if (progress) {
    progress <- "Calculating Time Averages"
  }

  # calculate averages
  mydata <-
    map_type(
      mydata,
      type = type,
      fun = \(df) {
        calc.mean(
          df,
          start.date = start.date,
          end.date = end.date
        )
      },
      .progress = progress
    )


  # return
  return(mydata)
}

#' Checks relevant timeAverage inputs
#' @noRd
validate_timeaverage_inputs <- function(data.thresh, percentile, statistic) {
  # Percentile
  if (!is.na(percentile)) {
    if (percentile < 0 || percentile > 100) {
      cli::cli_abort("Percentile range, {percentile}, outside {0L}-{100L}")
    }
    percentile <- percentile / 100
  }

  # Data Threshold
  if (data.thresh < 0 || data.thresh > 100) {
    cli::cli_abort("Data capture range, {data.thresh}, outside {0L}-{100L}")
  }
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

#' Add start.date and end.date, if they exist
#' @noRd
bind_start_and_end_dates <- function(mydata, type, start.date, end.date, TZ) {
  if (!is.na(start.date)) {
    firstLine <- data.frame(date = lubridate::with_tz(start.date, TZ))
    mydata <- map_type(
      mydata,
      type = type,
      fun = \(df) {
        newline <- firstLine
        newline[type] <- df[1, type]
        if (!any(df$date == newline$date)) {
          df <- dplyr::bind_rows(newline, df)
        }
        df
      }
    )
  }

  if (!is.na(end.date)) {
    lastLine <- data.frame(date = lubridate::with_tz(end.date, TZ))
    mydata <- map_type(
      mydata,
      type = type,
      fun = \(df) {
        newline <- lastLine
        newline[type] <- df[1, type]
        if (!any(df$date == newline$date)) {
          df <- dplyr::bind_rows(df, newline)
        }
        df
      }
    )
  }

  # check this is necessary
  mydata$date <- lubridate::as_datetime(mydata$date, tz = TZ)

  return(mydata)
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
  if (class(mydata$date)[1] == "Date") {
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

#' Get the intervals in the original data and in the avg.time period
#' @noRd
get_time_parameters <- function(mydata, avg.time) {
  # Time diff in seconds of original data
  seconds_data_interval <- find_time_interval(
    mydata$date,
    return_seconds = TRUE
  )

  # Parse time diff of new interval
  by2 <- strsplit(avg.time, " ", fixed = TRUE)[[1]]

  seconds_avgtime_interval <- 1
  if (length(by2) > 1) {
    seconds_avgtime_interval <- as.numeric(by2[1])
  }
  units <- by2[length(by2)]

  # Convert units to seconds
  int <- switch(
    units,
    "sec" = 1,
    "min" = 60,
    "hour" = 3600,
    "day" = 3600 * 24,
    "week" = 3600 * 24 * 7,
    "month" = 3600 * 24 * 31,
    "quarter" = 3600 * 24 * 31 * 3,
    "season" = 3600 * 24 * 31 * 3,
    "year" = 3600 * 8784
  )

  if (length(int) == 0L) {
    opts <-
      c(
        "sec",
        "min",
        "hour",
        "day",
        "week",
        "month",
        "quarter",
        "season",
        "year"
      )
    cli::cli_abort(c(
      "x" = "Date unit {.val {units}} not recognised.",
      "i" = "Possible options: {.code {opts}}."
    ))
  }

  seconds_avgtime_interval <- seconds_avgtime_interval * int # interval in seconds
  if (is.na(seconds_data_interval)) {
    seconds_data_interval <- seconds_avgtime_interval # when only one row
  }

  return(
    list(
      seconds_data_interval = seconds_data_interval,
      seconds_avgtime_interval = seconds_avgtime_interval
    )
  )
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
  dplyr::as_tibble(c(list(date = lubridate::as_datetime(dates, tz = tz)), stats))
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
