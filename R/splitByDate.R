#' Divide up a data frame by time
#'
#' This function partitions a data frame up into different time segments. It
#' produces a new column, named using `name`, that can be used in many
#' `openair` functions. Note that there must be one more `labels` than there are
#' `dates`.
#'
#' @param mydata A data frame containing a `date` field in `Date` or `POSIXct`
#'   format.
#'
#' @param dates A date or dates to split data by, in increasing order. Can be
#'   passed as `Date` or `POSIXct` objects, or as character strings in one of
#'   the formats given by `format`. Character dates are read in the time zone of
#'   `mydata$date`.
#'
#' @param labels Labels for each time partition. Should always be one more
#'   `label` than there are `dates`; for example, if `dates = "2020-01-01"`,
#'   [splitByDate()] requires one label for *before* that date and one label for
#'   *after*. If `NULL`, the default, labels are generated from `dates`. With
#'   one date, these are `"before 2020-01-01"` and `"after 2020-01-01"`. With
#'   several dates, they are like `"<= 2020-01-01"`, `"2020-01-01 to
#'   2021-01-01"` and `"> 2021-01-01"` (`"<"` and `">="` if `right = FALSE`).
#'   Times are only shown if any of `dates` are not at midnight.
#'
#' @param name The name to give the new column to identify the periods split.
#'   Defaults to `"split.by"`.
#'
#' @param format When `dates` are provided as character strings, the format(s)
#'   used to read them, in [strptime()] notation. Formats are tried in order and
#'   the first that matches the whole string is used. The defaults accept
#'   yyyy-mm-dd, yyyy/mm/dd and dd/mm/yyyy dates, optionally followed by HH:MM
#'   or HH:MM:SS. For example, use `format = "%m/%d/%Y"` for US-style dates.
#'
#' @param right Which partition a time exactly equal to one of `dates` belongs
#'   to. If `TRUE`, the default, it belongs to the partition *before* the split
#'   date (i.e., partitions are closed on the right). If `FALSE`, it belongs to
#'   the partition *after* the split date, which is consistent with how `start`
#'   is treated in [selectByDate()].
#'
#' @return `mydata` with an additional factor column, named using `name`,
#'   identifying the time period each row falls into.
#' @export
#' @author David Carslaw
#' @examples
#' # split data in two, with labels generated from the date
#' mydata <- splitByDate(mydata, dates = "1/04/2000")
#' levels(mydata$split.by)
#'
#' # or give your own labels
#' mydata <- splitByDate(
#'   mydata,
#'   dates = "1/04/2000",
#'   labels = c("before", "after")
#' )
#'
#' # split data into 3 partitions
#' mydata <- splitByDate(
#'   mydata,
#'   dates = c("1/1/2000", "1/3/2003"),
#'   labels = c("before", "during", "after")
#' )
#'
#' # make the split dates the first time in the "after" partitions
#' mydata <- splitByDate(
#'   mydata,
#'   dates = c("2000-01-01", "2003-03-01"),
#'   labels = c("before", "during", "after"),
#'   right = FALSE
#' )
#'
#' # if you have modelled data - could split into modelled and measured by the
#' # break date
#' dummy <- data.frame(
#'   date = Sys.Date() + (-5:5),
#'   nox = 100 + seq(-50, 50, 10)
#' )
#' splitByDate(
#'   dummy,
#'   dates = Sys.Date(),
#'   labels = c("measured", "modelled"),
#'   name = "data_type"
#' )
splitByDate <- function(
  mydata,
  dates = "1/1/2003",
  labels = NULL,
  right = TRUE,
  name = "split.by",
  format = c(
    "%Y-%m-%d %H:%M:%S",
    "%Y-%m-%d %H:%M",
    "%Y-%m-%d",
    "%Y/%m/%d %H:%M:%S",
    "%Y/%m/%d %H:%M",
    "%Y/%m/%d",
    "%d/%m/%Y %H:%M:%S",
    "%d/%m/%Y %H:%M",
    "%d/%m/%Y"
  )
) {
  # check data
  if (!"date" %in% names(mydata)) {
    cli::cli_abort("{.arg mydata} must contain a {.field date} column.")
  }

  if (!inherits(mydata$date, "Date") && !inherits(mydata$date, "POSIXct")) {
    cli::cli_abort(
      "{.code mydata$date} must be in {.cls Date} or {.cls POSIXct} format, \\
      not {.obj_type_friendly {mydata$date}}."
    )
  }

  # check arguments
  if (!rlang::is_string(name) || name == "date") {
    cli::cli_abort(
      "{.arg name} must be a single string other than {.val date}."
    )
  }

  if (!rlang::is_bool(right)) {
    cli::cli_abort(
      "{.arg right} must be {.code TRUE} or {.code FALSE}, not {.obj_type_friendly {right}}."
    )
  }

  if (length(dates) == 0L) {
    cli::cli_abort("{.arg dates} must contain at least one date.")
  }

  # check there are sufficent labels for number of dates
  if (!is.null(labels) && length(dates) != length(labels) - 1) {
    cli::cli_abort(
      c(
        "x" = "There is a mismatch between the number of {.arg dates} ({.val {length(dates)}}) and {.arg labels} ({.val {length(labels)}}).",
        "i" = "{.arg labels} should be one longer than {.arg dates}."
      )
    )
  }

  if (anyDuplicated(labels)) {
    cli::cli_abort(
      "{.arg labels} must be unique; {.val {unique(labels[duplicated(labels)])}} {?is/are} repeated."
    )
  }

  # get dates as date-times; Date columns are treated as midnight UTC
  data_tz <- lubridate::tz(mydata$date)
  data_dates <- mydata$date
  if (inherits(data_dates, "Date")) {
    data_dates <- as.POSIXct(data_dates)
  }

  # parse each split date in the time zone of the data
  call <- rlang::current_env()
  breaks <- lapply(seq_along(dates), function(i) {
    as_strict_datetime(
      dates[i],
      formats = format,
      tz = data_tz,
      arg = "dates",
      call = call
    )
  })
  # `POSIXct` dates may be in another time zone; show them in that of the data
  breaks <- lubridate::with_tz(do.call(c, breaks), data_tz)

  if (is.unsorted(breaks, strictly = TRUE)) {
    cli::cli_abort(
      c(
        "x" = "{.arg dates} must be unique and in increasing order.",
        "i" = "{.arg labels} are applied to the partitions in the order given."
      )
    )
  }

  if (is.null(labels)) {
    labels <- sbd_labels(breaks, right = right)
  }

  # assign each date to a partition; with `right = TRUE`, a date equal to a
  # break belongs to the partition before it
  idx <- findInterval(
    as.numeric(data_dates),
    as.numeric(breaks),
    left.open = right
  ) +
    1L

  mydata[[name]] <- factor(labels[idx], levels = labels, ordered = TRUE)

  # return data
  return(mydata)
}

#' Generate `splitByDate()` labels from the split dates
#'
#' `breaks` are `POSIXct` in the time zone of the data. Times are shown only if
#' any break isn't at midnight, and seconds only if any break needs them.
#' @noRd
sbd_labels <- function(breaks, right) {
  lt <- as.POSIXlt(breaks)
  fmt <- if (any(lt$sec != 0)) {
    "%Y-%m-%d %H:%M:%S"
  } else if (any(lt$hour != 0 | lt$min != 0)) {
    "%Y-%m-%d %H:%M"
  } else {
    "%Y-%m-%d"
  }
  txt <- format(breaks, fmt)
  n <- length(txt)

  # a single split reads like the old default of c("before", "after")
  if (n == 1L) {
    return(paste(c("before", "after"), txt))
  }

  first <- paste(if (right) "<=" else "<", txt[1])
  last <- paste(if (right) ">" else ">=", txt[n])
  middle <- paste(txt[-n], "to", txt[-1])

  c(first, middle, last)
}
