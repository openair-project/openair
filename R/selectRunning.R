#' Function to select runs of values meeting a criterion
#'
#' This is a utility function to select runs of consecutive values that meet a
#' criterion, such as being above a certain threshold. For example, for a data
#' frame of hourly NOx values we may want to select all those hours where the
#' concentration is above 500 for contiguous periods of 5 or more hours.
#'
#' This function is useful, for example, for selecting pollution episodes from a
#' data frame where concentrations remain elevated for a certain period of time.
#' It may also be of more general use when analysing air pollution and
#' atmospheric composition data. For example, [selectRunning()] could be used to
#' extract continuous periods of rainfall --- which could be important for
#' particle concentrations.
#'
#' Missing values end a run, as do gaps in the dates. Any gaps are filled with
#' rows of missing data, so with `mode = "flag"` more rows can be returned than
#' were supplied.
#'
#' @param mydata A data frame containing a `date` field and at least one numeric
#'   column to analyse.
#'
#' @param pollutant The name of the numeric column to analyse, e.g., `"nox"`.
#'
#' @param criterion The comparison to make between `pollutant` and `threshold`.
#'   One of: `">"` (the default), `">="`, `"<"`, `"<="`, `"=="` or `"!="`.
#'
#' @param run.len The minimum number of consecutive values of `pollutant` which
#'   must meet the `criterion` to be selected.
#'
#' @param threshold The number to compare `pollutant` with, using `criterion`.
#'
#' @param type The way to split the data into groups, which are processed
#'   separately. Can be anything accepted by [cutData()], such as the name of a
#'   column (e.g., `"site"`) or a built-in type (e.g., `"season"`). Note that a
#'   run ends when the group changes so, for example, runs can't continue past
#'   midnight when `type = "weekday"`. When `type = "hour"`, a run is the same
#'   hour on consecutive days.
#'
#' @param name The name of the column to be appended to the data frame when
#'   `mode = "flag"`. If `mydata` already has a column with this name, it is
#'   replaced.
#'
#' @param result A vector of length 2, defining how to label the rows when `mode
#'   = "flag"`. The first is the label for rows in a selected run, and the second
#'   the label for all other rows - e.g., `c("yes", "no")`.
#'
#' @param mode The type of output to return. One of:
#'
#'   - `"flag"` (the default), which appends a column flagging the rows in a
#'   selected run.
#'
#'   - `"filter"`, which only returns the rows in a selected run.
#'
#' @param ... Additional arguments passed to [cutData()] for use with `type`.
#' @export
#' @return A data frame, ordered by `date` (within each site, for example, if
#'   used as a `type`).
#' @author David Carslaw
#' @examples
#' # flag those hours where there are at least 5 consecutive NOx
#' # concentrations above 500 units
#' episodes <- selectRunning(mydata, run.len = 5, threshold = 500)
#'
#' # make a polar plot of those conditions, which shows that those
#' # conditions are dominated by low wind speeds, not
#' # in-canyon recirculation
#' \dontrun{
#' polarPlot(episodes, pollutant = "nox", type = "criterion")
#' }
selectRunning <- function(
  mydata,
  pollutant = "nox",
  criterion = ">",
  run.len = 5L,
  threshold = 500,
  type = NULL,
  name = "criterion",
  result = c("yes", "no"),
  mode = c("flag", "filter"),
  ...
) {
  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # check inputs are valid
  mode <- rlang::arg_match(mode)
  criterion <- rlang::arg_match(
    criterion,
    c("<", ">", "<=", ">=", "==", "!="),
    multiple = FALSE
  )
  check_running_inputs(pollutant, run.len, threshold, type, name, result, mode)

  mydata <- dplyr::ungroup(mydata)

  # date-based types are only added once gaps are filled, so that the new rows
  # are given the right labels
  date_type <- setdiff(intersect(type, date_types), names(mydata))
  data_type <- setdiff(type, date_type)

  # types which identify separate time series (e.g., sites), rather than being
  # cut from the values in one
  series <- purrr::keep(
    setdiff(data_type, c(date_types, "wd")),
    \(x) !is.numeric(mydata[[x]])
  )

  mydata <- cutData(mydata, type = data_type, ...)

  # check for multiple sites (for example)
  check_duplicate_rows(mydata, data_type, fn = cli::cli_abort)

  # numeric types can also identify time series (e.g., numeric site codes)
  if (dplyr::n_distinct(mydata[c("date", series)]) < nrow(mydata)) {
    series <- data_type
  }

  # fill gaps in each time series
  mydata <- map_type(
    mydata,
    type = if (length(series) > 0L) series,
    fun = datePad
  )

  # new rows can't be assigned to types cut from values, e.g., "wd"
  mydata <- tidyr::drop_na(mydata, dplyr::all_of(data_type))
  mydata <- cutData(mydata, type = date_type, ...)

  # check input data - ensures `date` are in correct order
  mydata[["__row__"]] <- seq_len(nrow(mydata))
  thedata <- check_prep(
    mydata,
    vars = unique(c("date", pollutant, "__row__")),
    type = type
  ) |>
    check_numeric(vars = pollutant)

  # rows in a run meet the criterion and are consecutive within their group
  compare <- match.fun(criterion)
  selected <- thedata |>
    dplyr::mutate(
      `__flag__` = compare(.data[[pollutant]], threshold),
      `__run__` = dplyr::consecutive_id(
        .data[["__flag__"]],
        date_position(.data[["date"]]) - dplyr::row_number()
      ),
      .by = dplyr::all_of(type)
    ) |>
    dplyr::filter(
      .data[["__flag__"]],
      dplyr::n() >= run.len,
      .by = dplyr::all_of(c("__run__", type))
    )
  in_run <- mydata[["__row__"]] %in% selected[["__row__"]]

  # format outputs
  mydata <- mydata |>
    dplyr::select(-dplyr::all_of("__row__")) |>
    dplyr::relocate(dplyr::any_of(type))

  if (mode == "filter") {
    return(mydata[in_run, ])
  }

  # replace any existing column, so the new one is always last
  mydata[[name]] <- NULL
  mydata[[name]] <- result[ifelse(in_run, 1L, 2L)]

  mydata
}

#' Position of each date in the regular sequence spanning all of them
#'
#' Consecutive dates have consecutive positions. This depends on the usual
#' interval between the dates so, for example, the same hour on two consecutive
#' days is consecutive if all of the dates are for that hour.
#' @noRd
date_position <- function(date) {
  match(date, datePad(data.frame(date = date))$date)
}

#' Check the arguments of selectRunning()
#' @noRd
check_running_inputs <- function(
  pollutant,
  run.len,
  threshold,
  type,
  name,
  result,
  mode,
  call = rlang::caller_env()
) {
  if (!rlang::is_string(pollutant)) {
    cli::cli_abort(
      "{.arg pollutant} must be the name of a single column.",
      call = call
    )
  }

  if (!rlang::is_scalar_integerish(run.len, finite = TRUE) || run.len < 1) {
    cli::cli_abort(
      "{.arg run.len} must be a whole number of at least 1.",
      call = call
    )
  }

  if (!is.numeric(threshold) || length(threshold) != 1L || is.na(threshold)) {
    cli::cli_abort("{.arg threshold} must be a single number.", call = call)
  }

  # only used to label the output
  if (mode == "flag") {
    if (length(result) != 2L) {
      cli::cli_abort(
        "{.arg result} must have length 2, not {length(result)}.",
        call = call
      )
    }

    if (!rlang::is_string(name)) {
      cli::cli_abort("{.arg name} must be a single string.", call = call)
    }

    if (name %in% c("date", pollutant, type)) {
      cli::cli_abort(
        c(
          "x" = "{.arg name} can't be {.val {name}}, as this would replace a column used by {.fun openair::selectRunning}.",
          "i" = "Use {.arg name} to choose a different name for the new column."
        ),
        call = call
      )
    }
  }
}
