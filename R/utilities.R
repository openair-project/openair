# Internal helpers shared across openair. Sections:
#
# 1. Constants
# 2. Checking inputs
# 3. Plotting arguments (deprecated arguments and `...`)
# 4. Dates and times
# 5. Applying functions to data
# 6. Vector helpers

# ---- 1. Constants -----------------------------------------------------------

#' Built-in `type` options that are derived from a `date` column
#'
#' These are created by [cutData()], so don't need to be columns in the data.
#' @noRd
date_types <- c(
  "year",
  "hour",
  "weekday",
  "weekend",
  "week",
  "dst",
  "gmtbst",
  "bstgmt",
  "month",
  "monthyear",
  "yearmonth",
  "season",
  "seasonyear",
  "yearseason",
  "quarter",
  "quarteryear",
  "yearquarter",
  "daylight"
)

#' Formats used to read character dates supplied by users, for functions
#' without their own `format` argument (see `as_strict_datetime()`)
#'
#' Accepts yyyy-mm-dd, yyyy/mm/dd and dd/mm/yyyy dates, optionally followed by
#' HH:MM or HH:MM:SS. Keep in sync with the default `format` of
#' [splitByDate()].
#' @noRd
date_formats <- c(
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

# ---- 2. Checking inputs -----------------------------------------------------
#
# Functions called `check_data_*()` check columns of a data frame, e.g.,
# `check_data_numeric(mydata, vars)`. Others check the value of a single
# argument, and are named after what it should be, e.g., `check_number(width)`.
# `check_prep()` checks `mydata` as a whole, and tidies it ready for use.

#' Check input file and prepare data
#'
#' Workhorse used throughout openair to check data is in an appropriate state
#' for further analysis & plotting.
#'
#' @param mydata Input data from parent function
#'
#' @param vars The variables needed by the parent function. `mydata` is reduced
#'   to these columns, plus any `type` columns.
#'
#' @param type The conditioning variable(s) used by the parent function. These
#'   must either be columns of `mydata` or one of the built-in date-based types.
#'
#' @param remove_calms If `TRUE`, sets "calm" (`ws == 0`) `ws` and `wd` values
#'   to `NA`, and rounds `wd` to the nearest 10 degrees.
#'
#' @param remove_negative_ws If `TRUE`, sets negative wind speeds to `NA`.
#'
#' @param ws,wd The names of the wind speed and wind direction columns.
#'
#' @param require_data If `TRUE`, error if, after preparation, `mydata` has no
#'   rows or any of `vars` (other than `"date"`) contains only missing values.
#'   Used by plotting functions, which otherwise fail with unhelpful errors or
#'   return empty plots.
#'
#' @param call The execution environment of the calling function, used to
#'   report errors from `require_data`.
#'
#' @author David Carslaw
#' @noRd
check_prep <- function(
  mydata,
  vars,
  type,
  remove_calms = FALSE,
  remove_negative_ws = TRUE,
  ws = "ws",
  wd = "wd",
  require_data = FALSE,
  call = rlang::caller_env()
) {
  # ensure data is ungrouped
  mydata <- dplyr::ungroup(mydata)

  # variables to check for data if `require_data = TRUE`; recorded before
  # `vars` has any `type` columns added
  data_vars <- setdiff(vars, "date")

  # variables must be in the data; a `type` can also be one of the built-in
  # date-based types, which cutData() makes from `date` later
  matching <- c(
    vars %in% names(mydata),
    type %in% c(names(mydata), "default", date_types)
  )
  var_names <- c(vars, type)

  if (!all(matching)) {
    cli::cli_abort(
      "Can't find the variable(s): {.field {unique(var_names[!matching])}}.",
      call = call
    )
  }

  # keep any `type` columns already in the data (user-defined types must be,
  # as checked above; built-in date-based types are created later by cutData)
  vars <- unique(c(vars, intersect(type, names(mydata))))

  # just select data needed; `[` (not `[, ]`) so a single column stays a data
  # frame
  mydata <- mydata[vars]

  # remove rows with a missing site
  if ("site" %in% names(mydata)) {
    mydata <- mydata[!is.na(mydata$site), ]
  }

  # sometimes ratios are considered which can results in infinite values
  # make sure all infinite values are set to NA
  mydata[] <- lapply(mydata, function(x) {
    if (is.numeric(x)) {
      x[is.infinite(x)] <- NA
    }
    x
  })

  # remove negative wind speeds
  if (
    remove_negative_ws &&
      ws %in% vars &&
      is.numeric(mydata[[ws]]) &&
      any(mydata[[ws]] < 0, na.rm = TRUE)
  ) {
    cli::cli_warn("Wind speed < 0; removing negative data", call = call)
    mydata[[ws]][mydata[[ws]] < 0] <- NA
  }

  # tidy wind direction: remove out-of-range values, optionally remove calms
  # and round, and make north 360 rather than 0
  if (wd %in% vars && is.numeric(mydata[[wd]])) {
    # check for wd < 0 or > 360
    if (any(mydata[[wd]] < 0 | mydata[[wd]] > 360, na.rm = TRUE)) {
      cli::cli_warn(
        "Wind direction < 0 or > 360; removing these data.",
        call = call
      )
      mydata[[wd]][mydata[[wd]] < 0 | mydata[[wd]] > 360] <- NA
    }

    if (remove_calms) {
      if (ws %in% names(mydata)) {
        mydata[[wd]][mydata[[ws]] == 0] <- NA # set wd to NA where there are calms
        mydata[[ws]][mydata[[ws]] == 0] <- NA # remove calm ws
      }

      # round wd to the nearest 10 degrees (e.g., 5-15 becomes 10); data
      # already rounded are unaffected. Not done for windRose/pollutionRose
      mydata[[wd]] <- 10 * ceiling(mydata[[wd]] / 10 - 0.5)
    }

    # north is 360, not 0 (incl. angles < 5 rounded down above)
    mydata[[wd]][mydata[[wd]] == 0] <- 360
  }

  # make sure date is ordered in time if present
  if ("date" %in% vars) {
    # check if date is Date or POSIXct
    if (!inherits(mydata$date, "Date") && !inherits(mydata$date, "POSIXct")) {
      cli::cli_abort(
        c(
          "x" = "{.code mydata$date} is {.type {mydata$date}}.",
          "i" = "{.code mydata$date} must be {.type {as.Date(ISOdate(1,1,1))}} or {.type {ISOdate(1,1,1)}}."
        ),
        call = call
      )
    }

    # sort by date
    mydata <- dplyr::arrange(mydata, date)

    # make sure date is the first field
    if (names(mydata)[1] != "date") {
      mydata <- mydata[c("date", setdiff(names(mydata), "date"))]
    }

    # remove any rows with missing dates, with a warning
    ids <- which(is.na(mydata$date))
    if (length(ids) > 0) {
      mydata <- mydata[-ids, ]
      cli::cli_warn(
        "Missing dates detected, removing {length(ids)} lines.",
        call = call
      )
    }

    # daylight saving time can cause terrible problems - best avoided!!
    if (any(lubridate::dst(mydata$date))) {
      cli::cli_inform(
        c("i" = "Detected data with Daylight Saving Time."),
        call = call
      )
    }
  }

  # check there is something to plot, after any data have been removed above
  if (require_data) {
    check_data_present(mydata, data_vars, call = call)
  }

  # return data frame
  return(mydata)
}

#' Warn about unknown names in a list of options (e.g., from `breakOpts()`)
#'
#' Catches typos in plain lists, which would otherwise be silently ignored.
#' @param known The option names to accept.
#' @param arg The plotting function argument the options were given to.
#' @noRd
warn_unknown_opts <- function(x, known, arg, call = rlang::caller_env()) {
  unknown <- setdiff(names(x), known)
  if (length(unknown) > 0) {
    cli::cli_warn(
      "Ignoring unknown {.arg {arg}} option{?s}: {.val {unknown}}.",
      call = call
    )
  }
  invisible(x)
}

#' Check variables are present and numeric
#'
#' Non-numeric variables are coerced with a warning, but an error is raised if
#' coercion would turn any non-missing values into `NA` (e.g., dates or site
#' names).
#' @return `mydata`, with any coerced columns.
#' @noRd
check_data_numeric <- function(mydata, vars, call = rlang::caller_env()) {
  missing_vars <- setdiff(vars, names(mydata))
  if (length(missing_vars) > 0) {
    cli::cli_abort(
      "Can't find the variable{?s} {.field {missing_vars}} in {.arg mydata}.",
      call = call
    )
  }

  for (var in vars) {
    x <- mydata[[var]]

    if (is.numeric(x)) {
      next
    }

    x_num <- suppressWarnings(as.numeric(as.character(x)))
    failed <- is.na(x_num) & !is.na(x)

    if (any(failed)) {
      cli::cli_abort(
        c(
          "x" = "{.field {var}} must be numeric, not {.cls {class(x)}}.",
          "i" = "Values such as {.val {utils::head(unique(as.character(x[failed])), 3)}} could not be converted to numbers."
        ),
        call = call
      )
    }

    cli::cli_warn(
      "Converted {.field {var}} from {.cls {class(x)}} to numeric.",
      call = call
    )

    mydata[[var]] <- x_num
  }

  return(mydata)
}

#' Check there is data to plot
#'
#' Errors clearly if `mydata` has no rows, or any of `vars` contains only
#' missing values. Without this, plotting functions tend to fail deep inside
#' with unhelpful errors, or silently return empty plots.
#' @noRd
check_data_present <- function(mydata, vars, call = rlang::caller_env()) {
  if (nrow(mydata) == 0L) {
    cli::cli_abort(
      c(
        "x" = "{.arg mydata} has no rows, so there is nothing to plot.",
        "i" = "Check that any filtering (e.g., with {.fun selectByDate}) hasn't removed all of the data."
      ),
      call = call
    )
  }

  all_missing <- vars[vapply(
    vars,
    \(var) all(is.na(mydata[[var]])),
    logical(1)
  )]

  if (length(all_missing) > 0) {
    cli::cli_abort(
      c(
        "x" = "{.field {all_missing}} {cli::qty(length(all_missing))}contain{?s/} only missing values, so there is nothing to plot.",
        "i" = "Check that {cli::qty(length(all_missing))}{?this variable is/these variables are} measured for the site(s) and period in {.arg mydata}."
      ),
      call = call
    )
  }

  invisible(mydata)
}

#' Check an input is a data frame
#' @noRd
check_data_frame <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.data.frame(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a data frame, not {.obj_type_friendly {x}}.",
      call = call
    )
  }
  invisible(x)
}

#' Check for duplicate dates in `mydata`, within each `type`
#'
#' @param mydata Data input
#' @param type `type` from parent function
#' @param fn One of `cli::cli_warn` or `cli::cli_abort`
#' @noRd
check_data_duplicates <- function(mydata, type = NULL, fn = cli::cli_warn) {
  # n_distinct() hashes rows via vctrs; anyDuplicated.data.frame() pastes every
  # row into a string, which is ~400x slower on a million-row multi-site dataset
  keys <- mydata[c("date", type)]
  if (dplyr::n_distinct(keys) < nrow(keys)) {
    fn(
      c(
        "!" = "Duplicate dates detected in {.code mydata$date}.",
        "i" = "Are there multiple sites in {.arg mydata}? Use the {.arg type} argument to condition them separately."
      ),
      call = NULL
    )
  }
}

#' Check a percentage argument (e.g., `data.thresh` or `percentile`) is between
#' 0 and 100
#' @noRd
check_percentage <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (!is.numeric(x) || anyNA(x) || any(x < 0 | x > 100)) {
    cli::cli_abort(
      "{.arg {arg}} must be between {.val {0L}} and {.val {100L}}.",
      call = call
    )
  }
  invisible(x)
}

#' Check an argument is a fraction, e.g., `conf.int`
#'
#' Must be greater than 0 and at most 1. Suggests a fix if given a percentage.
#' @param single Must `x` be a single value?
#' @noRd
check_fraction <- function(
  x,
  single = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  is_num <- is.numeric(x) && length(x) > 0L && !anyNA(x)
  if (is_num && all(x > 0 & x <= 1) && (!single || length(x) == 1L)) {
    return(invisible(x))
  }

  what <- if (single) "a single number" else "one or more numbers"
  supplied <- if (is_num) "{.val {x}}" else "{.obj_type_friendly {x}}"
  # e.g., 95 rather than 0.95
  is_percent <- is_num && all(x > 1 & x <= 100)

  cli::cli_abort(
    c(
      "x" = paste0(
        "{.arg {arg}} must be ",
        what,
        " greater than 0 and at most 1, not ",
        supplied,
        "."
      ),
      "i" = if (is_percent) "Did you mean {.val {x / 100}}?"
    ),
    call = call
  )
}

#' Check an argument is a single number
#'
#' @param min,max The smallest and largest values allowed.
#' @param above The value `x` must be greater than, instead of `min`.
#' @param whole Must `x` be a whole number (see `is_whole()`)?
#' @param null Can `x` be `NULL`?
#' @noRd
check_number <- function(
  x,
  min = -Inf,
  max = Inf,
  above = -Inf,
  whole = FALSE,
  null = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (null && is.null(x)) {
    return(invisible(x))
  }

  is_number <- is.numeric(x) && length(x) == 1L && !is.na(x)
  if (
    is_number &&
      x >= min &&
      x <= max &&
      (x > above || above == -Inf) &&
      (!whole || is_whole(x))
  ) {
    return(invisible(x))
  }

  what <- if (whole) "single whole number" else "single number"
  limits <- if (above > -Inf && max < Inf) {
    paste(" greater than", above, "and at most", max)
  } else if (above > -Inf) {
    paste(" greater than", above)
  } else if (min > -Inf && max < Inf) {
    paste(" between", min, "and", max)
  } else if (min > -Inf) {
    paste(" of at least", min)
  } else if (max < Inf) {
    paste(" of at most", max)
  }
  or_null <- if (null) " or {.code NULL}"
  supplied <- if (is_number) "{x}" else "{.obj_type_friendly {x}}"

  cli::cli_abort(
    paste0(
      "{.arg {arg}} must be a ",
      what,
      limits,
      or_null,
      ", not ",
      supplied,
      "."
    ),
    call = call
  )
}

#' Check one or more arguments are `TRUE` or `FALSE`
#'
#' @param ... The arguments to check, e.g., `check_flags(smooth, plot)`.
#' @param null Can the arguments be `NULL`?
#' @noRd
check_flags <- function(..., null = FALSE, call = rlang::caller_env()) {
  args <- as.character(rlang::ensyms(...))
  values <- list(...)

  for (i in seq_along(args)) {
    arg <- args[i]
    x <- values[[i]]
    if (!rlang::is_bool(x) && !(null && is.null(x))) {
      options <- if (null) {
        "{.code TRUE}, {.code FALSE} or {.code NULL}"
      } else {
        "{.code TRUE} or {.code FALSE}"
      }
      cli::cli_abort(
        paste0(
          "{.arg {arg}} must be ",
          options,
          ", not {.obj_type_friendly {x}}."
        ),
        call = call
      )
    }
  }

  invisible()
}

#' Are all values whole numbers which can be stored as an integer?
#'
#' Larger numbers become `NA` when passed to C++ code, which can crash R.
#' @noRd
is_whole <- function(x) {
  rlang::is_integerish(x, finite = TRUE) && all(abs(x) <= .Machine$integer.max)
}

#' Check an argument is one or more whole numbers
#'
#' @param min The smallest value allowed.
#' @noRd
check_whole_numbers <- function(
  x,
  min = 1,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if (is.numeric(x) && length(x) > 0L && is_whole(x) && all(x >= min)) {
    return(invisible(x))
  }

  supplied <- if (is.numeric(x) && length(x) > 0L) {
    "{.val {x}}"
  } else {
    "{.obj_type_friendly {x}}"
  }

  cli::cli_abort(
    paste0(
      "{.arg {arg}} must be one or more whole numbers of at least ",
      min,
      ", not ",
      supplied,
      "."
    ),
    call = call
  )
}

#' Check an argument is `NULL` or the name of a time zone
#'
#' Unknown time zones are otherwise silently treated as UTC.
#' @noRd
check_timezone <- function(
  x,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  check_string(x, null = TRUE, arg = arg, call = call)

  # some systems have no list of time zones to check against
  known <- suppressWarnings(OlsonNames())
  if (!is.null(x) && length(known) > 0L && !x %in% known) {
    cli::cli_abort(
      c(
        "x" = "{.arg {arg}} {.val {x}} is not a known time zone.",
        "i" = "See {.fun OlsonNames} for the options, e.g., {.val Europe/London}."
      ),
      call = call
    )
  }

  invisible(x)
}

#' Check an argument is a single string, e.g., a column name
#'
#' @param null Can `x` be `NULL`?
#' @noRd
check_string <- function(
  x,
  null = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  if ((null && is.null(x)) || rlang::is_string(x)) {
    return(invisible(x))
  }

  or_null <- if (null) " or {.code NULL}"
  supplied <- if (is.character(x) && length(x) > 1L) {
    "{.val {x}}"
  } else {
    "{.obj_type_friendly {x}}"
  }

  cli::cli_abort(
    paste0(
      "{.arg {arg}} must be a single string",
      or_null,
      ", not ",
      supplied,
      "."
    ),
    call = call
  )
}

#' Normalise a user-supplied `type`, so that no conditioning is always `NULL`
#'
#' `"default"` is still accepted from users for backwards compatibility, and is
#' dropped here, e.g., `"default"` becomes `NULL` and `c("default", "season")`
#' becomes `"season"`.
#' @noRd
normalise_type <- function(type) {
  type <- setdiff(type, "default")
  if (length(type) == 0L) NULL else type
}

#' Convert `NA` to `NULL`, for optional arguments which used to default to `NA`
#'
#' `NA` is deprecated, so gives a warning naming the function the user called.
#' Data frames, and vectors with any values which aren't `NA`, are unchanged.
#' To drop support for `NA`, remove this function and all calls to it.
#' @param env,user_env See `deprecate_arg()`.
#' @noRd
na_to_null <- function(
  x,
  arg = rlang::caller_arg(x),
  env = rlang::caller_env(),
  user_env = rlang::caller_env(2)
) {
  if (!is.atomic(x) || length(x) == 0L || !all(is.na(x))) {
    return(x)
  }

  fn <- calling_function(env)
  lifecycle::deprecate_warn(
    when = "3.3.0",
    what = I(paste0(
      "Using `",
      arg,
      " = NA`",
      if (!is.null(fn)) paste0(" in `", fn, "()`")
    )),
    with = I(paste0("`", arg, " = NULL`")),
    env = rlang::ns_env("openair"),
    user_env = user_env
  )

  NULL
}

#' The name of the function with environment `env`, or `NULL` if it isn't known
#' (e.g., if called with `do.call()`)
#' @noRd
calling_function <- function(env) {
  call <- rlang::frame_call(env)
  if (rlang::is_call(call)) rlang::call_name(call)
}

#' Check no more than `max` conditioning variables are passed to `type`
#'
#' Most plotting functions can facet by up to two types.
#' @noRd
check_type <- function(type, max = 2L, call = rlang::caller_env()) {
  if (length(type) > max) {
    cli::cli_abort(
      c(
        "x" = "{.arg type} can have at most {max} value{?s}, not {length(type)}.",
        "i" = "You supplied {.val {type}}."
      ),
      call = call
    )
  }

  invisible(type)
}

# ---- 3. Plotting arguments --------------------------------------------------

#' Warn that an argument of an openair function is deprecated
#'
#' A wrapper around [lifecycle::deprecate_warn()] that names the openair
#' function the user called, e.g., "The `key` argument of `polarPlot()` is
#' deprecated as of openair 3.0.0. Please use the `key.position` argument
#' instead."
#'
#' @param when The openair version in which `arg` was deprecated.
#' @param arg,with The deprecated argument and, optionally, its replacement.
#' @param details Further detail, passed to [lifecycle::deprecate_warn()].
#' @param env The environment of the openair function the user called, used to
#'   name it.
#' @param user_env The environment it was called from, so lifecycle can tell
#'   whether the user or a package used the deprecated argument.
#' @noRd
deprecate_arg <- function(
  when,
  arg,
  with = NULL,
  details = NULL,
  env = rlang::caller_env(),
  user_env = rlang::caller_env(2)
) {
  fn <- calling_function(env)

  # e.g., if called with `do.call()`, the function's name isn't known
  if (is.null(fn)) {
    what <- I(paste0("The `", arg, "` argument"))
    with <- if (!is.null(with)) I(paste0("the `", with, "` argument"))
  } else {
    what <- paste0(fn, "(", arg, ")")
    with <- if (!is.null(with)) paste0(fn, "(", with, ")")
  }

  lifecycle::deprecate_warn(
    when = when,
    what = what,
    with = with,
    details = details,
    env = rlang::ns_env("openair"),
    user_env = user_env
  )
}

#' Handle the deprecated `key.header` and `key.footer` arguments
#'
#' @return `key.title`, or `key.header` and `key.footer` pasted together if
#'   either was used.
#' @noRd
check_key_header <- function(
  key.title,
  extra.args,
  env = rlang::caller_env(),
  user_env = rlang::caller_env(2)
) {
  if (uses_key_header(extra.args)) {
    deprecate_arg(
      "3.0.0",
      if ("key.header" %in% names(extra.args)) "key.header" else "key.footer",
      with = "key.title",
      details = "`key.header` and `key.footer` are pasted together as the legend title.",
      env = env,
      user_env = user_env
    )
    key.title <- paste(
      c(extra.args$key.header, extra.args$key.footer),
      collapse = "\n"
    )
  }
  key.title
}

#' Are the deprecated `key.header`/`key.footer` arguments being used?
#'
#' Functions whose `key.title` has a lazy default or which check
#' `missing(key.title)` should only call `check_key_header()` if this is `TRUE`,
#' as calling it forces `key.title`.
#' @noRd
uses_key_header <- function(extra.args) {
  any(c("key.header", "key.footer") %in% names(extra.args))
}

#' Handle the deprecated `key` argument, and validate `key.position`
#' @noRd
check_key_position <- function(
  key.position,
  key,
  call = rlang::caller_env(),
  user_env = rlang::caller_env(2)
) {
  if (!is.null(key)) {
    deprecate_arg(
      "3.0.0",
      "key",
      with = "key.position",
      details = 'Use `key.position = "none"` to remove the legend.',
      env = call,
      user_env = user_env
    )

    if (isFALSE(key)) {
      key.position <- "none"
    }
  }
  key.position <- rlang::arg_match(
    key.position,
    c("top", "bottom", "left", "right", "none"),
    error_call = call
  )

  key.position
}

#' Capture `...` from plotting functions, remapping lattice/base parameters
#'
#' Parameters with a ggplot2 equivalent (e.g., `col`, `cex`) are renamed (and
#' transformed if needed), and those without (e.g., `mar`) are dropped, with
#' warnings for both. `x.relation`/`y.relation` are converted to `scales`.
#' @return A named list of the remapped arguments.
#' @noRd
capture_dots <- function(...) {
  # capture the args as a list
  extra.args <- rlang::list2(...)

  # conversions from lattice to ggplot2
  lattice_map <- list(
    pch = list(to = "shape", transform = NULL),
    col = list(to = "colour", transform = NULL),
    bg = list(to = "fill", transform = NULL),
    cex = list(to = "size", transform = function(x) x * 5),
    lty = list(to = "linetype", transform = NULL),
    lwd = list(to = "linewidth", transform = NULL),
    font = list(to = "fontface", transform = NULL),
    fontfamily = list(to = "family", transform = NULL),
    main = list(to = "title", transform = NULL),
    sub = list(to = "caption", transform = NULL),
    layout = list(to = c("ncol", "nrow"), transform = function(x) {
      list(ncol = x[1], nrow = x[2])
    })
  )

  # parameters that do not cleanly map onto ggplot2
  lattice_only <- c(
    "fin",
    "pin",
    "adj",
    "srt",
    "mgp",
    "mar",
    "oma",
    "xpd",
    "las",
    "tcl"
  )

  # get args that can be converted to ggplot2 in ...
  found_convertible <- names(extra.args)[
    names(extra.args) %in% names(lattice_map)
  ]

  # if any params are going to be converted, warn about this
  if (length(found_convertible) > 0) {
    bullets <- vapply(
      found_convertible,
      function(p) {
        cli::format_inline(
          "{.arg {p}} {cli::symbol$arrow_right} {.arg {lattice_map[[p]]$to}}"
        )
      },
      character(1)
    )
    names(bullets) <- rep("*", length(bullets))
    cli::cli_warn(c(
      "The following {.pkg lattice}/{.pkg base} graphical parameters will be \\
      converted to {.pkg ggplot2} equivalents:",
      bullets
    ))
  }

  # if any params are not converted, also warn
  found_no_equivalent <- names(extra.args)[names(extra.args) %in% lattice_only]
  if (length(found_no_equivalent) > 0) {
    cli::cli_warn(c(
      "The following {.pkg lattice}/{.pkg base} graphical parameters have \\
      no {.pkg ggplot2} equivalent and will be ignored. Some of these \\
      parameters may have equivalents within {.fun ggplot2::theme}.",
      purrr::map_vec(
        found_no_equivalent,
        \(p) {
          cli::format_inline("{.arg {p}}")
        }
      ) |>
        stats::setNames(rep("*", length(found_no_equivalent)))
    ))
  }

  # transform args
  for (param in names(lattice_map)) {
    if (param %in% names(extra.args)) {
      mapping <- lattice_map[[param]]
      value <- extra.args[[param]]
      transformed <- if (!is.null(mapping$transform)) {
        mapping$transform(value)
      } else {
        stats::setNames(list(value), mapping$to)
      }
      if (is.list(transformed) && !is.null(names(transformed))) {
        for (nm in names(transformed)) {
          extra.args[[nm]] <- transformed[[nm]]
        }
      } else {
        extra.args[[mapping$to]] <- transformed
      }
      extra.args[[param]] <- NULL
    }
  }

  # delete unmappable args
  extra.args[found_no_equivalent] <- NULL

  # Resolve x.relation / y.relation -> scales
  if (any(c("x.relation", "y.relation") %in% names(extra.args))) {
    x_rel <- extra.args[["x.relation"]] %||% "same"
    y_rel <- extra.args[["y.relation"]] %||% "same"

    scales_val <- dplyr::case_when(
      x_rel == "free" & y_rel == "free" ~ "free",
      x_rel == "free" & y_rel == "same" ~ "free_x",
      x_rel == "same" & y_rel == "free" ~ "free_y",
      .default = "fixed"
    )

    if (is.null(extra.args[["scales"]])) {
      extra.args[["scales"]] <- scales_val
      cli::cli_warn(c(
        "{.arg x.relation}/{.arg y.relation} converted to \\
        {.code scales = {.val {scales_val}}} for {.fun ggplot2::facet_wrap} \\
        or {.fun ggplot2::facet_grid}."
      ))
    }

    extra.args[["x.relation"]] <- NULL
    extra.args[["y.relation"]] <- NULL
  }

  extra.args
}

# ---- 4. Dates and times -----------------------------------------------------

#' The first/last year or month of a vector of dates, as a number
#' @noRd
get_first_year <- function(dat) {
  as.numeric(format(min(dat, na.rm = TRUE), "%Y"))
}

#' @rdname get_first_year
#' @noRd
get_last_year <- function(dat) {
  as.numeric(format(max(dat, na.rm = TRUE), "%Y"))
}

#' @rdname get_first_year
#' @noRd
get_first_month <- function(dat) {
  as.numeric(format(min(dat, na.rm = TRUE), "%m"))
}

#' @rdname get_first_year
#' @noRd
get_last_month <- function(dat) {
  as.numeric(format(max(dat, na.rm = TRUE), "%m"))
}

#' Find the dominant time interval in a vector of dates/times
#'
#' Finds the most common difference between consecutive unique, sorted
#' timestamps. Small floating-point noise is rounded, and common intervals (1
#' min, 1 hour, 1 day, 1 month, 1 year) are detected. Other intervals are
#' returned in seconds (e.g., "15 sec").
#'
#' @param dates A vector of Date or POSIXt timestamps.
#' @param return_seconds If `TRUE`, return the interval as a number of seconds
#'   instead.
#' @return A string describing the interval, compatible with [seq()], or a
#'   number of seconds if `return_seconds = TRUE`.
#' @noRd
find_time_interval <- function(dates, return_seconds = FALSE) {
  # make sure data in POSIXct format
  if (inherits(dates, "Date")) {
    dates <- as.POSIXct(dates)
  }

  # not enough data to find an interval
  if (length(dates) < 2) {
    if (return_seconds) {
      return(1)
    }
    return("1 sec")
  }

  # differences between sorted unique dates, rounded to 3 decimal places to
  # avoid floating point noise
  d_sorted <- sort(unique(dates))
  diffs <- diff(as.numeric(d_sorted))
  diffs_rounded <- round(diffs, 3)

  # the most common interval (smallest, if tied); tabulate() avoids the
  # factor conversion in table(), which dominated run time on large data
  intervals <- sort(unique(diffs_rounded))
  mode_seconds <- intervals[which.max(tabulate(match(
    diffs_rounded,
    intervals
  )))]

  if (return_seconds) {
    return(mode_seconds)
  }

  # convert to a string compatible with seq()
  if (abs(mode_seconds - 86400) < 10) {
    return("1 day")
  }
  if (abs(mode_seconds - 3600) < 5) {
    return("1 hour")
  }
  if (abs(mode_seconds - 60) < 1) {
    return("1 min")
  }

  days <- mode_seconds / 86400
  if (days >= 28 && days <= 31) {
    return("1 month")
  }
  if (days >= 365 && days <= 366) {
    return("1 year")
  }

  # no common interval matched
  return(paste(mode_seconds, "sec"))
}

#' Strictly coerce a single user-supplied date to a date-time
#'
#' Accepts a single `Date`, `POSIXt` or character date. Character dates are
#' parsed strictly in time zone `tz`, using the first of `formats` that matches
#' the whole string; `Date`s become midnight in `tz`; `POSIXt`s are returned as
#' `POSIXct`, keeping their own time zone. Anything else, or a string matching none of `formats`, is an error.
#'
#' When `end_of_period = TRUE`, a date with no time is extended to the last
#' second of the smallest period it specifies (the whole day for a `Date` or
#' "%Y-%m-%d", the whole month for "%Y-%m", etc.), e.g., for an inclusive end
#' date.
#' @noRd
as_strict_datetime <- function(
  x,
  formats,
  tz,
  end_of_period = FALSE,
  arg = rlang::caller_arg(x),
  call = rlang::caller_env()
) {
  # capture the argument name before `x` is modified below
  force(arg)

  if (length(x) != 1L || is.na(x)) {
    cli::cli_abort(
      "{.arg {arg}} must be a single date, not {.obj_type_friendly {x}}.",
      call = call
    )
  }

  # the period to extend by if `end_of_period = TRUE`; NULL if there's a time
  period <- NULL

  if (inherits(x, "POSIXt")) {
    out <- as.POSIXct(x)
  } else if (inherits(x, "Date")) {
    out <- lubridate::make_datetime(
      lubridate::year(x),
      lubridate::month(x),
      lubridate::day(x),
      tz = tz
    )
    period <- lubridate::days(1)
  } else if (is.character(x)) {
    # strict parsing; the first format matching the whole string is used
    x <- trimws(x)
    out <- as.POSIXct(NA)
    for (fmt in formats) {
      out <- lubridate::parse_date_time(
        x,
        orders = fmt,
        exact = TRUE,
        tz = tz,
        quiet = TRUE
      )
      if (!is.na(out)) {
        period <- format_resolution(fmt)
        break
      }
    }
  } else {
    out <- as.POSIXct(NA)
  }

  if (is.na(out)) {
    cli::cli_abort(
      c(
        "x" = "Could not parse {.arg {arg}} date {.val {format(x)}}.",
        "i" = "Use a {.cls Date}, a {.cls POSIXct}, or a string in one of these formats: {.val {formats}}."
      ),
      call = call
    )
  }

  if (end_of_period && !is.null(period)) {
    out <- out + period - lubridate::seconds(1)
  }

  out
}

#' The smallest period specified by a strptime format (e.g., a day for
#' "%Y-%m-%d", a month for "%Y-%m"), or `NULL` if it includes a time of day
#' @noRd
format_resolution <- function(fmt) {
  fmt <- gsub("%%", "", fmt, fixed = TRUE)
  has <- function(codes) grepl(paste0("%O?[", codes, "]"), fmt)
  if (has("HIMSTRXcpkl")) {
    NULL
  } else if (has("dejDFx")) {
    lubridate::days(1)
  } else if (has("mbBh")) {
    lubridate::period(1, "month")
  } else {
    lubridate::years(1)
  }
}

# ---- 5. Applying functions to data ------------------------------------------

#' Flexibly map a function over a data frame, split by `type`
#'
#' If `fun` returns a data frame, the `type` columns are re-appended to it.
#' Other outputs are returned as-is.
#'
#' @param mydata A `data.frame` to split.
#' @param type Column or columns to split by, or `NULL` to apply `fun` to all of
#'   `mydata` without adding any columns; note that this function does not run
#'   [cutData()] itself.
#' @param fun The function to apply; should be a function of a data frame.
#' @param .row_bind Bind the results into a single data frame? If `FALSE`, a
#'   list is returned.
#' @param .progress Show a progress bar?
#' @noRd
#' @examples
#' map_type(openairmaps::polar_data, fun = head, type = c("site", "site_type"))
map_type <- function(
  mydata,
  type,
  fun,
  .row_bind = TRUE,
  .progress = FALSE
) {
  # no conditioning: apply `fun` once, adding no columns
  if (is.null(type)) {
    out <- fun(mydata)
    return(if (.row_bind) out else list(out))
  }

  out <-
    purrr::map(
      .x = split(mydata, mydata[type], drop = TRUE),
      .f = function(df) {
        out <- fun(df)
        if (is.data.frame(out)) {
          # one copy of this group's `type` values per row, even if zero rows
          out[type] <- df[rep(1L, nrow(out)), type, drop = FALSE]
        }
        return(out)
      },
      .progress = .progress
    )

  if (.row_bind) {
    out <-
      out |>
      dplyr::bind_rows() |>
      dplyr::relocate(dplyr::any_of(type))
  }

  return(out)
}

#' Join two data frames by their `type` columns
#'
#' `by = NULL` in dplyr joins means "join by all common columns", not "no
#' keys". When `type` is `NULL` (no conditioning), each side should be a single
#' group, so this cross joins them instead.
#'
#' @param join A dplyr mutating join, e.g., `dplyr::left_join`.
#' @param ... Passed to `join` or [dplyr::cross_join()], e.g., `suffix`.
#' @noRd
join_by_type <- function(join, x, y, type, ...) {
  if (is.null(type)) {
    dplyr::cross_join(x, y, ...)
  } else {
    join(x, y, by = type, ...)
  }
}

#' Fill missing values in a monthly ts object using lm per calendar month
#'
#' For each calendar month, fits a linear model of value ~ time index using
#' available observations, then predicts at missing positions. Falls back to
#' the single observed value (1 obs) or the overall mean (0 obs).
#'
#' @param myts A `ts` object with frequency 12.
#' @param pollutant Character string naming the pollutant, used in the message.
#' @noRd
fill_ts_gaps <- function(myts, pollutant) {
  n_missing <- sum(is.na(myts))
  cli::cli_inform(c(
    "!" = "{n_missing} missing monthly value{?s} found in {.field {pollutant}}.",
    "i" = "{cli::qty(n_missing)}{?Gap/Gaps} filled using a linear model fitted per calendar month before deseasonalising."
  ))
  overall_mean <- mean(myts, na.rm = TRUE)
  filled <- dplyr::tibble(
    value = as.numeric(myts),
    month = stats::cycle(myts),
    t = seq_along(myts)
  ) |>
    tidyr::nest(.by = "month") |>
    dplyr::mutate(
      pred = purrr::map(.data$data, function(d) {
        obs <- dplyr::filter(d, !is.na(.data$value))
        fitted <- if (nrow(obs) >= 2) {
          as.numeric(stats::predict(
            stats::lm(value ~ t, data = obs),
            newdata = d
          ))
        } else {
          rep(if (nrow(obs) == 1) obs$value else overall_mean, nrow(d))
        }
        dplyr::mutate(d, pred = fitted)
      })
    ) |>
    dplyr::select("pred") |>
    tidyr::unnest("pred") |>
    dplyr::arrange(.data$t) |>
    dplyr::mutate(
      value = dplyr::if_else(is.na(.data$value), .data$pred, .data$value)
    ) |>
    dplyr::pull("value")
  myts[] <- filled
  myts
}

#' Simple block bootstrap, overlapping blocks, no wrap-around, no matching of
#' ends
#'
#' @param n Length of data.
#' @param b Bootstrap replicates.
#' @param block_length Length of each block.
#' @return An `n` by `b` matrix of indices.
#' @noRd
samp_boot_block <- function(n, b, block_length = 20) {
  nblocks <- ceiling(n / block_length)
  x <- sample.int((n - block_length + 1), b * nblocks, replace = TRUE)
  dim(x) <- c(nblocks, b)
  apply(x, 2, function(y, L) (0:(L - 1)) + rep(y, each = L), L = block_length)[
    1:n,
  ]
}

# ---- 6. Vector helpers ------------------------------------------------------

#' Format numbers as English ordinals, e.g., 1st, 2nd, 3rd, 11th, 95th
#'
#' Non-whole numbers take "th", e.g., "99.5th".
#' @noRd
ordinal <- function(x) {
  n <- abs(x) %% 100
  suffix <- dplyr::case_when(
    n %in% 11:13 ~ "th",
    n %% 10 == 1 ~ "st",
    n %% 10 == 2 ~ "nd",
    n %% 10 == 3 ~ "rd",
    .default = "th"
  )
  paste0(x, suffix)
}

#' Round to the nearest multiple of `accuracy` (from plyr)
#' @noRd
round_any <- function(x, accuracy, f = round) {
  f(x / accuracy) * accuracy
}

#' Round values to as few decimal places as possible while keeping all unique
#' values distinct
#' @noRd
round_safely <- function(x, n = 10, n_min = 0) {
  progress <- TRUE
  while (progress && n >= n_min) {
    new_x <- round(x, n)
    if (length(unique(new_x)) != length(unique(x))) {
      progress <- FALSE
    } else {
      x <- new_x
      n <- n - 1
    }
  }
  x
}

#' Pad a set of numbers with leading zeroes to a consistent width
#'
#' @param n The width to pad to; defaults to the widest value of `y`.
#' @noRd
pad_string <- function(y, n = NULL) {
  y <- as.character(y)
  n <- n %||% max(nchar(y))
  paste0(strrep("0", pmax(n - nchar(y), 0)), y)
}
