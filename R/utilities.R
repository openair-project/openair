# these are pre-defined type that need a field "date"; used by cutData
dateTypes <- c(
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

# get date components
get_first_year <- function(dat) {
  as.numeric(format(min(dat, na.rm = TRUE), "%Y"))
}
get_last_year <- function(dat) {
  as.numeric(format(max(dat, na.rm = TRUE), "%Y"))
}
get_first_month <- function(dat) {
  as.numeric(format(min(dat, na.rm = TRUE), "%m"))
}
get_last_month <- function(dat) {
  as.numeric(format(max(dat, na.rm = TRUE), "%m"))
}

#' Find the dominant time interval in a vector of dates/times
#'
#' Inspect a vector of Date or POSIXt objects and return a human-readable
#' description of the most common difference between consecutive unique,
#' sorted timestamps. Small floating-point noise is rounded and common
#' intervals (1 sec, 1 min, 1 hour, 1 day, 1 month, 1 year) are detected.
#' For uncommon intervals the function returns the interval in seconds
#' (e.g. "15 sec").
#'
#' @param dates A vector of Date or POSIXt timestamps.
#' @return A character string describing the detected interval.
#' @noRd
find_time_interval <- function(dates, return.seconds = FALSE) {
  # make sure data in POSIXct format
  if (inherits(dates, "Date")) {
    dates <- as.POSIXct(dates)
  }
  # 1. Safety check for insufficient data
  if (length(dates) < 2) {
    if (return.seconds) {
      return(1)
    } # Return numeric 1 if requested
    return("1 sec")
  }

  # 2. Sort and unique to prepare for diff
  d_sorted <- sort(unique(dates))

  # 3. Calculate differences
  # Round to 3 decimal places to avoid floating point noise
  diffs <- diff(as.numeric(d_sorted))
  diffs_rounded <- round(diffs, 3)

  # 4. Find the mode (most common interval)
  mode_seconds <- as.numeric(names(which.max(table(diffs_rounded))))

  # --- NEW: Early return if numeric seconds requested ---
  if (return.seconds) {
    return(mode_seconds)
  }

  # 5. Convert to string format compatible with seq() (if return.seconds = FALSE)
  if (abs(mode_seconds - 86400) < 10) {
    return("1 day")
  }
  if (abs(mode_seconds - 3600) < 5) {
    return("1 hour")
  }
  if (abs(mode_seconds - 60) < 1) {
    return("1 min")
  }

  # Logic for Month/Year
  days <- mode_seconds / 86400
  if (days >= 28 && days <= 31) {
    return("1 month")
  }
  if (days >= 365 && days <= 366) {
    return("1 year")
  }

  # Default fallback if no special interval is matched
  return(paste(mode_seconds, "sec"))
}

# simple rounding function from plyr
round_any <- function(x, accuracy, f = round) {
  f(x / accuracy) * accuracy
}

# function to check variables are present and numeric. non-numeric variables are coerced
# with a warning, but an error is raised if coercion would turn any non-missing
# values into NA (e.g., dates or site names)
check_numeric <- function(mydata, vars, call = rlang::caller_env()) {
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
          "i" = "Values such as {.val {head(unique(as.character(x[failed])), 3)}} could not be converted to numbers."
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

# error clearly if there is no data to plot: `mydata` has no rows, or any of
# `vars` contains only missing values. Without this, plotting functions tend to
# fail deep inside with unhelpful errors, or silently return empty plots.
check_has_data <- function(mydata, vars, call = rlang::caller_env()) {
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

# function to check that no more than `max` conditioning variables have been
# passed to `type`. Most plotting functions can facet by up to two types.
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

#' Function to check if duplicate dates are present in mydata by type
#' @param mydata Data input
#' @param type `type` from parent function
#' @param fn One of `cli::cli_warn` or `cli::cli_abort`
#' @noRd
check_duplicate_rows <- function(mydata, type = NULL, fn = cli::cli_warn) {
  if (is.null(type)) {
    flag <- length(mydata$date) != length(unique(mydata$date))
  } else {
    flag <-
      split(mydata, mydata[type], drop = TRUE) |>
      purrr::map_vec(function(x) {
        dates <- x$date
        unique_dates <- unique(x$date)
        length(dates) != length(unique_dates)
      }) |>
      any()
  }

  if (flag) {
    fn(
      c(
        "!" = "Duplicate dates detected in {.code mydata$date}.",
        "i" = "Are there multiple sites in {.arg mydata}? Use the {.arg type} argument to condition them separately."
      ),
      call = NULL
    )
  }
}

#' Flexibly map a function over a dataframe using `type` to split. The `type`
#' columns are always re-appended if the output is a dataframe.
#'
#' @param mydata A `data.frame` to split
#'
#' @param type Column or columns to split by; note that this function does not
#'   run [cutData()] itself.
#'
#' @param fun The function to apply; should be a function of a dataframe.
#'
#' @param .include_default If `default` is the only `type`, should any of the
#'   splitting actually happen? If `FALSE`, no `default` column will be
#'   returned.
#'
#' @param .progress Show a progress bar?
#'
#' @param fun A function
#'
#' @noRd
#' @examples
#' map_type(openairmaps::polar_data, fun = head, type = c("site", "site_type"))
map_type <- function(
  mydata,
  type,
  fun,
  .include_default = FALSE,
  .row_bind = TRUE,
  .progress = FALSE
) {
  if ((all(type == "default") || is.null(type)) && !.include_default) {
    return(fun(mydata))
  }

  out <-
    purrr::map(
      .x = split(mydata, mydata[type], drop = TRUE),
      .f = function(df) {
        out <- fun(df)
        out[type] <- df[1, type, drop = TRUE]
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

#' pad out a set of numbers with zeroes to create consistent width
#' @noRd
pad_string <- function(y, n = NULL) {
  y <- as.character(y)
  n <- n %||% max(nchar(y))
  while (any(nchar(y) < n)) {
    id <- nchar(y) < n
    y[id] <- paste("0", y[id], sep = "")
  }
  y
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
  val_str <- sprintf(
    "%d missing monthly value%s found in '%s'.",
    n_missing,
    if (n_missing == 1) "" else "s",
    pollutant
  )
  gap_str <- sprintf(
    "%s filled using a linear model fitted per calendar month before deseasonalising.",
    if (n_missing == 1) "Gap" else "Gaps"
  )
  cli::cli_inform(c("!" = val_str, "i" = gap_str))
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

#' Simple block bootstrap, overlapping blocks, no wrap-around,
#' no matching of ends
#' @param n length of data
#' @param b bootstrap replicates
#' @noRd
samp_boot_block <- function(n, b, block_length = 20) {
  nblocks <- ceiling(n / block_length)
  x <- sample.int((n - block_length + 1), b * nblocks, replace = TRUE)
  dim(x) <- c(nblocks, b)
  apply(x, 2, function(y, L) (0:(L - 1)) + rep(y, each = L), L = block_length)[
    1:n,
  ]
}

# check use of deprecated key.header and key.footer
check_key_header <- function(key.title, extra.args) {
  if (uses_key_header(extra.args)) {
    cli::cli_warn(
      "{.arg key.header} and {.arg key.footer} are deprecated. Please use {.arg key.title} to set a single legend name."
    )
    key.title <- paste(extra.args$key.header, extra.args$key.footer, sep = "\n")
  }
  key.title
}

# are the deprecated key.header/key.footer args being used? Functions whose
# `key.title` has a lazy default or which check `missing(key.title)` should
# only call `check_key_header()` if this is `TRUE`, as calling it forces
# `key.title`.
uses_key_header <- function(extra.args) {
  any(c("key.header", "key.footer") %in% names(extra.args))
}

# check use of deprecated key arg
check_key_position <- function(key.position, key) {
  if (!is.null(key)) {
    cli::cli_warn(
      'The {.arg key} argument is deprecated. Please use {.code key.position = "none"} to remove a legend.'
    )

    if (isFALSE(key)) {
      key.position <- "none"
    }
  }
  key.position <- rlang::arg_match(
    key.position,
    c("top", "bottom", "left", "right", "none")
  )

  key.position
}

# function to get ... from plotting functions and remap parameters to ggplot2
# parameter names, with warnings about any parameters that are being remapped or
# ignored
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

# Recycle helper
recycle_to_length <- function(x, n, expect1 = FALSE) {
  if (length(x) == n) {
    return(x)
  }
  if (length(x) == 1) {
    return(rep(x, n))
  }

  if (expect1) {
    cli::cli_abort(
      "Length mismatch: argument must be length {.val {1}} or the same length as {.arg h}/{.arg v}."
    )
  } else {
    while (length(x) < n) {
      x <- c(x, x)
    }
    x <- x[seq_len(n)]
  }
  x
}

# Round values to the point in which they're no longer unique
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

#' Strictly coerce a single user-supplied date to a date-time
#'
#' Accepts a single `Date`, `POSIXct` or character date. Character dates are
#' parsed strictly in time zone `tz`, using the first of `formats` that matches
#' the whole string; `Date`s become midnight in `tz`; `POSIXct`s are returned
#' as-is. Anything else, or a string matching none of `formats`, is an error.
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
    out <- x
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
  if (has("HIMSTRpkl")) {
    NULL
  } else if (has("dejDFx")) {
    lubridate::days(1)
  } else if (has("mbBh")) {
    lubridate::period(1, "month")
  } else {
    lubridate::years(1)
  }
}
