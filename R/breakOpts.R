#' Define `breaks` options for `openair` plots
#'
#' This function provides a convenient way to set default options for `breaks`
#' arguments in `openair` plots, which cut continuous colour scales into
#' discrete bins.
#'
#' @param breaks,labels If a categorical colour scale is required, `breaks`
#'   should be specified. This can be either of:
#'
#'   - A single value, which will use the strategy specified by `method` to
#'   bin the scale. By default, this uses the same logic as [cutData()], which
#'   splits the scale into quantiles.
#'
#'   - A numeric vector, which will define the specific breakpoints. For
#'   example, `c(0, 50, 100)` will bin the data into `0 to 50`, `50 to 100`, and
#'   so on. If `breaks` does not cover the full range of the data, the outer
#'   limits will be extended so that the full colour scale is covered while
#'   retaining the desired number of breaks.
#'
#'   By default, `breaks` will generate nicely formatted labels for each
#'   category. The `labels` argument overrides this - for example, a user could
#'   define `breaks = 3, labels = c("low", "medium", "high")`. Care should be
#'   taken to provide the appropriate number of `labels` - it should always be
#'   equal to the number of bins, or one less than the number of breakpoints.
#'
#' @param method When `breaks` is a single number (e.g., `breaks = 5`), `method`
#'   controls how this value is used to create breaks. Can be one of:
#'
#'   - `"number"` - splits the range into *n* quantiles (i.e., bins with roughly
#'   the same number of measurements in them). This is equivalent to
#'   [cutData()].
#'
#'   - `"interval"` - splits the range into *n* bins of equal width.
#'
#'   - `"width"` - splits the range into bins of width *n*, starting and ending
#'   on multiples of *n* (e.g., `breaks = 10` gives `0 to 10`, `10 to 20`, and
#'   so on).
#'
#'   - `"pretty"` - splits the range into *approximately* *n* bins with
#'   aesthetically pleasing breakpoints using [pretty()].
#'
#'   - `"wd"` - splits the range into wind direction bins by passing it
#'   to [cutData()]. Note that this option requires `breaks` to be one of `4`,
#'   `8`, `16` or `32` and ignores all other arguments.
#'
#' @param max.bins If `max.bins` is set, only that number of bins will ever be
#'   created. For example, if `breaks = c(0, 10, 20, 30, 40, 50)` and `max.bins
#'   = 3`, `breaks` will be set to `c(0, 10, 20, 50)` to ensure only three bins
#'   are made.
#'
#' @param include.lowest logical, indicating if an `x[i]` equal to the lowest
#'   (or highest, for `right = FALSE`) 'breaks' value should be included. If
#'   `NULL`, defaults to `TRUE`.
#'
#' @param right logical, indicating if the intervals should be closed on the
#'   right (and open on the left) or vice versa. If `NULL`, defaults to `TRUE`.
#'
#' @param dig.lab Integer which is used when labels are not given. It determines
#'   the number of digits used in formatting the break numbers. If `NULL`, the
#'   labels will use the minimum number of decimal places possible to ensure the
#'   breakpoints are unique, dropping all trailing zeroes.
#'
#' @return A list of options that can be passed to the `breaks` argument of
#'   plotting functions like [polarPlot()].
#'
#' @export
breakOpts <- function(
  breaks = NULL,
  labels = NULL,
  method = c("number", "interval", "width", "pretty", "wd"),
  max.bins = NULL,
  include.lowest = NULL,
  right = NULL,
  dig.lab = NULL
) {
  method <- rlang::arg_match(method, multiple = FALSE)
  check_break_opts(
    breaks = breaks,
    method = method,
    max.bins = max.bins,
    include.lowest = include.lowest,
    right = right,
    dig.lab = dig.lab
  )
  list(
    breaks = breaks,
    labels = labels,
    method = method,
    max.bins = max.bins,
    include.lowest = include.lowest,
    right = right,
    dig.lab = dig.lab
  )
}

#' Standardise the use of breaks
#' @noRd
resolve_break_opts <- function(
  x,
  extra.args,
  ...,
  env = rlang::caller_env(),
  user_env = rlang::caller_env(2)
) {
  # if NULL, don't use breaks
  if (is.null(x)) {
    return(breakOpts(breaks = NULL))
  }

  if (!is.null(extra.args$labels)) {
    deprecate_arg(
      "3.1.0",
      "labels",
      with = "breaks",
      details = "Use `breaks = breakOpts(breaks = ..., labels = ...)`.",
      env = env,
      user_env = user_env
    )
  }

  # get the defaults, overriding anything function-specific with ...
  default_opts <- breakOpts(...)

  # if numeric, use default strategy
  if (is.numeric(x)) {
    return(breakOpts(
      breaks = x,
      labels = extra.args$labels,
      method = default_opts$method %||% "number",
      max.bins = default_opts$max.bins,
      include.lowest = default_opts$include.lowest %||% TRUE,
      right = default_opts$right %||% TRUE,
      dig.lab = default_opts$dig.lab
    ))
  }

  # if not a named list, error
  if (!rlang::is_list(x) || !rlang::is_named(x)) {
    cli::cli_abort(
      c(
        "x" = "The {.arg breaks} argument must be either a numeric vector or a named list.",
        "i" = "See {.fun openair::breakOpts} for more detail."
      ),
      call = env
    )
  }

  warn_unknown_opts(x, names(formals(breakOpts)), arg = "breaks", call = env)

  # format as breakOpts; `[[` avoids partial matching of names
  breakOpts(
    breaks = x[["breaks"]] %||% default_opts$breaks,
    labels = x[["labels"]] %||% extra.args$labels %||% default_opts$labels,
    method = x[["method"]] %||% default_opts$method,
    max.bins = x[["max.bins"]] %||% default_opts$max.bins,
    include.lowest = x[["include.lowest"]] %||%
      default_opts$include.lowest %||%
      TRUE,
    right = x[["right"]] %||% default_opts$right %||% TRUE,
    dig.lab = x[["dig.lab"]] %||% extra.args$dig.lab %||% default_opts$dig.lab
  )
}


#' Check the inputs to breakOpts()
#' @noRd
check_break_opts <- function(
  breaks,
  method,
  max.bins,
  include.lowest,
  right,
  dig.lab,
  call = rlang::caller_env()
) {
  is_whole <- function(x, min) {
    is.numeric(x) && length(x) == 1 && !is.na(x) && x >= min && x == round(x)
  }

  if (!is.null(breaks)) {
    if (!is.numeric(breaks) || length(breaks) == 0 || anyNA(breaks)) {
      cli::cli_abort(
        "{.arg breaks} must be a number or a numeric vector of breakpoints, \\
        not {.obj_type_friendly {breaks}}.",
        call = call
      )
    }
    if (
      method == "wd" && !(length(breaks) == 1 && breaks %in% c(4, 8, 16, 32))
    ) {
      cli::cli_abort(
        "{.arg breaks} must be one of 4, 8, 16 or 32 when {.arg method} is \\
        {.val wd}.",
        call = call
      )
    }
    if (length(breaks) == 1 && method != "width" && !is_whole(breaks, 1)) {
      cli::cli_abort(
        "A single {.arg breaks} must be a whole number of bins of at least 1 \\
        when {.arg method} is {.val {method}}.",
        call = call
      )
    }
    if (length(breaks) == 1 && method == "width" && !(breaks > 0)) {
      cli::cli_abort(
        "{.arg breaks} must be a positive bin width when {.arg method} is \\
        {.val width}.",
        call = call
      )
    }
  }

  if (!is.null(max.bins) && !is_whole(max.bins, 1)) {
    cli::cli_abort(
      "{.arg max.bins} must be a whole number of at least 1.",
      call = call
    )
  }
  if (!is.null(dig.lab) && !is_whole(dig.lab, 0)) {
    cli::cli_abort(
      "{.arg dig.lab} must be a whole number of at least 0.",
      call = call
    )
  }
  if (!is.null(include.lowest) && !rlang::is_bool(include.lowest)) {
    cli::cli_abort(
      "{.arg include.lowest} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }
  if (!is.null(right) && !rlang::is_bool(right)) {
    cli::cli_abort(
      "{.arg right} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }

  invisible()
}

#' Number of decimal places needed to show every value of x (at most 10)
#' @noRd
n_decimals <- function(x) {
  x <- x[is.finite(x)]
  for (d in 0:10) {
    if (all(abs(round(x, d) - x) < 1e-10 * pmax(1, abs(x)))) {
      return(d)
    }
  }
  10L
}

#' Round x outwards to a multiple of accuracy, ignoring floating point noise
#' @noRd
round_outwards <- function(x, accuracy, f) {
  f(round(x / accuracy, 8)) * accuracy
}

#' Handle cutting numeric vectors for discretising plots
#' @noRd
cut_plot_breaks <- function(x, opts) {
  breaks <- opts$breaks
  labels <- opts$labels
  method <- opts$method

  if (is.null(breaks)) {
    return(x)
  }

  if (method == "wd") {
    new_x <- cut_vec_wd(x = x, drop = "none", bins = breaks)
    new_x[is.na(x)] <- NA
    return(new_x)
  }

  x_range <- range(x, na.rm = TRUE)

  # if only one break, use it to calculate breaks with `method`
  if (length(breaks) == 1) {
    n <- breaks
    breaks <- switch(
      method,
      number = unname(stats::quantile(
        x,
        probs = seq(0, 1, length.out = n + 1),
        na.rm = TRUE
      )),
      interval = seq(x_range[1], x_range[2], length.out = n + 1),
      width = seq(
        round_any(x_range[1], n, floor),
        round_any(x_range[2], n, ceiling),
        by = n
      ),
      pretty = pretty(x_range, n = n)
    )

    # make data-derived breaks look nice by rounding them to as few decimal
    # places as keep them distinct; "width" and "pretty" are already round, and
    # user-given breakpoints are used as given
    if (method %in% c("number", "interval")) {
      breaks <- round_safely(breaks, n = 10, n_min = opts$dig.lab %||% 0)
    }

    n_made <- length(unique(breaks)) - 1
    if (method == "number" && n_made >= 1 && n_made < n) {
      cli::cli_warn(
        c(
          "!" = "Only {n_made} of {n} quantile bin{?s} \\
          could be made, as the data have many tied values.",
          "i" = "Use {.code breakOpts(method = \"interval\")} or give \\
          {.arg breaks} as a vector of breakpoints."
        ),
        call = NULL
      )
    }
  }

  breaks <- sort(unique(breaks))

  # honour max.bins argument
  max_bins <- opts$max.bins
  if (!is.null(max_bins) && length(breaks) - 1 > max_bins) {
    breaks <- c(breaks[seq_len(max_bins)], max(breaks))
  }

  # ensure breaks cover all data, rounding outwards to the precision of breaks
  accuracy <- 10^-n_decimals(breaks)
  if (max(breaks) < x_range[2]) {
    breaks[length(breaks)] <- round_outwards(x_range[2], accuracy, ceiling)
  }
  if (min(breaks) > x_range[1]) {
    breaks[1] <- round_outwards(x_range[1], accuracy, floor)
  }

  if (length(breaks) < 2) {
    cli::cli_abort(
      c(
        "x" = "Can't make any bins with {.arg breaks}, as all the data are \\
        the same value ({x_range[1]}).",
        "i" = "Give {.arg breaks} as a vector of breakpoints."
      ),
      call = NULL
    )
  }

  if (!is.null(labels) && length(labels) != length(breaks) - 1) {
    cli::cli_abort(
      c(
        "x" = "{length(labels)} {.arg labels} given for \\
        {length(breaks) - 1} bin{?s}.",
        "i" = "Give one label per bin, one fewer than the number of breakpoints."
      ),
      call = NULL
    )
  }

  # assign labels if no labels are given
  labels <- labels %||%
    get_labels_from_breaks(breaks, sep = " to ", dig.lab = opts$dig.lab)

  # cut data
  cut(
    x,
    breaks = breaks,
    labels = labels,
    include.lowest = opts$include.lowest,
    right = opts$right
  )
}

#' Create nice labels out of breaks, if only breaks are provided
#' @noRd
get_labels_from_breaks <- function(
  breaks,
  labels = NULL,
  sep = " - ",
  dig.lab = NULL
) {
  if (is.null(labels) || anyNA(labels)) {
    labels <- paste(
      format(
        utils::head(breaks, -1),
        scientific = FALSE,
        trim = TRUE,
        nsmall = dig.lab %||% 0L,
        drop0trailing = TRUE
      ),
      format(
        utils::tail(breaks, -1),
        scientific = FALSE,
        trim = TRUE,
        nsmall = dig.lab %||% 0L,
        drop0trailing = TRUE
      ),
      sep = sep
    )
  }
  labels
}
