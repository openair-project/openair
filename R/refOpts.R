#' Define `ref.x` or `ref.y` options for `openair` plots
#'
#' This function provides a convenient way to set default options for `ref.x` or
#' `ref.y` layers in `openair` plots, which show some form of horizontal or
#' vertical reference line or band. `intercept` can be a vector of any length
#' (for lines) or an even numbered vector representing pairs of bounds (for
#' bands); all other arguments besides `label` will be recycled to be the
#' correct length. Use `method` to change between lines and bands.
#'
#' @param intercept The axis intercept(s) for the reference lines. Should be
#'   numeric, dates, or date-times depending on the axis types. Dates can also
#'   be given as strings in yyyy-mm-dd, yyyy/mm/dd or dd/mm/yyyy format,
#'   optionally followed by HH:MM or HH:MM:SS, and are read in the time zone of
#'   the data.
#'
#' @param alpha Numeric value between `0` and `1` specifying the transparency of
#'   the lines. Default is `1` (fully opaque) for lines and `0.1` for bands.
#'
#' @param colour,color Colour of the lines and/or bands. Default is `"black"`.
#'   `colour` and `color` are interchangeable, but `colour` is used
#'   preferentially if both are given.
#'
#' @param linetype Line type. Can be an integer (e.g., `1` for solid, `2` for
#'   dashed) or a string (e.g., `"solid"`, `"dashed"`). Default is `1` (solid).
#'
#' @param linewidth Numeric value specifying the width of the lines. Default is
#'   `0.6` for lines and `0` for bands.
#'
#' @param label,label_size,label_colour,label_color `label` takes character
#'   string to add a direct label to the reference line. For `ref.x` this will
#'   be on top of the plot, and for `ref.y` this will be on the right hand side.
#'   `label_size` and `label_colour` set label aesthetics, with the latter
#'   defaulting to `colour` if not set.
#'
#' @param method One of `"line"` or `"band"`. The former will create any number
#'   of horizontal or vertical reference lines at `intercept` values. The latter
#'   will use pairs of `intercept` values to create any number of horizontal or
#'   vertical shaded areas/bands.
#'
#' @return A list of options that can be passed to the `ref.x` or `ref.y`
#'   arguments of functions like [timePlot()].
#'
#' @export
#'
#' @examples
#' # `ref.y` can just be a value to plot
#' timePlot(mydata, avg.time = "month", ref.y = 250, ref.x = "2002/01/01")
#'
#' # use the `refOpts()` function to customise reference lines
#' timePlot(
#'   mydata,
#'   avg.time = "month",
#'   ref.y = refOpts(
#'     c(250, 300),
#'     alpha = c(0.5, 1),
#'     colour = c("grey50", "blue"),
#'     linetype = c(2, 1),
#'     linewidth = c(1, 2)
#'   )
#' )
#'
#' # use the 'bands' method for shaded areas
#' timePlot(
#'   mydata,
#'   avg.time = "month",
#'   ref.y = refOpts(
#'     c(200, 225, 250, 275),
#'     colour = c("purple", "green"),
#'     method = "band"
#'   )
#' )
refOpts <- function(
  intercept,
  alpha = 1,
  colour = "black",
  linetype = 1,
  linewidth = 0.6,
  label = NULL,
  label_size = 10,
  label_colour = NULL,
  color = NULL,
  label_color = NULL,
  method = c("line", "band")
) {
  method <- rlang::arg_match(method)

  if (method == "band") {
    if (missing(alpha)) {
      alpha <- 0.1
    }
    if (missing(linewidth)) {
      linewidth <- 0
    }
  }

  if (missing(colour) && !is.null(color)) {
    colour <- color
  }
  list(
    intercept = intercept,
    alpha = alpha,
    colour = colour,
    linetype = linetype,
    linewidth = linewidth,
    label = label,
    label_size = label_size,
    label_colour = label_colour %||% label_color %||% colour,
    method = method
  )
}

# Convert refOpts (or just values) to ggplot2 layers
layer_ref <- function(
  ref,
  which = c("y", "x"),
  type = c("numeric", "datetime", "date"),
  other_type = c("numeric", "datetime", "date"),
  tz = NULL,
  call = rlang::caller_env()
) {
  which <- rlang::arg_match(which)
  type <- rlang::arg_match(type)
  other_type <- rlang::arg_match(other_type)
  arg <- paste0("ref.", which)

  # if ref is missing, do nothing
  if (is.null(ref)) {
    return(NULL)
  }

  # if ref is just a value, use that as the intercept
  if (!is.list(ref)) {
    ref <- refOpts(intercept = ref)
  }

  # plain lists may use legacy lattice names (e.g., `list(h = 10, col = "red")`)
  warn_unknown_opts(
    ref,
    known = c(names(formals(refOpts)), "h", "v", "col", "lty", "lwd"),
    arg = arg,
    call = call
  )
  # the first of the given options that is set
  opt <- \(...) purrr::detect(ref[c(...)], Negate(is.null))

  # plain lists may not define a method
  method <- ref[["method"]] %||% "line"

  # look for intercept, v and h (latter two legacy values)
  intercept <- opt("intercept", "h", "v")
  n <- length(intercept)

  # check there are an even number of intercepts for bands method
  if (method == "band" && n %% 2 != 0) {
    cli::cli_abort(
      "{.arg {arg}} needs an even number of {.arg intercept} values when \\
      {.arg method} is {.val band}.",
      call = call
    )
  }

  # coerce intercepts to correct types; character dates are read strictly in
  # the time zone of the data, like `selectByDate()`
  if (type == "numeric" && !is.numeric(intercept)) {
    intercept_original <- intercept
    intercept <- suppressWarnings(as.numeric(intercept))
    if (anyNA(intercept)) {
      cli::cli_abort(
        "{.arg {arg}} must be numeric, not {.obj_type_friendly \\
        {intercept_original}}.",
        call = call
      )
    }
  }

  needs_parsing <- type %in% c("datetime", "date") &&
    !lubridate::is.POSIXct(intercept) &&
    !(type == "date" && lubridate::is.Date(intercept))
  if (needs_parsing) {
    # a loop (rather than purrr) keeps parsing errors free of "In index: 1"
    parsed <- vector("list", length(intercept))
    for (i in seq_along(intercept)) {
      parsed[[i]] <- as_strict_datetime(
        intercept[[i]],
        formats = date_formats,
        tz = tz %||% "UTC",
        arg = arg,
        call = call
      )
    }
    intercept <- do.call(c, parsed)
  }

  if (type == "date") {
    intercept <- lubridate::as_date(intercept)
  }

  # need to format "Inf" correctly for ggplot2 bands
  neg_inf <- switch(
    other_type,
    numeric = -Inf,
    datetime = datetime_inf(-Inf, tz = tz),
    date = date_inf(-Inf)
  )
  pos_inf <- switch(
    other_type,
    numeric = Inf,
    datetime = datetime_inf(Inf, tz = tz),
    date = date_inf(Inf)
  )

  # recycle aesthetics if needed
  n_needed <- if (method == "band") n / 2 else n
  recycle <- \(x) rep(x, length.out = n_needed)
  alpha <- recycle(opt("alpha") %||% 1)
  colour <- recycle(opt("colour", "color", "col") %||% "black")
  linetype <- recycle(opt("linetype", "lty") %||% 1)
  linewidth <- recycle(opt("linewidth", "lwd") %||% 0.6)
  label_size <- recycle(opt("label_size") %||% 10)
  label_colour <- recycle(
    opt("label_colour", "label_color", "colour", "color", "col") %||% "black"
  )

  label <- ref[["label"]]
  use_label <- !is.null(label)
  if (use_label) {
    if (length(label) != n_needed) {
      if (method == "band") {
        cli::cli_abort(
          "{.arg {arg}} needs one {.arg label} per pair of {.arg intercept}s.",
          call = call
        )
      } else {
        cli::cli_abort(
          "{.arg {arg}} needs one {.arg label} per {.arg intercept}.",
          call = call
        )
      }
    }
    rlang::check_installed(
      "legendry",
      reason = "to add labels to reference lines.",
      version = "0.3.0"
    )
  }

  # choose appropriate function
  if (which == "x") {
    if (method == "band") {
      geom_fun <- \(intercept, ...) {
        ggplot2::annotate(
          geom = "rect",
          xmin = intercept[1],
          xmax = intercept[2],
          ymin = neg_inf,
          ymax = pos_inf,
          ...
        )
      }
    } else {
      geom_fun <- \(intercept, ...) {
        ggplot2::geom_vline(xintercept = intercept, ..., inherit.aes = FALSE)
      }
    }
    annotate_fun <- \(intercept, label, ...) {
      legendry::annotate_top(aesthetic = intercept, label = label, ...)
    }
  } else if (which == "y") {
    if (method == "band") {
      geom_fun <- \(intercept, ...) {
        ggplot2::annotate(
          geom = "rect",
          ymin = intercept[1],
          ymax = intercept[2],
          xmin = neg_inf,
          xmax = pos_inf,
          ...
        )
      }
    } else {
      geom_fun <- \(intercept, ...) {
        ggplot2::geom_hline(yintercept = intercept, ..., inherit.aes = FALSE)
      }
    }
    annotate_fun <- \(intercept, label, ...) {
      legendry::annotate_right(aesthetic = intercept, label = label, ...)
    }
  }

  # Build list of geoms
  if (method == "band") {
    # pair up the intercepts
    pairs <- unname(split(intercept, ceiling(seq_along(intercept) / 2)))

    geoms <- purrr::pmap(
      .l = list(pairs, alpha, colour, linetype, linewidth),
      .f = function(intercept, alpha, colour, linetype, linewidth) {
        geom_fun(
          intercept = intercept,
          alpha = alpha,
          fill = colour,
          colour = colour,
          linetype = linetype,
          linewidth = linewidth
        )
      }
    )
  } else {
    geoms <- purrr::pmap(
      .l = list(intercept, alpha, colour, linetype, linewidth),
      .f = function(intercept, alpha, colour, linetype, linewidth) {
        geom_fun(
          intercept = intercept,
          alpha = alpha,
          colour = colour,
          linetype = linetype,
          linewidth = linewidth
        )
      }
    )
  }

  if (use_label) {
    if (method == "band") {
      intercept <- purrr::map_vec(pairs, \(x) {
        x[1] + (x[2] - x[1]) / 2
      })
    }
    return(append(
      geoms,
      annotate_fun(
        intercept = intercept,
        label = label,
        size = label_size,
        colour = label_colour,
        linetype = linetype,
        linewidth = linewidth
      )
    ))
  } else {
    return(geoms)
  }
}

#' Avoid warning messages by forcing an Infinite value to be a datetime
#' @noRd
datetime_inf <- function(x, tz = NULL) {
  structure(
    x,
    class = c("POSIXct", "POSIXt"),
    tzone = tz %||% "UTC"
  )
}

#' @noRd
date_inf <- function(x) {
  structure(
    x,
    class = "Date"
  )
}
