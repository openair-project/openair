#' Define `ref.x` or `ref.y` options for `openair` plots
#'
#' This function provides a convenient way to set default options for `ref.x` or
#' `ref.y` layers in `openair` plots, which show some form of horizontal or
#' vertical reference line, band, zone or rug. All arguments besides `label` are
#' recycled to the number of lines, bands, zones or rugs. Use `method` to choose
#' between them.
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
#' @param method One of:
#'
#'   - `"line"`: horizontal or vertical reference lines at each `intercept`.
#'
#'   - `"band"`: shaded areas between pairs of `intercept` values, e.g.,
#'   `c(10, 20, 30, 40)` shades 10 to 20 and 30 to 40.
#'
#'   - `"zone"`: shaded areas between consecutive `intercept` values, e.g.,
#'   `c(0, 10, 20, 30)` shades 0 to 10, 10 to 20 and 20 to 30. Useful for
#'   air quality index bands. By default, each zone gets a colour from the
#'   sequential `"YlOrRd"` palette.
#'
#'   - `"rug"`: short ticks at the edge of the plot at each `intercept`, which
#'   mark values without drawing across the data. See `side`.
#'
#'   Bands and zones can be open-ended: use `-Inf` or `Inf` to shade to the
#'   edge of the plot, e.g., `c(40, Inf)` or `c("2020-01-01", Inf)`.
#'
#' @param side Which edge of the plot to draw rugs on. For `ref.x`, one of
#'   `"bottom"` (the default), `"top"` or `"both"`; for `ref.y`, one of
#'   `"left"` (the default), `"right"` or `"both"`. Only used when `method =
#'   "rug"`.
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
#'
#' # use the 'zone' method for consecutive bands, e.g., for air quality bands;
#' # `Inf` shades to the edge of the plot
#' timePlot(
#'   mydata,
#'   pollutant = "pm10",
#'   avg.time = "month",
#'   ref.y = refOpts(
#'     c(0, 20, 40, Inf),
#'     colour = c("green", "orange", "red"),
#'     method = "zone"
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
  method = c("line", "band", "zone", "rug"),
  side = NULL
) {
  method <- rlang::arg_match(method)

  if (!is.null(side)) {
    side <- rlang::arg_match(
      side,
      c("bottom", "top", "left", "right", "both")
    )
    if (method != "rug") {
      cli::cli_warn(
        "{.arg side} is only used when {.arg method} is {.val rug}."
      )
    }
  }

  if (method %in% c("band", "zone")) {
    if (missing(alpha)) {
      alpha <- if (method == "zone") 0.2 else 0.1
    }
    if (missing(linewidth)) {
      linewidth <- 0
    }
  }

  if (missing(colour) && !is.null(color)) {
    colour <- color
  } else if (missing(colour) && method == "zone") {
    # zones are ordered, so default to a sequential palette, one colour each
    colour <- openColours("YlOrRd", n = max(length(intercept) - 1, 1))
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
    method = method,
    side = side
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
  # bands and zones shade regions; lines and rugs mark single values
  is_region <- method %in% c("band", "zone")

  # the plot edge(s) to draw rugs on, as `geom_rug(sides)`
  if (method == "rug") {
    rug_sides <- if (which == "x") {
      c(bottom = "b", top = "t", both = "bt")
    } else {
      c(left = "l", right = "r", both = "lr")
    }
    side <- ref[["side"]] %||% names(rug_sides)[1]
    if (!side %in% names(rug_sides)) {
      cli::cli_abort(
        "{.arg {arg}} rugs can be drawn on the {.or {.val {names(rug_sides)}}}, \\
        not {.val {side}}.",
        call = call
      )
    }
    rug_sides <- rug_sides[[side]]
  }

  # look for intercept, v and h (latter two legacy values)
  intercept <- opt("intercept", "h", "v")
  n <- length(intercept)

  # check there are enough intercepts to make bands or zones
  if (method == "band" && n %% 2 != 0) {
    cli::cli_abort(
      "{.arg {arg}} needs an even number of {.arg intercept} values when \\
      {.arg method} is {.val band}.",
      call = call
    )
  }
  if (method == "zone" && n < 2) {
    cli::cli_abort(
      "{.arg {arg}} needs at least two {.arg intercept} values when \\
      {.arg method} is {.val zone}.",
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

  needs_parsing <- type %in%
    c("datetime", "date") &&
    !lubridate::is.POSIXct(intercept) &&
    !(type == "date" && lubridate::is.Date(intercept))
  if (needs_parsing) {
    # a loop (rather than purrr) keeps parsing errors free of "In index: 1"
    parsed <- vector("list", length(intercept))
    for (i in seq_along(intercept)) {
      x <- intercept[[i]]
      # open-ended bands and zones, e.g., `c("2020-01-01", Inf)`; c() turns
      # the Inf into "Inf"
      inf <- suppressWarnings(as.numeric(x))
      parsed[[i]] <- if (is.infinite(inf)) {
        datetime_inf(inf, tz = tz)
      } else {
        as_strict_datetime(
          x,
          formats = date_formats,
          tz = tz %||% "UTC",
          arg = arg,
          call = call
        )
      }
    }
    intercept <- do.call(c, parsed)
  }

  if (type == "date") {
    is_inf <- is.infinite(as.numeric(intercept))
    intercept_num <- as.numeric(intercept)
    intercept <- lubridate::as_date(intercept)
    intercept[is_inf] <- date_inf(intercept_num[is_inf])
  }

  is_inf <- is.infinite(as.numeric(intercept))
  if (!is_region && any(is_inf)) {
    cli::cli_abort(
      c(
        "x" = "{.arg {arg}} {method}s can't be at an infinite {.arg intercept}.",
        "i" = "Use {.code method = \"band\"} or {.code method = \"zone\"} to \\
        shade to the edge of the plot."
      ),
      call = call
    )
  }
  if (method == "zone" && is.unsorted(as.numeric(intercept), strictly = TRUE)) {
    cli::cli_abort(
      "{.arg {arg}} needs {.arg intercept} values in increasing order when \\
      {.arg method} is {.val zone}.",
      call = call
    )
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
  n_needed <- switch(method, band = n / 2, zone = n - 1, n)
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
      } else if (method == "zone") {
        cli::cli_abort(
          "{.arg {arg}} needs one {.arg label} per zone, one fewer than the \\
          number of {.arg intercept}s.",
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
    if (is_region) {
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
    } else if (method == "rug") {
      geom_fun <- \(intercept, ...) {
        ggplot2::geom_rug(
          data = data.frame(x = intercept),
          mapping = ggplot2::aes(x = .data$x),
          sides = rug_sides,
          ...,
          inherit.aes = FALSE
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
    if (is_region) {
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
    } else if (method == "rug") {
      geom_fun <- \(intercept, ...) {
        ggplot2::geom_rug(
          data = data.frame(y = intercept),
          mapping = ggplot2::aes(y = .data$y),
          sides = rug_sides,
          ...,
          inherit.aes = FALSE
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
  if (is_region) {
    # the lower and upper bound of each band (separate pairs) or zone
    # (consecutive values)
    pairs <- if (method == "band") {
      unname(split(intercept, ceiling(seq_along(intercept) / 2)))
    } else {
      purrr::map(seq_len(n - 1), \(i) intercept[c(i, i + 1)])
    }

    geoms <- purrr::pmap(
      .l = list(pairs, alpha, colour, linetype, linewidth),
      .f = function(intercept, alpha, colour, linetype, linewidth) {
        geom_fun(
          intercept = intercept,
          alpha = alpha,
          fill = colour,
          # a zero linewidth still draws a hairline, so drop the border
          colour = if (linewidth > 0) colour else NA,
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
    if (is_region) {
      # label the middle of each region, or its finite end if it is open-ended
      if (any(purrr::map_lgl(pairs, \(x) all(is.infinite(as.numeric(x)))))) {
        cli::cli_abort(
          "{.arg {arg}} can't label a region with no finite {.arg intercept}.",
          call = call
        )
      }
      intercept <- purrr::map_vec(pairs, \(x) {
        finite <- is.finite(as.numeric(x))
        if (all(finite)) x[1] + (x[2] - x[1]) / 2 else x[finite]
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
