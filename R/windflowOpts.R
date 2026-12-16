#' Define `windflow` options for `openair` plots
#'
#' This function provides a convenient way to set default options for `windflow`
#' layers in `openair` plots, which typically show the mean wind speed and
#' direction as compass arrows. It returns a list of options that can be passed
#' to the `windflow` argument of functions like [trendLevel()].
#'
#' @param limits Numeric vector of length 2 specifying the limits for wind
#'   speed. An `NA` upper limit is the maximum wind speed in the data, and an
#'   `NA` lower limit is `0`. Wind speeds outside the limits are drawn at the
#'   nearest limit.
#'
#' @param range Numeric vector of length 2 specifying the range of possible
#'   lengths (in cm) of the windflow arrows. Arrow length increases linearly
#'   with wind speed, from `range[1]` at the lower limit to `range[2]` at the
#'   upper limit; use `range = c(0, ...)` for lengths exactly proportional to
#'   wind speed. The default is broadly appropriate throughout
#'   `openair`, but if plots are being saved at different resolutions it may be
#'   appropriate to tweak this.
#'
#' @param arrow.angle,arrow.length,arrow.ends,arrow.type Passed to the
#'   respective arguments of [grid::arrow()]; used to control various arrow
#'   styling options.
#'
#' @param arrow A [grid::arrow()] object specifying the appearance of the
#'   arrows.
#'
#' @param lineend The style of line endings. Options include `"butt"`,
#'   `"round"`, and `"square"`. Default is `"butt"`.
#'
#' @param alpha Numeric value between 0 and 1 specifying the transparency of the
#'   lines. Default is 1 (fully opaque).
#'
#' @param colour,color Colour of the lines. Default is `"black"`. `colour` and
#'   `color` are interchangeable, but `colour` is used preferentially if both
#'   are given.
#'
#' @param linetype Line type. Can be an integer (e.g., 1 for solid, 2 for
#'   dashed) or a string (e.g., "solid", "dashed"). Default is 1 (solid).
#'
#' @param linewidth Numeric value specifying the width of the lines. Default is
#'   0.5.
#'
#' @param legend Logical value indicating whether to show a legend for the
#'   `windflow` arrows, showing the arrow lengths that correspond to different
#'   wind speeds. Default is `FALSE`. In [timeVariation()], each panel scales
#'   its arrows separately and only one legend is shown, so `limits` must also
#'   be set to give every panel the same scale (e.g., `limits = c(0, 6)`).
#'
#' @param legend.title Title for the `windflow` legend. If `NULL`, the default,
#'   the title will be `"ws"`. Like other titles, it is formatted by
#'   [quickText()] when the plotting function's `auto.text = TRUE` (so `"ws"`
#'   appears as "wind spd."). Only used when `legend = TRUE`.
#'
#' @param windflow Logical value indicating whether to include the `windflow`
#'   layer. Default is `TRUE`. Used internally by `openair` functions.
#'
#' @return A list of options that can be passed to the `windflow` argument of
#'   functions like [trendLevel()].
#'
#' @export
#'
#' @examples
#'
#' # `windflow` can be `TRUE` to use defaults
#' trendLevel(mydata, cols = "greyscale", windflow = TRUE)
#'
#' # use the `windflowOpts()` function to customise arrows
#' trendLevel(
#'   mydata,
#'   cols = "greyscale",
#'   windflow = windflowOpts(
#'     colour = "white",
#'     alpha = 0.8,
#'     linewidth = 0.25,
#'     linetype = 2
#'   )
#' )
#'
#' # add a legend showing the wind speeds the arrows represent
#' trendLevel(
#'   mydata,
#'   cols = "greyscale",
#'   windflow = windflowOpts(legend = TRUE)
#' )
windflowOpts <- function(
  limits = c(NA, NA),
  range = c(0.1, 1),
  arrow.angle = 15,
  arrow.length = ggplot2::unit(0.5, "lines"),
  arrow.ends = "last",
  arrow.type = "closed",
  lineend = "butt",
  alpha = 1,
  colour = "black",
  linetype = 1,
  linewidth = 0.5,
  color = NULL,
  legend = FALSE,
  legend.title = NULL,
  windflow = TRUE
) {
  if (missing(colour) && !is.null(color)) {
    colour <- color
  }

  # allow for `range` to be overwritten by the parent function
  if (missing(range)) {
    range <- NULL
  }

  check_windflow_opts(limits, range, legend, windflow)

  list(
    limits = limits,
    range = range,
    arrow.angle = arrow.angle,
    arrow.length = arrow.length,
    arrow.ends = arrow.ends,
    arrow.type = arrow.type,
    lineend = lineend,
    alpha = alpha,
    colour = colour,
    linetype = linetype,
    linewidth = linewidth,
    legend = legend,
    legend.title = legend.title,
    windflow = windflow
  )
}

# Function to resolve windflow options, allowing for logical input or a list of
# options, including legacy lattice options
resolve_windflow_opts <- function(x, ...) {
  if (is.null(x)) {
    return(windflowOpts(windflow = FALSE, ...))
  }

  if (rlang::is_logical(x)) {
    if (isTRUE(x)) {
      out <- windflowOpts(windflow = TRUE, ...)
    } else {
      out <- windflowOpts(windflow = FALSE, ...)
    }

    return(out)
  }

  if (!rlang::is_list(x) || !rlang::is_named(x)) {
    cli::cli_abort(
      c(
        "x" = "The {.arg windflow} argument must be either {.code TRUE}, {.code FALSE}, or a named list.",
        "i" = "See {.fun openair::windflowOpts} for more detail."
      )
    )
  }

  # warn if any lattice arguments have been used
  lattice_args <- c("col", "lty", "lwd", "scale")
  used_lattice_args <- lattice_args[lattice_args %in% names(x)]
  if (length(used_lattice_args) > 0) {
    lifecycle::deprecate_warn(
      "3.0.0",
      I(paste0(
        "Lattice-style `windflow` options (",
        paste0("`", used_lattice_args, "`", collapse = ", "),
        ")"
      )),
      I("the ggplot2-style options of `windflowOpts()`, e.g., `colour`"),
      details = "They have been translated to their ggplot2 equivalents.",
      # the user called the plotting function that called this
      user_env = rlang::caller_env(2)
    )
  }

  warn_unknown_opts(
    x,
    known = c(names(formals(windflowOpts)), lattice_args),
    arg = "windflow",
    call = rlang::caller_env()
  )

  # get the defaults, overriding anything function-specific with ...
  # need to do it this way to catch lattice args
  default_opts <- windflowOpts(...)
  default_opts$range <- default_opts$range %||% c(0.1, 1)

  if (!is.null(x[["scale"]])) {
    default_opts$range <- default_opts$range * x[["scale"]]
  }

  # `[[` avoids partial matching of names (e.g., `legend` for `legend.title`)
  windflowOpts(
    limits = x[["limits"]] %||% default_opts$limits,
    range = x[["range"]] %||% default_opts$range,
    arrow.angle = x[["arrow.angle"]] %||% default_opts$arrow.angle,
    arrow.length = x[["arrow.length"]] %||% default_opts$arrow.length,
    arrow.ends = x[["arrow.ends"]] %||% default_opts$arrow.ends,
    arrow.type = x[["arrow.type"]] %||% default_opts$arrow.type,
    lineend = x[["lineend"]] %||% default_opts$lineend,
    alpha = x[["alpha"]] %||% default_opts$alpha,
    colour = x[["colour"]] %||%
      x[["color"]] %||%
      x[["col"]] %||%
      default_opts$colour,
    linetype = x[["linetype"]] %||% x[["lty"]] %||% default_opts$linetype,
    linewidth = x[["linewidth"]] %||% x[["lwd"]] %||% default_opts$linewidth,
    legend = x[["legend"]] %||% default_opts$legend,
    legend.title = x[["legend.title"]] %||% default_opts$legend.title,
    windflow = x[["windflow"]] %||% default_opts$windflow
  )
}

#' Check the inputs to windflowOpts()
#' @noRd
check_windflow_opts <- function(
  limits,
  range,
  legend,
  windflow,
  call = rlang::caller_env()
) {
  if (!(is.numeric(limits) || all(is.na(limits))) || length(limits) != 2) {
    cli::cli_abort(
      "{.arg limits} must be a numeric vector of length 2 (use {.code NA} \\
      for a limit set by the data).",
      call = call
    )
  }
  if (
    !is.null(range) &&
      (!is.numeric(range) ||
        length(range) != 2 ||
        anyNA(range) ||
        any(range < 0))
  ) {
    cli::cli_abort(
      "{.arg range} must be a numeric vector of two non-negative arrow \\
      lengths.",
      call = call
    )
  }
  if (!rlang::is_bool(legend)) {
    cli::cli_abort(
      "{.arg legend} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }
  if (!rlang::is_bool(windflow)) {
    cli::cli_abort(
      "{.arg windflow} must be {.code TRUE} or {.code FALSE}.",
      call = call
    )
  }
  invisible()
}

# Function to create a windflow layer using the resolved options; `mapping` can
# be used to add aesthetics (e.g., `y`) not set by the parent plot
layer_windflow_opts <- function(
  data,
  windflow_opts,
  mapping = ggplot2::aes(ws = .data$ws, wd = .data$wd),
  auto.text = TRUE
) {
  layer_windflow(
    data = data,
    mapping,
    limits = windflow_opts$limits,
    range = windflow_opts$range,
    arrow = ggplot2::arrow(
      angle = windflow_opts$arrow.angle,
      length = windflow_opts$arrow.length,
      ends = windflow_opts$arrow.ends,
      type = windflow_opts$arrow.type
    ),
    lineend = windflow_opts$lineend,
    legend = isTRUE(windflow_opts$legend),
    legend.title = quickText(
      windflow_opts$legend.title %||% "ws",
      auto.text = auto.text
    ),
    alpha = windflow_opts$alpha,
    colour = windflow_opts$colour,
    linetype = windflow_opts$linetype,
    linewidth = windflow_opts$linewidth
  )
}
