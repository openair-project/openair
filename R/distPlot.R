#' Plot the distribution of a variable with conditioning
#'
#' This function plots the distribution of one or more pollutants or other
#' variables as a histogram, kernel density estimate function, or empirical
#' cumulative distribution function. The choice of method comes with trade-offs;
#' for example, histograms are often more easily interpretable but can easily
#' get cluttered and are heavily dependent on bin width, whereas density
#' functions appear 'cleaner' with many overlapping groups, but can be more
#' challenging to interpret.
#'
#' @inheritParams shared_openair_params
#'
#' @param mydata A data frame.
#'
#' @param pollutant Name of the pollutant(s) to plot contained in `mydata`.
#'
#' @param group This sets the grouping variable to be used. For example, if a
#'   data frame had a column `site` setting `group = "site"` will plot all sites
#'   together in each panel. Passed to [cutData()]. If `NULL` (the default),
#'   each `pollutant` is shown in a different colour. With several
#'   `pollutant`s, each is shown in its own panel unless `"pollutant"` is used
#'   in `group` or `type`; e.g., `group = "pollutant"` overlays them in one
#'   panel.
#'
#' @param log Should the x-axis appear on a log scale? The default is `FALSE`.
#'   If `TRUE` a well-formatted log10 scale is used, and values `<= 0` are
#'   removed with a message.
#'
#' @param method One of: `"histogram"`, `"freqpoly"`, `"density"`, or `"ecdf"`.
#'   Note that `"freqpoly"` is effectively a line chart equivalent of a
#'   histogram, and may appear less cluttered with many groups.
#'
#' @param binwidth,bins Used when `method = "histogram"` or `"freqpoly"`.
#'   `binwidth` sets the width of the bins. `bins` sets the number of bins,
#'   defaulting to `30`. `bins` is overridden by `binwidth`. When `log = TRUE`,
#'   `binwidth` is in log10 units (e.g., `binwidth = 0.1` gives 10 bins per
#'   order of magnitude).
#'
#' @param position A string representing a `ggplot2` "position" - see
#'   [ggplot2::position_identity()] and similar functions. When `NULL`, will use
#'   `"stack"` for histograms and `"identity"` for other methods. Also useful is
#'   `"fill"` in conjunction with the `group` argument which will 'normalise'
#'   the y-axis to show a percentage rather than an absolute count or density
#'   estimate. Not used when `method = "ecdf"`, which must be `"identity"`, and
#'   `"dodge"` is only used when `method = "histogram"`. Note that density
#'   functions will use 'count' over 'density' for non-identity `position`s.
#'
#' @export
#' @return an [openair][openair-package] object
#' @author Jack Davison
#' @examples
#' distPlot(mydata, pollutant = "no2", group = "season")
#'
#' \dontrun{
#' distPlot(
#'   mydata,
#'   pollutant = "no2",
#'   group = "weekend",
#'   method = "density",
#'   cols = "tol"
#' )
#'
#' distPlot(
#'   mydata,
#'   pollutant = "no2",
#'   group = "wd",
#'   position = "fill",
#'   wd.res = 4,
#'   alpha = 0.75,
#'   cols = "tol"
#' )
#' }
distPlot <- function(
  mydata,
  pollutant = "nox",
  method = c("histogram", "freqpoly", "density", "ecdf"),
  binwidth = NULL,
  bins = 30,
  position = NULL,
  log = FALSE,
  group = NULL,
  type = NULL,
  cols = "hue",
  theme = "default",
  key.title = group,
  key.position = "top",
  key.columns = NULL,
  key.rows = NULL,
  ref.x = NULL,
  ref.y = NULL,
  auto.text = TRUE,
  plot = TRUE,
  ...
) {
  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)
  group <- normalise_type(group)

  # check key.position
  key.position <- check_key_position(key.position, key = NULL)

  method <- rlang::arg_match(method, multiple = FALSE)
  if (!is.null(position)) {
    position <- rlang::arg_match(
      position,
      values = c("identity", "stack", "fill", "dodge"),
      multiple = FALSE
    )
  }

  # with several pollutants, they are faceted unless already used in
  # `type`/`group`
  facet_pollutant <- length(pollutant) > 1L &&
    !"pollutant" %in% c(type, group)

  if (facet_pollutant && length(type) > 1) {
    cli::cli_abort(
      "In {.fun openair::distPlot}, cannot have more than one \
      {.arg pollutant} and have two {.arg type}s."
    )
  }

  # restrictions to certain parameters
  if (method == "ecdf" && !is.null(position) && position != "identity") {
    cli::cli_inform(
      "{.code position = \"{position}\"} isn't used when {.code method = \"ecdf\"}."
    )
    position <- "identity"
  }
  if (method %in% c("density", "freqpoly") && identical(position, "dodge")) {
    cli::cli_inform(
      "{.code position = \"dodge\"} isn't used when \\
      {.code method = \"{method}\"}; using {.code position = \"identity\"}."
    )
    position <- "identity"
  }

  # default colour based on theme
  if (missing(cols)) {
    cols <- get_theme_cols(cols, theme, "qual")
  }

  # extra.args setup
  extra.args <- capture_dots(...)

  # check if deprecated key.header / key.footer are being used
  if (uses_key_header(extra.args)) {
    key.title <- check_key_header(key.title, extra.args)
  }

  # default axis labels
  default_ylab <- dplyr::case_when(
    method == "ecdf" ~ "ECDF",
    (position %||% "identity") == "fill" ~ "Proportion",
    (method == "density" &&
      (position %||% "identity") == "identity") ~ "Density",
    .default = "Count"
  )
  default_xlab <- paste(pollutant, collapse = ", ")

  extra.args$linetype <- extra.args$linetype %||% 1
  extra.args$linewidth <- extra.args$linewidth %||% 0.5

  # check & cut data
  vars <- c(pollutant)
  if (any(c(type, group) %in% date_types)) {
    vars <- c(vars, "date")
  }
  if (!any(type %in% date_types)) {
    vars <- c(vars, type[!type %in% date_types])
  }
  if (!is.null(group) && !group %in% date_types) {
    vars <- c(vars, group)
  }

  # data checks
  # need special handling of cutData as `drop` needs to be passed separately
  # "pollutant" is created below when the data are made long
  mydata <- check_prep(
    mydata,
    setdiff(vars, "pollutant"),
    setdiff(c(type, group), "pollutant"),
    require_data = TRUE
  ) |>
    check_numeric(vars = pollutant) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(pollutant),
      names_to = "pollutant",
      values_to = "x"
    ) |>
    dplyr::mutate(pollutant = factor(.data$pollutant, levels = {{ pollutant }}))

  # values <= 0 can't be shown on a log scale
  if (log) {
    n_nonpos <- sum(mydata$x <= 0, na.rm = TRUE)
    if (n_nonpos > 0) {
      cli::cli_inform(
        "Removing {n_nonpos} value{?s} {.strong <= 0}, which can't be shown on a log scale."
      )
      mydata <- dplyr::filter(mydata, is.na(.data$x) | .data$x > 0)
    }
  }

  # if there's more than one pollutant, it needs adding to 'type'
  if (facet_pollutant) {
    type <- c("pollutant", type)
  }

  # standard names for the type columns, depending on how many there are
  type_cols <- switch(
    length(type) + 1,
    NULL,
    "type",
    c("type_y", "type_x")
  )
  check_type(type, max = 2)

  # if there is no group, colour by pollutant
  if (is.null(group)) {
    group <- "pollutant"
    if (missing(key.title)) key.title <- NULL
  }

  # cut data to prep columns
  mydata <-
    mydata |>
    cutData(type = type, names = type_cols, ...) |>
    cutData(type = group, names = "group", ...)

  # geometries
  if (method == "histogram") {
    if ("border" %in% names(extra.args)) {
      geom_dist <- ggplot2::geom_histogram(
        ggplot2::aes(fill = .data$group),
        color = extra.args$border,
        alpha = extra.args$alpha %||% 0.25,
        position = (position %||% "stack"),
        linewidth = extra.args$linewidth,
        linetype = extra.args$linetype,
        bins = bins,
        binwidth = binwidth,
        na.rm = TRUE,
        show.legend = dplyr::n_distinct(mydata$group) > 1
      )
    } else {
      geom_dist <- ggplot2::geom_histogram(
        ggplot2::aes(
          color = .data$group,
          fill = ggplot2::after_scale(ggplot2::alpha(
            .data$colour,
            extra.args$alpha %||% 0.25
          ))
        ),
        position = (position %||% "stack"),
        linewidth = extra.args$linewidth,
        linetype = extra.args$linetype,
        bins = bins,
        binwidth = binwidth,
        na.rm = TRUE,
        show.legend = dplyr::n_distinct(mydata$group) > 1
      )
    }
  }

  if (method == "density") {
    position <- position %||% "identity"

    if ("border" %in% names(extra.args)) {
      geom_dist <- ggplot2::geom_density(
        mapping = ggplot2::aes(
          y = ggplot2::after_stat(.data[[ifelse(
            position == "identity",
            "density",
            "count"
          )]]),
          fill = .data$group
        ),
        color = extra.args$border,
        alpha = extra.args$alpha %||% 0.25,
        position = (position %||% "identity"),
        linewidth = extra.args$linewidth,
        linetype = extra.args$linetype,
        trim = FALSE,
        na.rm = TRUE,
        show.legend = dplyr::n_distinct(mydata$group) > 1
      )
    } else {
      geom_dist <- ggplot2::geom_density(
        mapping = ggplot2::aes(
          y = ggplot2::after_stat(.data[[ifelse(
            position == "identity",
            "density",
            "count"
          )]]),
          color = .data$group,
          fill = ggplot2::after_scale(ggplot2::alpha(
            .data$colour,
            extra.args$alpha %||% 0.25
          ))
        ),
        position = (position %||% "identity"),
        linewidth = extra.args$linewidth,
        linetype = extra.args$linetype,
        trim = FALSE,
        na.rm = TRUE,
        show.legend = dplyr::n_distinct(mydata$group) > 1
      )
    }
  }

  if (method == "freqpoly") {
    geom_dist <- ggplot2::geom_freqpoly(
      ggplot2::aes(
        color = .data$group
      ),
      position = (position %||% "identity"),
      linewidth = extra.args$linewidth,
      linetype = extra.args$linetype,
      lineend = extra.args$lineend %||% "butt",
      linejoin = extra.args$linejoin %||% "round",
      linemitre = extra.args$linemitre %||% 10,
      bins = bins,
      binwidth = binwidth,
      na.rm = TRUE,
      show.legend = dplyr::n_distinct(mydata$group) > 1
    )
  }

  if (method == "ecdf") {
    geom_dist <- ggplot2::stat_ecdf(
      ggplot2::aes(
        color = .data$group
      ),
      position = "identity",
      linewidth = extra.args$linewidth,
      linetype = extra.args$linetype,
      lineend = extra.args$lineend %||% "butt",
      linejoin = extra.args$linejoin %||% "round",
      linemitre = extra.args$linemitre %||% 10,
      na.rm = TRUE,
      show.legend = dplyr::n_distinct(mydata$group) > 1
    )
  }

  thePlot <-
    ggplot2::ggplot(mydata, ggplot2::aes(x = .data$x)) +
    geom_dist +
    theme_openair(
      theme = theme,
      coord = "cartesian",
      key.position = key.position,
      extra.args = extra.args
    ) +
    ggplot2::coord_cartesian(
      xlim = extra.args$xlim,
      ylim = extra.args$ylim
    ) +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(c(
        0,
        ifelse((position %||% "default") == "fill", 0, 0.1)
      )),
      labels = if ((position %||% "default") == "fill") {
        scales::label_percent()
      } else {
        scales::label_comma()
      }
    ) +
    ggplot2::scale_x_continuous(
      expand = ggplot2::expansion(),
      transform = ifelse(log, "log10", "identity")
    ) +
    layer_ref(
      ref = ref.x,
      which = "x",
      type = "numeric",
      other_type = "numeric"
    ) +
    layer_ref(
      ref = ref.y,
      which = "y",
      type = "numeric",
      other_type = "numeric"
    ) +
    get_facet(
      type = type_cols,
      extra.args = extra.args,
      auto.text = auto.text,
      drop = FALSE,
      wd.res = extra.args$wd.res %||% 8,
      wd_layout = identical(type, "wd")
    ) +
    labs_openair(
      extra.args,
      auto.text,
      x = default_xlab,
      y = default_ylab,
      colour = key.title,
      fill = key.title
    ) +
    ggplot2::scale_color_manual(
      values = resolve_colour_opts(
        cols,
        dplyr::n_distinct(mydata$group)
      ),
      breaks = levels(mydata$group),
      labels = \(x) label_openair(x, auto_text = auto.text),
      drop = FALSE,
      aesthetics = c("colour", "fill"),
      guide = guide_openair(
        key.position,
        var_text_position = FALSE,
        ncol = key.columns,
        nrow = key.rows
      )
    )

  # outputs
  if (plot) {
    plot(thePlot)
  }

  output <- list(
    plot = thePlot,
    data = mydata,
    call = match.call()
  )
  class(output) <- "openair"

  invisible(output)
}
