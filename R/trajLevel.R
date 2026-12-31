#' Trajectory level plots with conditioning
#'
#' This function plots gridded back trajectories. This function requires that
#' data are imported using the [importTraj()] function.
#'
#' An alternative way of showing the trajectories compared with plotting
#' trajectory lines is to bin the points into latitude/longitude intervals. For
#' these purposes [trajLevel()] should be used. There are several trajectory
#' statistics that can be plotted as gridded surfaces. First, `statistic` can be
#' set to "frequency" to show the number of back trajectory points in a grid
#' square. Grid squares are by default at 1 degree intervals, controlled by
#' `lat.inc` and `lon.inc`. Such plots are useful for showing the frequency of
#' air mass locations. Note that it is also possible to set `statistic =
#' "hexbin"` for plotting frequencies (not concentrations), which will produce a
#' plot by hexagonal binning.
#'
#' If `statistic = "difference"` the trajectories associated with a
#' concentration greater than `percentile` are compared with the the full set of
#' trajectories to understand the differences in frequencies of the origin of
#' air masses of the highest concentration trajectories compared with the
#' trajectories on average. The comparison is made by comparing the percentage
#' change in gridded frequencies. For example, such a plot could show that the
#' top 10% of concentrations of PM10 tend to originate from air-mass origins to
#' the east.
#'
#' If `statistic = "pscf"` then the Potential Source Contribution Function is
#' plotted. The PSCF calculates the probability that a source is located at
#' latitude \eqn{i} and longitude \eqn{j} (Pekney et al., 2006).The basis of
#' PSCF is that if a source is located at (i,j), an air parcel back trajectory
#' passing through that location indicates that material from the source can be
#' collected and transported along the trajectory to the receptor site. PSCF
#' solves \deqn{PSCF = m_{ij}/n_{ij}} where \eqn{n_{ij}} is the number of times
#' that the trajectories passed through the cell (i,j) and \eqn{m_{ij}} is the
#' number of times that a source concentration was high when the trajectories
#' passed through the cell (i,j). The criterion for determining \eqn{m_{ij}} is
#' controlled by `percentile`, which by default is 90. Note also that cells with
#' few data have a weighting factor applied to reduce their effect.
#'
#' A limitation of the PSCF method is that grid cells can have the same PSCF
#' value when sample concentrations are either only slightly higher or much
#' higher than the criterion. As a result, it can be difficult to distinguish
#' moderate sources from strong ones. Seibert et al. (1994) computed
#' concentration fields to identify source areas of pollutants. The
#' Concentration Weighted Trajectory (CWT) approach considers the concentration
#' of a species together with its residence time in a grid cell. The CWT
#' approach has been shown to yield similar results to the PSCF approach. The
#' openair manual has more details and examples of these approaches.
#'
#' A further useful refinement is to smooth the resulting surface, which is
#' possible by setting `smooth = TRUE`.
#'
#' @inheritParams shared_openair_params
#' @inheritParams trajPlot
#'
#' @param smooth Should the trajectory surface be smoothed?
#' @param statistic One of:
#'   - `"frequency"` (the default) shows trajectory frequencies.
#'
#'   - `"hexbin"`, which is similar to `"frequency"` but shows a hexagonal
#'   grid of counts.
#'
#'   - `"difference"` - in this case trajectories where the associated
#'   concentration is greater than `percentile` are compared with the the full
#'   set of trajectories to understand the differences in frequencies of the
#'   origin of air masses. The comparison is made by comparing the percentage
#'   change in gridded frequencies. For example, such a plot could show that the
#'   top 10% of concentrations of PM10 tend to originate from air-mass origins
#'   to the east.
#'
#'   - `"pscf"` for a Potential Source Contribution Function map. This statistic
#'   method interacts with `percentile`.
#'
#'   - `"cwt"` for concentration weighted trajectories.
#'
#'   - `"sqtba"` to undertake Simplified Quantitative Transport Bias
#'   Analysis. This statistic method interacts with `.combine` and `sigma`.
#'
#' @param percentile The percentile concentration of `pollutant` against which
#'   the all trajectories are compared.
#'
#' @param lon.inc,lat.inc The longitude and latitude intervals to be used for
#'   binning data. If `statistic = "hexbin"`, the minimum value out of of
#'   `lon.inc` and `lat.inc` is passed to the `binwidth` argument of
#'   [ggplot2::geom_hex()].
#'
#' @param min.bin The minimum number of unique points in a grid cell. Grid cells
#'   with fewer than `min.bin` points are not shown.
#'
#' @param .combine When statistic is "SQTBA" it is possible to combine lots of
#'   receptor locations to derive a single map. `.combine` identifies the column
#'   that differentiates different sites (commonly a column named `"site"`).
#'   Note that individual site maps are normalised first by dividing by their
#'   mean value.
#'
#' @param sigma For the SQTBA approach `sigma` determines the amount of back
#'   trajectory spread based on the Gaussian plume equation. Values in the
#'   literature suggest 5.4 km after one hour. However, testing suggests lower
#'   values reveal source regions more effectively while not introducing too
#'   much noise.
#'
#' @param breaks `breaks` bins a continuous axis into discrete bins. It can
#'   either take a single number (e.g., `breaks = 5`) to split the scale into
#'   quantiles, a vector of numbers (e.g., `breaks = c(0, 50, 100, 200, 500`) to
#'   define specific break-points, or a named list. See [breakOpts()] for more
#'   details. Note that, in `trajLevel()`, each `statistic` provides a different
#'   default break strategy; to override those that bin the limits by default
#'   (e.g., `"frequency"`), pass `breaks = NULL` explicitly.
#'
#' @export
#' @return an [openair][openair-package] object
#' @family trajectory analysis functions
#' @author David Carslaw
#' @author Jack Davison
#' @references
#'
#' Pekney, N. J., Davidson, C. I., Zhou, L., & Hopke, P. K. (2006). Application
#' of PSCF and CPF to PMF-Modeled Sources of PM 2.5 in Pittsburgh. Aerosol
#' Science and Technology, 40(10), 952-961.
#'
#' Seibert, P., Kromp-Kolb, H., Baltensperger, U., Jost, D., 1994. Trajectory
#' analysis of high-alpine air pollution data. NATO Challenges of Modern Society
#' 18, 595-595.
#'
#' Xie, Y., & Berkowitz, C. M. (2007). The use of conditional probability
#' functions and potential source contribution functions to identify source
#' regions and advection pathways of hydrocarbon emissions in Houston, Texas.
#' Atmospheric Environment, 41(28), 5831-5847.
#' @examples
#'
#' # show a simple case with no pollutant i.e. just the trajectories
#' # let's check to see where the trajectories were coming from when
#' # Heathrow Airport was closed due to the Icelandic volcanic eruption
#' # 15--21 April 2010.
#' # import trajectories for London and plot
#' \dontrun{
#' lond <- importTraj("london", 2010)
#' }
#' # more examples to follow linking with concentration measurements...
#'
#' # import some measurements from KC1 - London
#' \dontrun{
#' kc1 <- importAURN("kc1", year = 2010)
#' # now merge with trajectory data by 'date'
#' lond <- merge(lond, kc1, by = "date")
#'
#' # trajectory plot, no smoothing - and limit lat/lon area of interest
#' # use PSCF
#' trajLevel(subset(lond, lat > 40 & lat < 70 & lon > -20 & lon < 20),
#'   pollutant = "pm10", statistic = "pscf"
#' )
#'
#' # can smooth surface, suing CWT approach:
#' trajLevel(subset(lond, lat > 40 & lat < 70 & lon > -20 & lon < 20),
#'   pollutant = "pm2.5", statistic = "cwt", smooth = TRUE
#' )
#'
#' # plot by season:
#' trajLevel(subset(lond, lat > 40 & lat < 70 & lon > -20 & lon < 20),
#'   pollutant = "pm2.5",
#'   statistic = "pscf", type = "season"
#' )
#' }
trajLevel <- function(
  mydata,
  lon = "lon",
  lat = "lat",
  pollutant = "height",
  type = NULL,
  smooth = FALSE,
  statistic = "frequency",
  percentile = 90,
  lon.inc = 1.0,
  lat.inc = lon.inc,
  limits = NULL,
  breaks = NULL,
  trans = FALSE,
  min.bin = 1,
  .combine = NULL,
  sigma = 1.5,
  cols = "default",
  theme = "default",
  crs = 4326,
  map = TRUE,
  map.res = "medium",
  map.fill = TRUE,
  map.cols = "grey40",
  map.border = "black",
  map.alpha = 0.3,
  map.lwd = 1,
  map.lty = 1,
  grid.col = "deepskyblue",
  grid.nx = 9,
  grid.ny = grid.nx,
  origin = TRUE,
  key.title = NULL,
  key.position = "right",
  key.columns = NULL,
  key.rows = NULL,
  auto.text = TRUE,
  plot = TRUE,
  key = NULL,
  ...
) {
  check_data_frame(mydata)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  check_flags(smooth, map, map.fill, origin, auto.text, plot)
  check_string(lon)
  check_string(lat)
  check_string(pollutant)

  rlang::check_installed(c("sf", "rnaturalearth"))
  if (!map.res %in% c(10, 50, 110, "small", "medium", "large")) {
    cli::cli_abort(
      "{.arg map.res} must be one of {.val {10}}/{.val large}, {.val {50}}/{.val medium} or {.val {110}}/{.val small}."
    )
  }

  # check key.position
  key.position <- check_key_position(key.position, key)

  # checks
  statistic <- tolower(statistic)
  rlang::arg_match(
    statistic,
    c("frequency", "hexbin", "difference", "pscf", "cwt", "sqtba")
  )

  # default colour based on theme; differences are centred on zero
  if (missing(cols)) {
    cols <- get_theme_cols(
      cols,
      theme,
      if (statistic == "difference") "div" else "seq"
    )
  }
  set_theme_map_args(theme)

  # check that SQTBA is not being used with a type
  if (statistic == "sqtba" && !is.null(type)) {
    cli::cli_abort(
      "{.arg type} not available when {.arg statistic} is {.val sqtba}."
    )
  }

  # variables needed in trajectory plots
  vars <- c("date", "lat", "lon", "hour.inc", ".receptor", pollutant)

  # to combine the effects of several receptors
  if (!is.null(.combine)) {
    vars <- c(vars, .combine)
  }

  # use the chosen coordinate columns
  mydata <- set_traj_coords(mydata, lon, lat) |>
    add_receptor_id()

  # check data and set up
  check_type(type, max = 2)
  mydata <- check_prep(
    mydata,
    vars,
    type,
    require_data = TRUE
  ) |>
    check_data_numeric(vars = pollutant)

  # make trajectories crossing the 180th meridian continuous, before gridding.
  # Trajectories needn't be identifiable here, so any which share all of `traj_id`
  # are numbered in the order they appear
  traj_id <- unique(c("date", ".receptor", type, .combine))
  mydata <- dplyr::mutate(
    mydata,
    .traj = dplyr::row_number(),
    .by = dplyr::any_of(c(traj_id, "hour.inc"))
  )
  unwrapped <- unwrap_traj_lon(mydata, by = c(traj_id, ".traj"))
  mydata <- unwrapped$data

  # extra.args
  extra.args <- capture_dots(...)

  extra.args$border <- extra.args$border %||% NA

  if ("method" %in% names(extra.args)) {
    cli::cli_warn(
      "{.arg method} is no longer supported in {.fun openair::trajLevel}, please use {.arg statistic}."
    )
    if (extra.args$method == "hexbin") {
      cli::cli_warn("Setting {.arg statistic} to {.val hexbin}.")
      statistic <- "hexbin"
    }
  }

  # without hexbin, ggplot2 drops the layer with a warning, leaving a blank plot
  if (statistic == "hexbin") {
    rlang::check_installed(
      "hexbin",
      reason = "to use `statistic = \"hexbin\"`."
    )
  }

  if (missing(key.title)) {
    key.title <- switch(
      statistic,
      "frequency" = "% trajectories",
      "hexbin" = "Counts",
      "pscf" = "PSCF \nprobability",
      "sqtba" = if (is.null(.combine)) {
        paste0("SQTBA \n", pollutant)
      } else {
        paste0("SQTBA \n(Normalised)\n", pollutant)
      },
      "difference" = paste0(
        "gridded differences\n(",
        percentile,
        "th percentile)"
      )
    )

    # check if key.header / key.footer are being used
    key.title <- check_key_header(key.title, extra.args)
  }

  # cut data by type
  mydata <- cutData(mydata, type, ...)

  # location of receptor for map projection, used to show location on maps
  sf_origins <- mydata |>
    dplyr::filter(.data$hour.inc == 0) |>
    dplyr::slice_head(n = 1, by = dplyr::all_of(c("lat", "lon", type))) |>
    sf::st_as_sf(coords = c("lon", "lat"), crs = 4326)

  # bin data (SQTBA works on the raw points)
  if (statistic == "sqtba") {
    mydata <- dplyr::select(
      mydata,
      dplyr::any_of(c(
        "date",
        "lon",
        "lat",
        "hour.inc",
        type,
        pollutant,
        .combine
      ))
    )
  } else {
    mydata$ygrid <- round_any(mydata$lat, lat.inc)
    mydata$xgrid <- round_any(mydata$lon, lon.inc)
    mydata <- mydata[, c("date", "xgrid", "ygrid", "hour.inc", type, pollutant)]
  }

  # calculate the gridded statistic: one row per cell, with the statistic in
  # the `pollutant` column
  by <- c("xgrid", "ygrid", type)
  out_data <- switch(
    statistic,
    frequency = ,
    hexbin = traj_grid_frequency(mydata, pollutant, by),
    cwt = traj_grid_cwt(mydata, pollutant, by),
    pscf = traj_grid_pscf(mydata, pollutant, by, percentile),
    difference = traj_grid_difference(
      mydata,
      pollutant,
      by,
      percentile,
      min.bin
    ),
    sqtba = traj_grid_sqtba(
      mydata,
      pollutant,
      .combine,
      sigma,
      lat.inc,
      lon.inc,
      min.bin
    )
  )

  if (smooth) {
    out_data <- map_type(
      out_data,
      type = type,
      \(x) smooth_trajgrid(x, z = pollutant)
    )
  }

  # frequencies and differences are binned by default; others only if `breaks`
  # are given
  grid_breaks <- if (missing(breaks)) {
    switch(
      statistic,
      frequency = ,
      hexbin = breakOpts(
        breaks = c(0, 1, 5, 10, 25, 100),
        labels = c("0 to 1", "1 to 5", "5 to 10", "10 to 25", "25 to 100"),
        include.lowest = TRUE
      ),
      difference = breakOpts(
        breaks = c(-Inf, -10, -5, -1, 1, 5, 10, Inf),
        labels = c(
          "<-10",
          "-10 to -5",
          "-5 to -1",
          "-1 to 1",
          "1 to 5",
          "5 to 10",
          ">10"
        ),
        include.lowest = TRUE
      )
    )
  } else {
    breaks
  }
  if (!is.null(grid_breaks)) {
    break_opts <- resolve_break_opts(grid_breaks, extra.args)
    out_data <- dplyr::mutate(
      out_data,
      !!pollutant := cut_plot_breaks(.data[[pollutant]], opts = break_opts)
    )
  }

  # record how the statistic was calculated in the output
  settings <- list(statistic = statistic)
  if (statistic %in% c("pscf", "difference")) {
    settings$percentile <- percentile
  }
  if (statistic == "sqtba") {
    settings$sigma <- sigma
    settings$combine <- .combine
  }
  out_data <- dplyr::mutate(
    dplyr::ungroup(out_data),
    !!!settings,
    .before = dplyr::everything()
  )

  # recalculate lon.inc/lat.inc based on smoothed data
  if (smooth) {
    grid_step <- function(x) {
      steps <- diff(sort(unique(x)))
      steps[[1]]
    }
    lon.inc <- grid_step(out_data$xgrid[out_data$ygrid == out_data$ygrid[[1]]])
    lat.inc <- grid_step(out_data$ygrid[out_data$xgrid == out_data$xgrid[[1]]])
  }

  # to allow for basemaps to be multicoloured, we need to work out the number of
  # panels in the plot (one panel if there is no `type`)
  n_types <- prod(purrr::map_int(type, \(i) nlevels(mydata[[i]])))

  # turn data into spatial object: a square polygon around each grid centre
  out_data_sf <-
    out_data |>
    dplyr::mutate(
      geometry = purrr::map2(
        .data$xgrid,
        .data$ygrid,
        \(x, y) {
          sf::st_polygon(list(rbind(
            c(x - lon.inc / 2, y - lat.inc / 2),
            c(x + lon.inc / 2, y - lat.inc / 2),
            c(x + lon.inc / 2, y + lat.inc / 2),
            c(x - lon.inc / 2, y + lat.inc / 2),
            c(x - lon.inc / 2, y - lat.inc / 2)
          )))
        }
      )
    ) |>
    sf::st_as_sf(crs = 4326) |>
    # needs to stay as lat/lng if using hexbin
    sf::st_transform(crs = ifelse(statistic == "hexbin", 4326, crs))

  # get bbox - axis limits
  bbox <- sf::st_bbox(out_data_sf)
  extra.args$xlim <- extra.args$xlim %||% unname(bbox[c(1, 3)])
  extra.args$ylim <- extra.args$ylim %||% unname(bbox[c(2, 4)])

  worldmap <- function(...) {
    layer_worldmap(
      n_maps = n_types,
      map.res = map.res,
      map.cols = map.cols,
      map.border = map.border,
      map.lwd = map.lwd,
      map.lty = map.lty,
      shift_lon = unwrapped$shifted,
      ...
    )
  }

  # base plot & themes
  thePlot <- ggplot2::ggplot(data = out_data_sf) +
    theme_openair(
      theme = theme,
      coord = "sf",
      key.position,
      extra.args = extra.args,
      grid.col = grid.col
    ) +
    get_facet(
      type,
      extra.args,
      drop = FALSE,
      auto.text = auto.text
    ) +
    labs_openair(
      extra.args,
      auto.text,
      fill = key.title
    )

  # filled map underneath the data
  if (map) {
    thePlot <- thePlot +
      worldmap(
        crs = crs,
        map.fill = map.fill,
        map.alpha = map.alpha,
        xlim = extra.args$xlim,
        ylim = extra.args$ylim
      )
  }

  if (statistic != "hexbin") {
    # gridded statistics, binned (discrete) or continuous
    thePlot <-
      thePlot +
      ggplot2::geom_sf(
        data = out_data_sf,
        ggplot2::aes(fill = .data[[pollutant]]),
        colour = extra.args$border,
        show.legend = TRUE
      ) +
      scale_fill_openair(
        is.factor(out_data_sf[[pollutant]]),
        cols = cols,
        key.position = key.position,
        levels = levels(out_data_sf[[pollutant]]),
        key.columns = key.columns,
        key.rows = key.rows,
        na.value = NA,
        limits = limits,
        transform = get_scale_transform(trans)
      )

    # map borders on top of the data
    if (map) {
      thePlot <- thePlot +
        worldmap(
          crs = crs,
          map.fill = FALSE,
          map.alpha = 0,
          xlim = extra.args$xlim,
          ylim = extra.args$ylim
        )
    }

    if (origin) {
      thePlot <- thePlot +
        ggplot2::geom_sf(data = sf::st_transform(sf_origins, crs = crs))
    }

    thePlot <-
      thePlot +
      ggplot2::coord_sf(
        xlim = extra.args$xlim,
        ylim = extra.args$ylim,
        default_crs = crs,
        crs = crs
      ) +
      ggplot2::scale_x_continuous(
        breaks = scales::breaks_pretty(grid.nx),
        expand = c(0, 0)
      ) +
      ggplot2::scale_y_continuous(
        breaks = scales::breaks_pretty(grid.ny),
        expand = c(0, 0)
      )
  } else {
    # hexbin needs separate handling - everything needs to be set as lat/lng as
    # ggplot2 needs to transform everything simultaneously
    break_opts <- resolve_break_opts(breaks, extra.args)

    thePlot <-
      thePlot +
      ggplot2::geom_hex(
        data = mydata,
        show.legend = TRUE,
        ggplot2::aes(
          x = .data$xgrid,
          y = .data$ygrid,
          fill = cut_plot_breaks(ggplot2::after_stat(.data$count), break_opts),
          alpha = as.integer(ggplot2::after_stat(.data$count) >= min.bin)
        ),
        binwidth = min(c(lat.inc * 1.5, lon.inc * 1.5))
      )

    if (map) {
      thePlot <- thePlot +
        worldmap(crs = 4326, map.fill = FALSE, map.alpha = map.alpha)
    }

    if (origin) {
      thePlot <- thePlot +
        ggplot2::geom_sf(data = sf_origins)
    }

    thePlot <-
      thePlot +
      ggplot2::coord_sf(
        xlim = extra.args$xlim,
        ylim = extra.args$ylim,
        default_crs = 4326,
        crs = crs
      ) +
      ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(grid.nx)) +
      ggplot2::scale_y_continuous(breaks = scales::breaks_pretty(grid.ny)) +
      ggplot2::scale_alpha_identity()

    if (missing(breaks)) {
      if (missing(trans)) {
        trans <- scales::transform_log10()
      }

      thePlot <-
        thePlot +
        ggplot2::scale_fill_stepsn(
          colors = resolve_colour_opts(cols, 100),
          n.breaks = 15,
          limits = c(min.bin, NA),
          transform = get_scale_transform(trans)
        ) +
        ggplot2::guides(
          fill = guide_openair(
            key.position,
            type = "coloursteps",
            show.limits = TRUE
          )
        )
    } else if (is.null(break_opts$breaks)) {
      thePlot <- thePlot +
        scale_fill_openair(
          FALSE,
          cols = cols,
          key.position = key.position,
          na.value = NA,
          limits = limits
        )
    } else {
      # levels come from after_stat(), so aren't known here
      thePlot <- thePlot +
        scale_fill_openair(
          TRUE,
          cols = cols,
          key.position = key.position,
          key.columns = key.columns,
          key.rows = key.rows
        )
    }
  }

  # make legends full width
  thePlot <- thePlot + theme_legend_key(key.position)

  new_openair(
    plot = thePlot,
    data = out_data,
    draw = plot
  )
}

# Gridded statistics ------------------------------------------------------
#
# Each takes the binned trajectory points and returns one row per grid cell
# (`by`): the cell, the number of points in it (`count`) and the statistic, in
# the `pollutant` column.

# Percentage of trajectory points in each cell, relative to the busiest cell
traj_grid_frequency <- function(mydata, pollutant, by) {
  mydata |>
    dplyr::summarise(count = length(.data$date), .by = dplyr::all_of(by)) |>
    dplyr::mutate(!!pollutant := 100 * .data$count / max(.data$count))
}

# Concentration weighted trajectory: mean concentration in each cell,
# down-weighted where there are few points
traj_grid_cwt <- function(mydata, pollutant, by) {
  out <- dplyr::summarise(
    mydata,
    count = length(.data$date),
    !!pollutant := mean(.data[[pollutant]], na.rm = TRUE),
    .by = dplyr::all_of(by)
  )
  weight <- dplyr::case_when(
    out$count <= 10 ~ 0.05,
    out$count <= 20 ~ 0.42,
    out$count <= 80 ~ 0.7,
    .default = 1
  )
  out[[pollutant]] <- out[[pollutant]] * weight
  out
}

# Potential source contribution function: proportion of points in each cell
# above the `percentile` of concentrations, down-weighted where there are fewer
# points than average
traj_grid_pscf <- function(mydata, pollutant, by, percentile) {
  q <- stats::quantile(
    mydata[[pollutant]],
    probs = percentile / 100,
    na.rm = TRUE
  )
  out <- dplyr::summarise(
    mydata,
    count = length(.data$date),
    !!pollutant := length(which(.data[[pollutant]] > q)) / .data$count,
    .by = dplyr::all_of(by)
  )
  n <- mean(out$count)
  weight <- dplyr::case_when(
    out$count <= n / 2 ~ 0.15,
    out$count <= n ~ 0.5,
    out$count <= 2 * n ~ 0.75,
    .default = 1
  )
  out[[pollutant]] <- out[[pollutant]] * weight
  out
}

# Difference between the frequencies of points above the `percentile` of
# concentrations and of all points, for cells with at least `min.bin` points
traj_grid_difference <- function(mydata, pollutant, by, percentile, min.bin) {
  q <- stats::quantile(
    mydata[[pollutant]],
    probs = percentile / 100,
    na.rm = TRUE
  )
  out <- dplyr::summarise(
    mydata,
    count = length(.data$date),
    high = length(which(.data[[pollutant]] > q)),
    .by = dplyr::all_of(by)
  )
  out[[pollutant]] <- 100 *
    out$high /
    max(out$high) -
    100 * out$count / max(out$count)
  out$high <- NULL
  dplyr::filter(out, .data$count >= min.bin)
}

# Simplified quantitative transport bias analysis, on a receptor grid covering
# the trajectories. With `.combine`, each receptor's contributions are
# normalised before averaging.
traj_grid_sqtba <- function(
  mydata,
  pollutant,
  .combine,
  sigma,
  lat.inc,
  lon.inc,
  min.bin
) {
  mydata <- mydata |>
    dplyr::mutate(sigma = .env$sigma * abs(.data$hour.inc)) |>
    tidyr::drop_na(dplyr::all_of(pollutant))

  # use trajectory data to determine grid size - don't go to extremes
  grid_seq <- function(x, inc) {
    seq(
      round(stats::quantile(x, probs = 0.002)),
      round(stats::quantile(x, probs = 0.998)),
      by = inc
    )
  }
  r_grid <- tidyr::expand_grid(
    lat = grid_seq(mydata$lat, lat.inc),
    lon = grid_seq(mydata$lon, lon.inc)
  ) |>
    as.matrix()

  out <- if (is.null(.combine)) {
    calc_sqtba(mydata, r_grid, pollutant, min.bin) |>
      dplyr::rename(!!pollutant := "SQTBA")
  } else {
    mydata |>
      dplyr::group_by(dplyr::across(.combine)) |>
      dplyr::group_modify(~ calc_sqtba(.x, r_grid, pollutant, min.bin)) |>
      dplyr::mutate(SQTBA_norm = .data$SQTBA / mean(.data$SQTBA)) |>
      dplyr::group_by(.data$ygrid, .data$xgrid) |>
      dplyr::summarise(
        SQTBA = mean(.data$SQTBA),
        SQTBA_norm = mean(.data$SQTBA_norm)
      ) |>
      dplyr::ungroup() |>
      dplyr::mutate(SQTBA_norm = .data$SQTBA_norm * mean(.data$SQTBA)) |>
      dplyr::rename(!!pollutant := "SQTBA_norm")
  }

  out |>
    dplyr::rename(dplyr::any_of(c(count = "n"))) |>
    dplyr::select(
      -dplyr::any_of(c("lat_rnd", "lon_rnd", "Q", "Q_c", "SQTBA"))
    ) |>
    dplyr::relocate(
      dplyr::any_of("count"),
      .before = dplyr::all_of(pollutant)
    ) |>
    dplyr::relocate("xgrid", .before = "ygrid")
}

# SQTBA functions -------------------------------------------------------

# R wrapper around the C++ kernel (calc_sqtba_cpp in src/sqtba.cpp).
# mydata must already have:
#   - sigma column = sigma_base * |hour.inc|  (set in trajLevel before calling)
#   - no NAs in pollutant                     (drop_na applied in trajLevel)
calc_sqtba <- function(mydata, r_grid, pollutant, min.bin) {
  # Prepare trajectory data: filter hour.inc, compute per-date weights
  traj_df <- mydata |>
    dplyr::filter(abs(.data$hour.inc) > 1) |>
    dplyr::mutate(weight = 1 / dplyr::n(), .by = "date")

  # Grid sorted by lat ascending — required for binary-search skipping in C++
  grid_df <- dplyr::as_tibble(r_grid) |>
    dplyr::arrange(.data$lat, .data$lon)

  # C++ kernel: for every (trajectory point, grid cell) pair within the
  # per-point 5-sigma bounding box, accumulate Gaussian-weighted Q and Q_c
  res <- calc_sqtba_cpp(
    traj_lat = traj_df$lat,
    traj_lon = traj_df$lon,
    traj_sigma = traj_df$sigma,
    traj_pollutant = traj_df[[pollutant]],
    traj_weight = traj_df$weight,
    grid_lat = grid_df$lat,
    grid_lon = grid_df$lon
  )

  # Compute SQTBA = Q_c / Q per grid cell; 0 where no contributions
  grid_result <- grid_df |>
    dplyr::mutate(
      Q = res$Q,
      Q_c = res$Q_c,
      SQTBA = dplyr::if_else(.data$Q > 0, .data$Q_c / .data$Q, 0),
      lat_rnd = round(.data$lat),
      lon_rnd = round(.data$lon)
    )

  # min.bin filter: drop grid cells with fewer than min.bin trajectory points
  # in the same integer-degree bucket
  grid_counts <- mydata |>
    dplyr::mutate(lat_rnd = round(.data$lat), lon_rnd = round(.data$lon)) |>
    dplyr::count(.data$lat_rnd, .data$lon_rnd) |>
    dplyr::filter(.data$n >= min.bin)

  grid_result |>
    dplyr::inner_join(grid_counts, by = c("lat_rnd", "lon_rnd")) |>
    dplyr::rename(xgrid = "lon", ygrid = "lat")
}

smooth_trajgrid <- function(mydata, z, k = 50, dist = 0.05) {
  myform <- stats::formula(paste0(z, "^0.5 ~ s(xgrid, ygrid, k = ", k, ")"))

  res <- 101
  Mgam <- mgcv::gam(myform, data = mydata)

  new.data <- expand.grid(
    xgrid = seq(min(mydata$xgrid), max(mydata$xgrid), length = res),
    ygrid = seq(min(mydata$ygrid), max(mydata$ygrid), length = res)
  )

  pred <- mgcv::predict.gam(Mgam, newdata = new.data)
  pred <- as.vector(pred)^2

  new.data[, z] <- pred

  # exlcude too far
  # exclude predictions too far from data (from mgcv)
  x <- seq(min(mydata$xgrid), max(mydata$xgrid), length = res)
  y <- seq(min(mydata$ygrid), max(mydata$ygrid), length = res)

  wsp <- rep(x, res)
  wdp <- rep(y, rep(res, res))

  ## data with gaps caused by min.bin
  all.data <-
    stats::na.omit(data.frame(xgrid = mydata$xgrid, ygrid = mydata$ygrid, z))

  ind <- with(
    all.data,
    mgcv::exclude.too.far(wsp, wdp, mydata$xgrid, mydata$ygrid, dist = dist)
  )

  new.data[ind, z] <- NA

  new.data <- tidyr::drop_na(new.data)

  dplyr::tibble(new.data)
}
