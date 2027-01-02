#' Trajectory line plots with conditioning
#'
#' This function plots back trajectories. This function requires that data are
#' imported using the [importTraj()] function, or matches that structure.
#'
#' Several types of trajectory plot are available:
#'
#' - [trajPlot()] by default will plot each lat/lon location showing the origin
#' of each trajectory, if no `pollutant` is supplied.
#'
#' - If a pollutant is given, by merging the trajectory data with concentration
#' data, the trajectories are colour-coded by the concentration of `pollutant`.
#' With a long time series there can be lots of overplotting making it difficult
#' to gauge the overall concentration pattern. In these cases setting `alpha` to
#' a low value e.g. 0.1 can help.
#'
#' The user can also show points instead of lines by `plot.type = "p"`.
#'
#' Note that [trajPlot()] will plot only the full length trajectories. This
#' should be remembered when selecting only part of a year to plot.
#'
#' @inheritParams shared_openair_params
#' @inheritParams scatterPlot
#'
#' @param mydata Data frame, the result of importing a trajectory file using
#'   [importTraj()].
#'
#' @param lon,lat Columns containing the decimal longitude and latitude.
#'
#' @param pollutant Pollutant (or any numeric column) to be plotted, if any.
#'   Alternatively, use `group`.
#'
#' @param crs The coordinate reference system to use for plotting. Defaults to
#'   `4326`, which is the WGS84 geographic coordinate system, the standard,
#'   unprojected latitude/longitude system used in GPS, Google Earth, and GIS
#'   mapping. Other `crs` values are available - for example, `27700` will use
#'   the the OSGB36/British National Grid.
#'
#' @param map Should a base map be drawn? If `TRUE` the world base map provided
#'   by [ggplot2::map_data()] will be used.
#'
#' @param group A condition to colour the plot by, passed to [cutData()]. An
#'   alternative to `pollutant`, and used preferentially to `pollutant` if both
#'   are set.
#'
#' @param map.res The scale of the map to use. One of `110`, `50`, `10` or
#'   `small`, `medium`, `large`. Passed to [rnaturalearth::ne_countries()].
#'
#' @param map.fill Should the base map be a filled polygon? Default is to fill
#'   countries.
#'
#' @param map.cols If `map.fill = TRUE` `map.cols` controls the fill colour.
#'   Examples include `map.fill = "grey40"` and `map.fill =
#'   openColours("default", 10)`. The latter colours the countries and can help
#'   differentiate them.
#'
#' @param map.border The colour to use for the map outlines/borders. Defaults to
#'   `"black"`.
#'
#' @param map.alpha The transparency level of the filled map which takes values
#'   from 0 (full transparency) to 1 (full opacity). Setting it below 1 can help
#'   view trajectories, trajectory surfaces etc. *and* a filled base map.
#'
#' @param map.lwd The map line width, a positive number, defaulting to `1`.
#'
#' @param map.lty The map line type. Line types can either be specified as an
#'   integer (`0` = blank, `1` = solid (default), `2` = dashed, `3` = dotted,
#'   `4` = dotdash, `5` = longdash, `6` = twodash) or as one of the character
#'   strings "blank", "solid", "dashed", "dotted", "dotdash", "longdash", or
#'   "twodash", where "blank" uses 'invisible lines' (i.e., does not draw them).
#'
#' @param grid.col The colour of the map grid to be used. To remove the grid set
#'   `grid.col = "transparent"`.
#'
#' @param grid.nx,grid.ny The approximate number of ticks to draw on the map
#'   grid. `grid.nx` defaults to `9`, and `grid.ny` defaults to whatever value
#'   is passed to `grid.nx`. Setting both values to `0` will remove the grid
#'   entirely. The number of ticks is approximate as this value is passed to
#'   [scales::breaks_pretty()] to determine nice-looking, round breakpoints.
#'
#' @param npoints A dot is placed every `npoints` along each full trajectory.
#'   For hourly back trajectories points are plotted every `npoint` hours. This
#'   helps to understand where the air masses were at particular times and get a
#'   feel for the speed of the air (points closer together correspond to slower
#'   moving air masses). If `npoints = NULL` then no points are added.
#'
#' @param breaks `breaks` bins a continuous `pollutant` into discrete colours. It
#'   can either take a single number (e.g., `breaks = 5`) to split the scale into
#'   quantiles, a vector of numbers (e.g., `breaks = c(0, 50, 100, 200, 500)`) to
#'   define specific break-points, or a named list. See [breakOpts()] for more
#'   details. `breaks` aren't used when colouring by `group`.
#'
#' @param origin If true a filled circle dot is shown to mark the receptor
#'   point.
#'
#' @return an [openair][openair-package] object
#' @export
#' @family trajectory analysis functions
#' @author David Carslaw
#' @author Jack Davison
#' @examples
#' \dontrun{
#' # show a simple case with no pollutant i.e. just the trajectories
#' # let's check to see where the trajectories were coming from when
#' # Heathrow Airport was closed due to the Icelandic volcanic eruption
#' # 15--21 April 2010.
#' # import trajectories for London and plot
#'
#' lond <- importTraj("london", 2010)
#'
#' # well, HYSPLIT seems to think there certainly were conditions where trajectories
#' # orginated from Iceland...
#' trajPlot(selectByDate(lond, start = "15/4/2010", end = "21/4/2010"))
#'
#' # plot by day, need a column that makes a date
#' lond$day <- as.Date(lond$date)
#' trajPlot(
#'   selectByDate(lond, start = "15/4/2010", end = "21/4/2010"),
#'   type = "day"
#' )
#'
#' # or show each day grouped by colour, with some other options set
#' trajPlot(
#'   selectByDate(lond, start = "15/4/2010", end = "21/4/2010"),
#'   group = "day",
#'   cols = "turbo",
#'   key.position = "right",
#'   key.columns = 1,
#'   linewidth = 2,
#'   size = 4
#' )
#' }
trajPlot <- function(
  mydata,
  lon = "lon",
  lat = "lat",
  pollutant = NULL,
  type = NULL,
  group = NULL,
  cols = "default",
  theme = "default",
  crs = 4326,
  map = TRUE,
  map.res = "medium",
  map.fill = TRUE,
  map.cols = "grey40",
  map.border = "black",
  map.alpha = 0.4,
  map.lwd = 1,
  map.lty = 1,
  grid.col = "deepskyblue",
  grid.nx = 9,
  grid.ny = grid.nx,
  npoints = 12,
  breaks = NULL,
  origin = TRUE,
  key.title = group,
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
  group <- normalise_type(group)

  check_flags(map, map.fill, origin, auto.text, plot)
  check_string(lon)
  check_string(lat)
  check_string(pollutant, null = TRUE)

  rlang::check_installed(c("sf", "rnaturalearth"))
  if (!map.res %in% c(10, 50, 110, "small", "medium", "large")) {
    cli::cli_abort(
      "{.arg map.res} must be one of {.val {10}}/{.val large}, {.val {50}}/{.val medium} or {.val {110}}/{.val small}."
    )
  }

  # check key.position
  key.position <- check_key_position(key.position, key)

  # default colour based on theme
  if (missing(cols)) {
    cols <- get_theme_cols(cols, theme, "seq")
  }
  set_theme_map_args(theme)

  # favour group over pollutant - set a flag to see if `cutData()` is needed
  group_is_pollutant <- !is.null(pollutant) && is.null(group)
  group <- group %||% pollutant

  # variables needed in trajectory plots
  vars <- c("date", "date2", lat, lon, "hour.inc", pollutant)

  # if group is present, need to add that list of variables unless it is a
  # pre-defined date-based one
  if (!is.null(group)) {
    if (group %in% date_types || any(type %in% date_types)) {
      if (group %in% date_types) {
        vars <- unique(c(vars, "date")) ## don't need group because it is
        ## defined by date
      } else {
        vars <- unique(c(vars, "date", group))
      }
    } else {
      vars <- unique(c(vars, group))
    }
  }

  # check data and prepare for plotting
  check_type(type, max = 2)
  mydata <- check_prep(
    mydata,
    vars,
    type,
    require_data = TRUE
  )
  if (group_is_pollutant && !is.null(breaks)) {
    mydata <- check_data_numeric(mydata, vars = pollutant)
  }
  mydata <- cutData(mydata, type = type, ...)

  # prepare group, unless `pollutant` is being used; numeric groups are binned
  # by cutData() so are treated as ordered in the key
  group_is_binned <- !group_is_pollutant &&
    !is.null(group) &&
    is.numeric(mydata[[group]])
  if (!group_is_pollutant) {
    mydata <- cutData(mydata, type = group, is.axis = TRUE)
  }

  # if no group at all, need a dummy group
  if (is.null(group)) {
    mydata$theGroup <- factor("(all)")
    group <- "theGroup"
  }

  # remove any rows with missing lat/lon
  mydata <- tidyr::drop_na(mydata, dplyr::all_of(c(lat, lon)))

  # make trajectories crossing the 180th meridian continuous
  unwrapped <- unwrap_traj_lon(mydata, lon = lon, by = c("date", type))
  mydata <- unwrapped$data

  # slect only full length trajectories
  mydata <- mydata[order(mydata$date, mydata$hour.inc), ]

  # length of back mydataectories
  mydata$len <- stats::ave(mydata[[lat]], mydata$date, FUN = length)

  # find length of back trajectories, choose most frequent
  # so that partial trajectories are not plotted
  n <- as.numeric(names(which.max(table(abs(mydata$len)))))
  mydata <- dplyr::filter(mydata, .data$len == n)

  # does the colour change along trajectories (e.g., `pollutant = "height"`)?
  path_vars <- c("date", type)
  group_varies <- varies_along_traj(mydata, group, by = path_vars)

  # ensure there are no duplicate trajectories in dataframe; a pollutant that
  # changes along a trajectory can't tell different trajectories apart
  id_vars <- c("date", "date2", type)
  if (!(group_is_pollutant && group_varies)) {
    id_vars <- c(id_vars, group)
  }
  count_check <- dplyr::count(mydata, dplyr::across(dplyr::all_of(id_vars)))
  if (any(count_check$n > 1)) {
    cli::cli_abort(
      c(
        "x" = "Duplicates in {.field date2} detected. Does {.arg mydata} contain multiple trajectories from different origins?",
        "i" = "Try setting {.arg type} or {.arg group} to silence this error."
      )
    )
  }

  # extra.args
  extra.args <- capture_dots(...)

  # only a continuous `pollutant` is binned by `breaks`
  break_opts <- resolve_break_opts(breaks, extra.args)
  use_breaks <- group_is_pollutant && !is.null(break_opts$breaks)

  # check if deprecated key.header / key.footer are being used
  if (uses_key_header(extra.args)) {
    key.title <- check_key_header(key.title, extra.args)
  }

  # aspect, size
  extra.args$plot.type <- extra.args$plot.type %||% "l"
  extra.args$size <- extra.args$size %||% 1
  extra.args$linetype <- extra.args$linetype %||% 1
  extra.args$linewidth <- extra.args$linewidth %||% 1
  extra.args$alpha <- extra.args$alpha %||% 1

  # convert traj data to simple features
  sf_points <- sf::st_as_sf(mydata, coords = c(lon, lat), crs = 4326) |>
    sf::st_transform(crs = crs)

  # get origin
  sf_origins <- dplyr::filter(sf_points, .data$hour.inc == 0) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c("geometry", type, group))))

  # get bbox - axis limits
  bbox <- sf::st_bbox(sf_points)
  extra.args$xlim <- extra.args$xlim %||% unname(bbox[c(1, 3)])
  extra.args$ylim <- extra.args$ylim %||% unname(bbox[c(2, 4)])

  # create lines from points, grouped by date and type (and group if present);
  # if the colour changes along them, each needs to be split into segments
  if (group_varies) {
    sf_lines <- traj_segments(sf_points, by = path_vars)
  } else {
    sf_lines <- sf_points |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c(path_vars, group)))) |>
      dplyr::summarise(do_union = FALSE) |>
      dplyr::ungroup() |>
      sf::st_cast("LINESTRING")
  }

  # bin the pollutant if `breaks` are given. NB: needs to be after creating the
  # lines, as its exact values can tell apart trajectories with the same date
  if (use_breaks) {
    values <- mydata[[group]]
    bins <- cut_plot_breaks(values, break_opts)
    sf_lines[[group]] <- bins[match(sf_lines[[group]], values)]
    sf_points[[group]] <- bins[match(sf_points[[group]], values)]
    mydata[[group]] <- bins
  }

  # get points every npoints hours; filtering by NA gives no points
  npoints <- na_to_null(npoints) %||% NA
  sf_points <- dplyr::filter(
    sf_points,
    .data$hour.inc %% npoints == 0
  )

  # if plot.type is points, remove lines
  if (extra.args$plot.type == "p") {
    sf_lines <- utils::head(sf_lines, n = 0)
  }

  # to allow for basemaps to be multicoloured, we need to work out the number of
  # panels in the plot
  # (one panel if there is no `type`)
  n_types <- prod(vapply(type, function(i) nlevels(sf_lines[[i]]), integer(1)))

  # base plot & themes
  thePlot <- ggplot2::ggplot() +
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
      auto.text = auto.text
    ) +
    labs_openair(
      extra.args,
      auto.text,
      colour = key.title
    )

  # add map if requested
  if (map) {
    thePlot <- thePlot +
      layer_worldmap(
        crs,
        n_maps = n_types,
        map.res = map.res,
        map.fill = map.fill,
        map.cols = map.cols,
        map.border = map.border,
        map.alpha = map.alpha,
        map.lwd = map.lwd,
        map.lty = map.lty,
        xlim = extra.args$xlim,
        ylim = extra.args$ylim,
        shift_lon = unwrapped$shifted
      )
  }

  # round ends hide the joins between segments, but would overlap visibly if
  # transparent
  lineend <- if (group_varies && extra.args$alpha == 1) "round" else "butt"

  # show bins without any data in the key
  show_legend <- if (use_breaks) TRUE else NA

  # add lines/points - needs to be done before setting coordinates. NB: one layer
  # of each, as a layer per trajectory is very slow
  if (nrow(sf_lines) > 0) {
    thePlot <- thePlot +
      ggplot2::geom_sf(
        data = sf_lines,
        ggplot2::aes(color = .data[[group]]),
        linetype = extra.args$linetype,
        linewidth = extra.args$linewidth / 1.5,
        lineend = lineend,
        alpha = extra.args$alpha,
        show.legend = show_legend
      )
  }
  if (nrow(sf_points) > 0) {
    thePlot <- thePlot +
      ggplot2::geom_sf(
        data = sf_points,
        ggplot2::aes(color = .data[[group]]),
        size = extra.args$size,
        alpha = extra.args$alpha,
        show.legend = show_legend
      )
  }

  # add origin point if requested
  if (origin) {
    thePlot <- thePlot +
      ggplot2::geom_sf(data = sf_origins)
  }

  # axis scales
  thePlot <-
    thePlot +
    ggplot2::coord_sf(
      xlim = extra.args$xlim,
      ylim = extra.args$ylim,
      default_crs = crs,
      crs = crs
    ) +
    ggplot2::scale_x_continuous(breaks = scales::breaks_pretty(grid.nx)) +
    ggplot2::scale_y_continuous(breaks = scales::breaks_pretty(grid.ny))

  # colours
  if (is.factor(mydata[[group]])) {
    n_cols <- nlevels(mydata[[group]])
    thePlot <-
      thePlot +
      scale_discrete_openair(
        cols,
        # keep missing values out of the key if binned
        breaks = if (use_breaks) {
          levels(mydata[[group]])
        } else {
          ggplot2::waiver()
        },
        labels = label_openair(auto.text)
      ) +
      ggplot2::guides(
        colour = guide_openair(
          key.position,
          reverse = group_is_binned || use_breaks,
          ncol = key.columns,
          nrow = key.rows
        )
      )

    if (n_cols <= 1) {
      thePlot <- thePlot + ggplot2::guides(color = ggplot2::guide_none())
    }
  } else {
    thePlot <-
      thePlot +
      ggplot2::scale_color_gradientn(
        colours = resolve_colour_opts(cols, 100),
        oob = scales::oob_squish,
        label = if (lubridate::is.POSIXct(mydata[[group]])) {
          \(x) scales::label_date()(as.POSIXct(x))
        } else if (lubridate::is.Date(mydata[[group]])) {
          \(x) scales::label_date()(as.Date(x))
        } else {
          scales::label_comma()
        }
      ) +
      ggplot2::guides(
        colour = guide_openair(key.position, type = "colourbar")
      )

    thePlot <- thePlot + theme_legend_key(key.position)
  }

  new_openair(
    plot = thePlot,
    data = dplyr::tibble(mydata),
    draw = plot
  )
}

# Does `group` change along any individual trajectory? `by` identifies
# trajectories. If `group` is constant along them (even if it separates several
# with the same `by`, e.g., different sites), each of its values has every hour.
varies_along_traj <- function(mydata, group, by) {
  hours <- dplyr::distinct(
    mydata,
    dplyr::across(dplyr::all_of(c(by, group, "hour.inc")))
  )
  n_group <- dplyr::count(hours, dplyr::across(dplyr::all_of(c(by, group))))
  n_all <- dplyr::summarise(
    hours,
    n_all = dplyr::n_distinct(.data$hour.inc),
    .by = dplyr::all_of(by)
  )
  n_group <- dplyr::left_join(n_group, n_all, by = by)
  any(n_group$n < n_group$n_all)
}

# Split trajectories (`by`) into a line between each pair of consecutive points,
# each with the data of its earlier point, so colour can change along them
traj_segments <- function(sf_points, by) {
  sf_points <- dplyr::arrange(
    sf_points,
    dplyr::across(dplyr::all_of(c(by, "hour.inc")))
  )
  id <- sf_points |>
    sf::st_drop_geometry() |>
    dplyr::mutate(.id = dplyr::cur_group_id(), .by = dplyr::all_of(by)) |>
    dplyr::pull(".id")
  xy <- sf::st_coordinates(sf_points)

  # points followed by another from the same trajectory
  starts <- which(diff(id) == 0)
  lines <- purrr::map(starts, \(i) sf::st_linestring(xy[c(i, i + 1), ]))

  sf::st_set_geometry(
    sf_points[starts, ],
    sf::st_sfc(lines, crs = sf::st_crs(sf_points))
  )
}

# Function that adds a world map as an sf layer
layer_worldmap <- function(
  crs,
  n_maps,
  map.res,
  map.fill,
  map.cols,
  map.border,
  map.alpha,
  map.lwd,
  map.lty,
  xlim = NULL,
  ylim = NULL,
  shift_lon = FALSE
) {
  map_sf <- rnaturalearth::ne_countries(scale = map.res)

  # trajectories crossing the 180th meridian are plotted with 0-360
  # longitudes (see unwrap_traj_lon()), so lat/lon maps must match
  if (shift_lon && isTRUE(sf::st_is_longlat(sf::st_crs(crs)))) {
    map_sf <- shift_worldmap(map_sf)
  }

  map_sf <- map_sf |>
    crop_worldmap(crs = crs, xlim = xlim, ylim = ylim) |>
    sf::st_transform(crs = crs)

  if (!map.fill) {
    map.cols <- "transparent"
  }

  # back-compatibility - need to be able to provide a vector of colours
  n_groups <- dplyr::n_distinct(map_sf$group) * n_maps
  while (length(map.cols) < n_groups) {
    map.cols <- c(map.cols, map.cols)
  }
  map.cols <- map.cols[1:n_groups]

  ggplot2::geom_sf(
    data = map_sf,
    colour = map.border,
    fill = map.cols,
    alpha = map.alpha,
    linewidth = map.lwd / 10,
    linetype = map.lty
  )
}

# If any trajectory crosses the 180th meridian (i.e., jumps by more than 180
# degrees longitude between consecutive points), move all longitudes to 0-360
# so trajectories are continuous, e.g., 179, 181, 183 rather than 179, -179,
# -177. Otherwise they are drawn (and gridded) across the whole world. `lon` is
# the name of the longitude column and `by` identifies individual trajectories.
# Returns the data and whether it changed.
unwrap_traj_lon <- function(mydata, lon = "lon", by = "date") {
  crosses_180 <- mydata |>
    dplyr::filter(!is.na(.data[[lon]])) |>
    dplyr::arrange(.data$hour.inc) |>
    dplyr::summarise(
      jump = any(abs(diff(.data[[lon]])) > 180),
      .by = dplyr::any_of(by)
    ) |>
    dplyr::pull("jump") |>
    any()

  if (crosses_180) {
    mydata[[lon]] <- mydata[[lon]] %% 360
  }

  list(data = mydata, shifted = crosses_180)
}

# Move a lat/lon world map to 0-360 longitudes, to match trajectories that have
# been through unwrap_traj_lon()
shift_worldmap <- function(world) {
  s2_was_on <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_was_on)), add = TRUE)

  # NB: repair after shifting, as shifting can make polygons invalid (e.g.,
  # Antarctica, which spans all longitudes)
  world |>
    sf::st_shift_longitude() |>
    sf::st_make_valid() |>
    suppressWarnings() |>
    suppressMessages()
}

# Crop the (lat/lon) world map to the plotted area before it is projected.
# Projecting the whole world into a local projection (e.g., NZTM, EPSG:2193)
# smears countries far from its centre, or across its edges, into bands across
# the plot. `xlim`/`ylim` are the plot limits in `crs`. Clipping is planar
# (GEOS) in lat/lon, as s2 rejects some Natural Earth polygons; regions crossing
# the 180th meridian are handled by working in 0-360 longitudes. Falls back to
# the whole map if anything goes wrong.
crop_worldmap <- function(world, crs, xlim = NULL, ylim = NULL, expand = 0.5) {
  # geographic coordinates don't have this problem, and the map is already
  # split at the 180th meridian
  if (
    is.null(xlim) || is.null(ylim) || isTRUE(sf::st_is_longlat(sf::st_crs(crs)))
  ) {
    return(world)
  }

  # planar clipping in lat/lon (restore the user's s2 setting afterwards)
  s2_was_on <- sf::sf_use_s2()
  suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_was_on)), add = TRUE)

  tryCatch(
    {
      dx <- diff(xlim) * expand
      dy <- diff(ylim) * expand
      region <-
        sf::st_bbox(
          c(
            xmin = xlim[[1]] - dx,
            xmax = xlim[[2]] + dx,
            ymin = ylim[[1]] - dy,
            ymax = ylim[[2]] + dy
          ),
          crs = sf::st_crs(crs)
        ) |>
        sf::st_as_sfc() |>
        # add vertices so the region keeps its shape in lat/lon
        sf::st_segmentize(dfMaxLength = max(diff(xlim), diff(ylim)) / 50) |>
        sf::st_transform(crs = 4326)

      # unwrap the region's longitudes so it is one continuous polygon, even if
      # it crosses the 180th meridian (e.g., 170 to 190 rather than 170, -170)
      coords <- sf::st_coordinates(region)
      lon_step <- ((diff(coords[, "X"]) + 180) %% 360) - 180
      lon <- coords[1, "X"] + c(0, cumsum(lon_step))
      # close the ring exactly; if it doesn't nearly close, the region encloses
      # a pole and can't be cropped this way (falls back to the whole map)
      stopifnot(abs(lon[length(lon)] - lon[1]) < 1e-6)
      lon[length(lon)] <- lon[1]
      crosses_180 <- min(lon) < -180 || max(lon) > 180
      if (crosses_180) {
        # put the region in 0-360 longitudes, to match a shifted world map
        lon <- lon - 360 * floor(min(lon) / 360)
      }
      region <- sf::st_sfc(
        sf::st_polygon(list(cbind(lon, coords[, "Y"]))),
        crs = 4326
      )

      # NB: don't overwrite `world`, so the fallback returns the original
      # NB: repair *after* shifting, as shifting can itself make polygons
      # invalid (e.g., Antarctica, which spans all longitudes)
      clipped <- world
      if (crosses_180) {
        clipped <- sf::st_shift_longitude(clipped)
      }
      clipped <- sf::st_make_valid(clipped)

      clipped |>
        sf::st_intersection(region) |>
        suppressWarnings() |>
        suppressMessages()
    },
    error = function(e) world
  )
}
