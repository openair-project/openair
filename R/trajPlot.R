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
#' a low value e.g. 0.1 can help. If `pollutant` varies along each trajectory
#' (e.g., `"height"`), so does the colour of the line.
#'
#' The user can also show points instead of lines by `plot.type = "p"`.
#'
#' Note that [trajPlot()] will plot only the full length trajectories. This
#' should be remembered when selecting only part of a year to plot.
#'
#' Individual trajectories are identified by their `date` and, if present,
#' `receptor` columns. If `mydata` contains trajectories from several origins
#' which share both, use `type` or `group` to tell them apart (e.g., `type =
#' "site"`).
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
#'   the OSGB36/British National Grid.
#'
#' @param map Should a base map be drawn? If `TRUE` the world base map provided
#'   by [rnaturalearth::ne_countries()] will be used.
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
#'   Examples include `map.cols = "grey40"` and `map.cols =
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
  check_string(pollutant, null = TRUE)
  check_string(lon)
  check_string(lat)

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
  vars <- c("date", "date2", "lat", "lon", "hour.inc", ".receptor", pollutant)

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

  # use the chosen coordinate columns
  mydata <- set_traj_coords(mydata, lon, lat)

  # several receptors can have trajectories for the same date
  mydata <- add_receptor_id(mydata)

  # text can't be shown on a continuous scale (dates and factors are fine)
  if (group_is_pollutant && is.character(mydata[[pollutant]])) {
    mydata <- check_data_numeric(mydata, pollutant)
  }

  # check data and prepare for plotting
  check_type(type, max = 2)
  mydata <- check_prep(
    mydata,
    vars,
    type,
    require_data = TRUE
  )
  mydata <- cutData(mydata, type = type, ...)

  # prepare group, unless `pollutant` is being used; numeric groups are binned
  # by cutData() so are treated as ordered in the key
  group_is_binned <- !group_is_pollutant &&
    !is.null(group) &&
    is.numeric(mydata[[group]])
  if (!group_is_pollutant) {
    mydata <- cutData(mydata, type = group, is.axis = TRUE, ...)
  }

  # if no group at all, need a dummy group
  if (is.null(group)) {
    mydata$theGroup <- factor("(all)")
    group <- "theGroup"
  }

  # remove any rows with missing lat/lon
  mydata <- dplyr::filter(mydata, !is.na(.data$lat), !is.na(.data$lon))

  # find the columns that identify each trajectory
  traj_id <- find_traj_id(
    mydata,
    cols = c(type, group),
    base_id = c("date", ".receptor")
  )
  if (is.null(traj_id)) {
    cli::cli_abort(
      c(
        "x" = "Duplicates in {.field date} detected. Does {.arg mydata} contain multiple trajectories from different origins?",
        "i" = "Try setting {.arg type} or {.arg group}, or adding a {.field receptor} column, to tell them apart."
      )
    )
  }

  # make trajectories crossing the 180th meridian continuous
  unwrapped <- unwrap_traj_lon(mydata, by = traj_id)
  mydata <- unwrapped$data

  # select only full length trajectories: find the most frequent length, so that
  # partial trajectories are not plotted
  mydata <- mydata |>
    dplyr::arrange(.data$date, .data$hour.inc) |>
    dplyr::mutate(len = dplyr::n(), .by = dplyr::all_of(traj_id))
  n <- as.numeric(names(which.max(table(mydata$len))))
  mydata <- dplyr::filter(mydata, .data$len == n)

  # extra.args
  extra.args <- capture_dots(...)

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
  sf_points <- sf::st_as_sf(mydata, coords = c("lon", "lat"), crs = 4326) |>
    sf::st_transform(crs = crs)

  # get origin
  sf_origins <- dplyr::filter(sf_points, .data$hour.inc == 0) |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c("geometry", type, group))))

  # get bbox - axis limits
  bbox <- sf::st_bbox(sf_points)
  extra.args$xlim <- extra.args$xlim %||% unname(bbox[c(1, 3)])
  extra.args$ylim <- extra.args$ylim %||% unname(bbox[c(2, 4)])

  # create lines from points, split where type or group vary along a trajectory
  sf_lines <- make_traj_lines(sf_points, id = traj_id, cols = c(type, group))

  # get points every npoints hours; filtering by NA gives no points
  npoints <- na_to_null(npoints) %||% NA
  sf_points <- dplyr::filter(
    sf_points,
    .data$hour.inc %% npoints == 0
  )

  # to allow for basemaps to be multicoloured, we need to work out the number of
  # panels in the plot
  # (one panel if there is no `type`)
  n_types <- prod(purrr::map_int(type, \(i) nlevels(mydata[[i]])))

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

  # add lines/points - needs to be done before setting coordinates
  if (extra.args$plot.type != "p" && nrow(sf_lines) > 0) {
    thePlot <- thePlot +
      ggplot2::geom_sf(
        data = sf_lines,
        ggplot2::aes(color = .data[[group]]),
        linetype = extra.args$linetype,
        linewidth = extra.args$linewidth / 1.5,
        alpha = extra.args$alpha
      )
  }
  if (nrow(sf_points) > 0) {
    thePlot <- thePlot +
      ggplot2::geom_sf(
        data = sf_points,
        ggplot2::aes(color = .data[[group]]),
        size = extra.args$size,
        alpha = extra.args$alpha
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
        labels = label_openair(auto.text)
      ) +
      ggplot2::guides(
        colour = guide_openair(
          key.position,
          reverse = group_is_binned,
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
    data = dplyr::tibble(dplyr::select(mydata, -".receptor")),
    draw = plot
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

# Copy the coordinate columns chosen by the user to `lon` and `lat`, which are
# used from then on
set_traj_coords <- function(mydata, lon, lat, call = rlang::caller_env()) {
  mydata <- check_data_numeric(mydata, c(lon, lat), call = call)
  coords <- list(lon = mydata[[lon]], lat = mydata[[lat]])
  mydata$lon <- coords$lon
  mydata$lat <- coords$lat
  mydata
}

# Number the receptors in a `.receptor` column, which is always present and never
# missing. This is separate from `receptor` as cutData() may bin that.
add_receptor_id <- function(mydata) {
  receptor <- mydata[["receptor"]] %||% rep(1L, nrow(mydata))
  mydata$.receptor <- match(receptor, unique(receptor))
  mydata
}

# Find the columns which identify individual trajectories: `base_id`, plus as few
# of `cols` as are needed (e.g., "site") to separate trajectories which share
# these. Columns which vary along trajectories (e.g., "height") would break them
# into pieces, so are never chosen. Returns `NULL` if trajectories can't be told
# apart.
find_traj_id <- function(mydata, cols = NULL, base_id = "date") {
  # the number of trajectories for each `base_id` is the most times any
  # `hour.inc` is repeated
  n_traj <- mydata |>
    dplyr::count(dplyr::pick(dplyr::all_of(c(base_id, "hour.inc")))) |>
    dplyr::summarise(n = max(.data$n), .by = dplyr::all_of(base_id)) |>
    dplyr::pull("n") |>
    sum()

  cols <- unique(cols)
  candidates <- purrr::map(
    seq_along(cols),
    \(m) utils::combn(cols, m, simplify = FALSE)
  ) |>
    purrr::list_flatten()
  candidates <- c(list(NULL), candidates)

  for (candidate in candidates) {
    id <- c(base_id, candidate)
    n_ids <- nrow(dplyr::distinct(mydata, dplyr::pick(dplyr::all_of(id))))
    n_rows <- nrow(
      dplyr::distinct(mydata, dplyr::pick(dplyr::all_of(c(id, "hour.inc"))))
    )
    if (n_ids == n_traj && n_rows == nrow(mydata)) {
      return(id)
    }
  }

  NULL
}

# Join an sf object of trajectory points into lines. There is one line per
# trajectory (identified by the `id` columns), unless any of `cols` vary along
# it. These are split where `cols` change, with each piece running to the first
# point of the next so that there are no gaps.
make_traj_lines <- function(points, id, cols) {
  points <- dplyr::arrange(
    points,
    dplyr::pick(dplyr::all_of(id)),
    .data$hour.inc
  )
  values <- sf::st_drop_geometry(points)
  run_id <- function(vars) {
    do.call(dplyr::consecutive_id, unname(as.list(values[vars])))
  }
  traj <- run_id(id)
  piece <- run_id(unique(c(id, cols)))

  first <- which(!duplicated(piece))
  last <- which(!duplicated(piece, fromLast = TRUE))
  # NB: the last point has no next point, giving NA
  continues <- dplyr::coalesce(traj[last] == traj[last + 1L], FALSE)
  last <- last + continues

  # a line needs at least two points
  is_line <- last > first
  first <- first[is_line]
  last <- last[is_line]

  coords <- sf::st_coordinates(points)[, c("X", "Y"), drop = FALSE]
  lines <- purrr::map2(first, last, \(i, j) sf::st_linestring(coords[i:j, ]))

  sf::st_set_geometry(
    points[first, ],
    sf::st_sfc(lines, crs = sf::st_crs(points))
  )
}

# If any trajectory crosses the 180th meridian (i.e., jumps by more than 180
# degrees longitude between consecutive points), move all longitudes to 0-360
# so trajectories are continuous, e.g., 179, 181, 183 rather than 179, -179,
# -177. Otherwise they are drawn (and gridded) across the whole world. `by`
# identifies individual trajectories. Returns the data and whether it changed.
unwrap_traj_lon <- function(mydata, by = "date") {
  crosses_180 <- mydata |>
    dplyr::filter(!is.na(.data$lon)) |>
    dplyr::arrange(.data$hour.inc) |>
    dplyr::summarise(
      jump = any(abs(diff(.data$lon)) > 180),
      .by = dplyr::any_of(by)
    ) |>
    dplyr::pull("jump") |>
    any()

  if (crosses_180) {
    mydata$lon <- mydata$lon %% 360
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
