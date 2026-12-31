# trajPlot tests using small made-up trajectories, so no download is needed
skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")

traj <- make_traj()

# layers of a trajPlot() with a given geometry, identified by their data
get_layer_sf <- function(x, geometry) {
  x$plot$layers |>
    purrr::map("data") |>
    purrr::keep(\(d) {
      inherits(d, "sf") &&
        "hour.inc" %in% names(d) &&
        all(sf::st_geometry_type(d) == geometry)
    }) |>
    purrr::pluck(1)
}

quiet_plot <- function(...) trajPlot(..., map = FALSE, plot = FALSE)

test_that("there is one line per trajectory, in a single layer", {
  p <- quiet_plot(traj, pollutant = "nox")
  lines <- get_layer_sf(p, "LINESTRING")
  expect_equal(nrow(lines), 4)
  expect_equal(lengths(sf::st_geometry(lines)) / 2, rep(13, 4))
  # lines, points and origin
  expect_length(p$plot$layers, 3)
})

test_that("plot.type = 'p' draws points without lines", {
  p <- quiet_plot(traj, plot.type = "p", npoints = 6)
  expect_null(get_layer_sf(p, "LINESTRING"))
  expect_equal(nrow(get_layer_sf(p, "POINT")), 4 * 3)
})

test_that("npoints = NULL draws lines without points", {
  p <- quiet_plot(traj, npoints = NULL)
  expect_null(get_layer_sf(p, "POINT"))
  expect_equal(nrow(get_layer_sf(p, "LINESTRING")), 4)
})

test_that("a pollutant varying along trajectories gives connected segments", {
  p <- quiet_plot(traj, pollutant = "height")
  lines <- get_layer_sf(p, "LINESTRING")
  expect_equal(nrow(lines), 4 * 12)
  expect_true(all(lengths(sf::st_geometry(lines)) / 2 == 2))
  # the pieces add up to the whole trajectories, so none are missing or spurious
  whole <- get_layer_sf(quiet_plot(traj), "LINESTRING")
  planar_length <- \(x) sum(sf::st_length(sf::st_set_crs(x, NA)))
  expect_equal(planar_length(lines), planar_length(whole))
})

test_that("a binned group varying along trajectories splits lines by bin", {
  p <- quiet_plot(traj, group = "height", n.levels = 2)
  expect_equal(nlevels(p$data$height), 2)
  expect_equal(nrow(get_layer_sf(p, "LINESTRING")), 4 * 2)
})

test_that("sites covering different dates are all kept", {
  both <- dplyr::bind_rows(
    traj,
    make_traj(n_dates = 1, lat = 55, site = "B")
  )
  n_traj <- \(p) {
    dplyr::distinct(p$data, date, site) |> dplyr::count(site) |> dplyr::pull(n)
  }
  expect_equal(n_traj(quiet_plot(both, type = "site")), c(4, 1))
  expect_equal(n_traj(quiet_plot(both, group = "site")), c(4, 1))

  # also when coloured by something varying along the trajectory
  p <- quiet_plot(both, type = "site", pollutant = "height")
  expect_equal(n_traj(p), c(4, 1))
  expect_equal(nrow(get_layer_sf(p, "LINESTRING")), 5 * 12)
})

test_that("partial trajectories are dropped", {
  partial <- dplyr::filter(traj, day != 2 | hour.inc > -6)
  expect_setequal(quiet_plot(partial)$data$date, unique(traj$date)[c(1, 3, 4)])
})

test_that("trajectories which can't be told apart give an error", {
  both <- dplyr::bind_rows(traj, make_traj(lat = 55, site = "B"))
  expect_error(quiet_plot(both), "Duplicate")
  expect_error(quiet_plot(both, pollutant = "height"), "Duplicate")
})

test_that("lon and lat choose the coordinate columns", {
  renamed <- dplyr::rename(traj, x = lon, y = lat)
  p <- quiet_plot(renamed, lon = "x", lat = "y")
  expect_equal(p$data$lon, quiet_plot(traj)$data$lon)

  # preferred over existing lon/lat columns
  shifted <- dplyr::mutate(traj, x = lon + 20)
  p <- quiet_plot(shifted, lon = "x")
  expect_equal(p$data$lon, quiet_plot(traj)$data$lon + 20)

  expect_error(quiet_plot(traj, lon = "nope"), "nope")
})

test_that("cutData() options in ... apply to group", {
  p <- quiet_plot(traj, group = "season", hemisphere = "southern")
  expect_match(levels(p$data$season), "winter")
})

test_that("a character pollutant gives a clear error", {
  expect_error(quiet_plot(traj, pollutant = "site"), "must be numeric")
})

test_that("receptor distinguishes trajectories with the same date", {
  # five receptors, so more than the default number of quantiles
  receptors <- purrr::map(1:5, \(i) {
    dplyr::mutate(make_traj(lat = 40 + 5 * i), receptor = i)
  }) |>
    dplyr::bind_rows()
  n_lines <- \(...) nrow(get_layer_sf(quiet_plot(...), "LINESTRING"))

  expect_equal(n_lines(receptors), 5 * 4)
  expect_equal(n_lines(receptors, pollutant = "nox"), 5 * 4)
  expect_equal(n_lines(receptors, pollutant = "height"), 5 * 4 * 12)
  # binning `receptor` puts two in the same panel, but keeps them separate
  expect_equal(n_lines(receptors, type = "receptor"), 5 * 4)
  expect_false(".receptor" %in% names(quiet_plot(receptors)$data))

  # missing receptors are ignored
  expect_equal(n_lines(dplyr::mutate(traj, receptor = NA)), 4)

  # type/group are still needed if the receptor is the same
  same <- dplyr::mutate(receptors, site = paste("site", receptor), receptor = 1)
  expect_error(quiet_plot(same), "Duplicates")
  expect_equal(n_lines(same, group = "site"), 5 * 4)
})
