# trajPlot tests using small made-up trajectories, so no download is needed
skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")

traj <- make_traj()

quiet_plot <- function(...) trajPlot(..., map = FALSE, plot = FALSE)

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
