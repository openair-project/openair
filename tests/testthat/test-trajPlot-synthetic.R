# trajPlot tests using small made-up trajectories, so no download is needed
skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")

traj <- make_traj()

quiet_plot <- function(...) trajPlot(..., map = FALSE, plot = FALSE)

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
