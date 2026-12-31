# trajLevel tests using small made-up trajectories, so no download is needed
skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")

traj <- make_traj()

quiet_level <- function(...) trajLevel(..., map = FALSE, plot = FALSE)

test_that("lon and lat choose the coordinate columns", {
  renamed <- dplyr::rename(traj, x = lon, y = lat)
  # preferred over existing lon/lat columns
  decoy <- dplyr::mutate(renamed, lon = 100, lat = 0)

  for (statistic in c("frequency", "cwt", "sqtba")) {
    level <- \(...) {
      quiet_level(..., pollutant = "nox", statistic = statistic)$data
    }
    expected <- level(traj)
    expect_equal(level(renamed, lon = "x", lat = "y"), expected)
    expect_equal(level(decoy, lon = "x", lat = "y"), expected)
  }
})

test_that("missing coordinate columns give a clear error", {
  expect_error(quiet_level(traj, lon = "nope"), "nope")
})

test_that("distant receptors aren't mistaken for crossing the 180th meridian", {
  west <- dplyr::mutate(traj, lon = lon - 100, receptor = 1)
  east <- dplyr::mutate(traj, lon = lon + 120, receptor = 2)
  lon_range <- \(x) range(quiet_level(x)$data$xgrid)
  expected <- c(-104, 120)

  both <- dplyr::bind_rows(west, east)
  expect_equal(lon_range(both), expected)
  # including if the receptors aren't numbered
  expect_equal(lon_range(dplyr::mutate(both, receptor = 1)), expected)
  expect_equal(lon_range(dplyr::select(both, -receptor)), expected)

  # real crossings are still found, with or without other receptors
  crossing <- dplyr::mutate(
    traj,
    lon = ((lon - 178 + 180) %% 360) - 180,
    receptor = 3
  )
  expect_equal(lon_range(crossing), c(178, 182))
  expect_equal(lon_range(dplyr::bind_rows(both, crossing)), c(116, 260))
})
