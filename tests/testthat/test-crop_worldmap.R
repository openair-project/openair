# crop_worldmap() - stops distant countries being smeared across projected maps
skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearth")
skip_if_not_installed("rnaturalearthdata")

world <- rnaturalearth::ne_countries(scale = "small")

# plot limits (in NZTM metres) for a map around New Zealand
nztm_xlim <- c(1e6, 2.5e6)
nztm_ylim <- c(4.5e6, 6.5e6)

test_that("geographic CRSs and missing limits return the map unchanged", {
  expect_identical(crop_worldmap(world, 4326, c(160, 180), c(-50, -30)), world)
  expect_identical(crop_worldmap(world, 2193), world)
})

test_that("projected maps are cropped to near the plot area", {
  cropped <- crop_worldmap(world, 2193, nztm_xlim, nztm_ylim)
  expect_lt(nrow(cropped), nrow(world))
  expect_true("New Zealand" %in% cropped$name)

  # uncropped, far-away countries are smeared across the projection; cropped,
  # the projected map stays close to the plot area
  bbox <- sf::st_bbox(sf::st_transform(cropped, 2193))
  expect_lt(bbox[["xmax"]] - bbox[["xmin"]], 3 * diff(nztm_xlim))

  bbox_all <- sf::st_bbox(sf::st_transform(world, 2193))
  expect_gt(bbox_all[["xmax"]] - bbox_all[["xmin"]], 10 * diff(nztm_xlim))
})

test_that("cropping works when the plot area crosses the 180th meridian", {
  # PDC Mercator (centred on 150E), from Australia to east of the dateline
  cropped <- crop_worldmap(world, 3832, c(-3e6, 5e6), c(-6.5e6, -2.5e6))
  expect_true(all(c("Australia", "New Zealand") %in% cropped$name))
  expect_false("United Kingdom" %in% cropped$name)
})

test_that("failure to crop falls back to the whole map", {
  expect_identical(crop_worldmap(world, 2193, c(NA, 1), c(NA, 1)), world)
})

# unwrap_traj_lon() - trajectories crossing the 180th meridian -----------------

# two back trajectories arriving at Auckland, one crossing the 180th meridian
nz_traj <- function() {
  hrs <- 0:-96
  make <- function(date, dlon) {
    lon <- 174.76 + dlon * -hrs
    data.frame(
      date = as.POSIXct(date, tz = "GMT"),
      date2 = as.POSIXct(date, tz = "GMT") + hrs * 3600,
      receptor = 1,
      hour.inc = hrs,
      lat = -36.85 - 0.05 * -hrs,
      lon = ((lon + 180) %% 360) - 180,
      height = 500,
      pressure = 950
    )
  }
  rbind(make("2020-01-01", -0.3), make("2020-01-02", 0.3))
}

test_that("trajectories crossing 180 are moved to 0-360 longitudes", {
  traj <- nz_traj()
  expect_true(any(traj$lon < 0))

  out <- unwrap_traj_lon(traj)
  expect_true(out$shifted)
  expect_true(all(out$data$lon >= 0 & out$data$lon < 360))
  # each trajectory is now continuous
  jumps <- dplyr::summarise(
    out$data,
    jump = max(abs(diff(.data$lon))),
    .by = "date"
  )
  expect_true(all(jumps$jump < 1))
})

test_that("trajectories not crossing 180 are left alone", {
  traj <- nz_traj()
  traj <- traj[traj$lon > 0, ]
  out <- unwrap_traj_lon(traj)
  expect_false(out$shifted)
  expect_identical(out$data, traj)
})

test_that("trajPlot() in lat/lon doesn't span the globe when crossing 180", {
  p <- trajPlot(nz_traj(), plot = FALSE)$plot
  xlim <- p$coordinates$limits$x
  expect_lt(diff(xlim), 90)
  expect_no_error(ggplot2::ggplotGrob(p))
})
