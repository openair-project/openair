# trajPlot tests — plot = FALSE throughout
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearthdata")

traj <- tryCatch(
  {
    importTraj() |>
      selectByDate(month = 1)
  },
  error = function(e) {
    NULL
  },
  warning = function(w) {
    NULL
  }
)

skip_if(is.null(traj))

traj$nox <- randu$x[seq_along(traj$pressure)]

# Shared result — no pollutant, default settings
tp <- trajPlot(traj, map = FALSE, plot = FALSE)

# =============================================================================
# Return value structure
# =============================================================================

test_that("trajPlot returns an openair object with expected components", {
  expect_s3_class(tp, "openair")
  expect_named(tp, c("plot", "data", "call"))
  expect_s3_class(tp$plot, "ggplot")
  expect_s3_class(tp$data, "tbl_df")
})

test_that("$data retains date, lat, lon and hour.inc columns", {
  expect_true(all(
    c("date", "date2", "lat", "lon", "hour.inc") %in%
      names(tp$data)
  ))
})

# =============================================================================
# Full-length trajectory filtering
# =============================================================================

test_that("only full-length trajectories are retained", {
  # All trajectories in $data should have the same length as the most common
  traj_lens <- table(abs(tp$data$len))
  modal_len <- as.integer(names(which.max(traj_lens)))
  expect_true(all(abs(tp$data$len) == modal_len))
})

test_that("no rows have NA lat or lon", {
  expect_false(anyNA(tp$data$lat))
  expect_false(anyNA(tp$data$lon))
})

# =============================================================================
# Pollutant colouring
# =============================================================================

test_that("supplying a pollutant retains it in $data", {
  tp_pol <- trajPlot(traj, pollutant = "nox", map = FALSE, plot = FALSE)
  expect_true("nox" %in% names(tp_pol$data))
  non_na <- tp_pol$data$nox[!is.na(tp_pol$data$nox)]
  expect_true(all(is.finite(non_na)))
})

# =============================================================================
# group
# =============================================================================

test_that("group adds a column derived from the grouping variable", {
  traj_grp <- traj
  traj_grp$month <- lubridate::month(traj_grp$date)
  tp_grp <- trajPlot(traj_grp, group = "month", map = FALSE, plot = FALSE)
  expect_true("month" %in% names(tp_grp$data))
})

# =============================================================================
# type conditioning
# =============================================================================

test_that("type = 'season' adds a season column to $data", {
  # Give enough data to populate multiple months
  tp_type <- trajPlot(traj, type = "season", map = FALSE, plot = FALSE)
  expect_true("season" %in% names(tp_type$data))
})

# =============================================================================
# Duplicate detection
# =============================================================================

test_that("duplicate trajectories raise an informative error", {
  traj_dup <- dplyr::bind_rows(traj, traj) # exact duplicates
  expect_error(
    trajPlot(traj_dup, map = FALSE, plot = FALSE),
    regexp = "Duplicates"
  )
})

# =============================================================================
# lon / lat
# =============================================================================

test_that("lon and lat can be any columns", {
  renamed <- dplyr::rename(traj, x = "lon", y = "lat")
  out <- trajPlot(renamed, lon = "x", lat = "y", map = FALSE, plot = FALSE)
  expect_equal(out$data$x, tp$data$lon)
  expect_equal(out$data$y, tp$data$lat)

  # "lon" and "lat" columns are not used in preference to those asked for
  renamed$lon <- 0
  renamed$lat <- NA_real_
  out <- trajPlot(renamed, lon = "x", lat = "y", map = FALSE, plot = FALSE)
  expect_equal(out$data$x, tp$data$lon)
  expect_equal(out$plot$coordinates$limits, tp$plot$coordinates$limits)
})

# =============================================================================
# Variables that change along a trajectory
# =============================================================================

# the data of the line layers
line_data <- function(x) {
  lines <- purrr::keep(x$plot$layers, \(l) {
    inherits(l$data, "sf") &&
      nrow(l$data) > 0 &&
      all(sf::st_is(l$data, "LINESTRING"))
  })
  purrr::map(lines, "data") |> dplyr::bind_rows()
}

test_that("lines join consecutive points if the pollutant changes along them", {
  out <- trajPlot(traj, pollutant = "height", map = FALSE, plot = FALSE)
  lines <- line_data(out)

  # one segment between each pair of points
  n_traj <- dplyr::n_distinct(out$data$date)
  expect_equal(nrow(lines), nrow(out$data) - n_traj)

  # with the height and location of the earlier point
  first <- out$data[out$data$date == min(out$data$date), ]
  segs <- lines[lines$date == min(out$data$date), ]
  xy <- sf::st_coordinates(segs)
  expect_equal(segs$height, utils::head(first$height, -1))
  expect_equal(unname(xy[c(TRUE, FALSE), "X"]), utils::head(first$lon, -1))
  expect_equal(unname(xy[c(FALSE, TRUE), "X"]), utils::tail(first$lon, -1))
})

test_that("trajectories are a single line if the pollutant is constant", {
  constant <- dplyr::mutate(traj, nox = as.numeric(date) %% 7)
  out <- trajPlot(constant, pollutant = "nox", map = FALSE, plot = FALSE)
  expect_equal(nrow(line_data(out)), dplyr::n_distinct(out$data$date))
})

test_that("several origins are an error if the pollutant changes along them", {
  two <- dplyr::bind_rows(
    a = traj,
    b = dplyr::mutate(traj, lat = lat + 1, height = height + 0.123),
    .id = "site"
  )
  expect_error(
    trajPlot(two, pollutant = "height", map = FALSE, plot = FALSE),
    regexp = "Duplicates"
  )

  # `type` tells them apart; `group` does too, with a line each
  out <- trajPlot(
    two,
    pollutant = "height",
    type = "site",
    map = FALSE,
    plot = FALSE
  )
  n_traj <- nrow(dplyr::distinct(out$data, date, site))
  expect_equal(nrow(line_data(out)), nrow(out$data) - n_traj)
  out <- trajPlot(two, group = "site", map = FALSE, plot = FALSE)
  expect_equal(nrow(line_data(out)), n_traj)
})

test_that("plot.type = \"p\" shows points without lines", {
  out <- trajPlot(
    traj,
    plot.type = "p",
    origin = FALSE,
    map = FALSE,
    plot = FALSE
  )
  expect_length(out$plot$layers, 1)
  points <- out$plot$layers[[1]]$data
  expect_true(all(sf::st_is(points, "POINT")))
  expect_equal(nrow(points), sum(out$data$hour.inc %% 12 == 0))
})

# =============================================================================
# breaks
# =============================================================================

test_that("breaks bin a pollutant that changes along trajectories", {
  brks <- c(0, 100, 1000, 20000)
  labs <- c("low", "mid", "high")
  out <- trajPlot(
    traj,
    pollutant = "height",
    breaks = breakOpts(brks, labels = labs),
    map = FALSE,
    plot = FALSE
  )
  raw <- trajPlot(traj, pollutant = "height", map = FALSE, plot = FALSE)
  bin <- \(x) cut(x, brks, labels = labs, include.lowest = TRUE)

  expect_equal(out$data$height, bin(raw$data$height))
  expect_equal(line_data(out)$height, bin(line_data(raw)$height))

  scale <- ggplot2::ggplot_build(out$plot)$plot$scales$get_scales("colour")
  expect_equal(unname(scale$get_breaks()), labs, ignore_attr = TRUE)
})

test_that("breaks don't join trajectories with the same date", {
  two <- dplyr::bind_rows(
    dplyr::mutate(traj, nox = 1),
    dplyr::mutate(traj, nox = 2, lat = lat + 1)
  )
  out <- trajPlot(
    two,
    pollutant = "nox",
    breaks = c(0, 5, 10),
    map = FALSE,
    plot = FALSE
  )
  expect_equal(nrow(line_data(out)), 2 * dplyr::n_distinct(out$data$date))
  expect_equal(levels(out$data$nox), c("0 to 5", "5 to 10"))
})

test_that("breaks are ignored when colouring by group", {
  args <- list(traj, group = "height", map = FALSE, plot = FALSE)
  expect_equal(
    do.call(trajPlot, c(args, list(breaks = 3)))$data,
    do.call(trajPlot, args)$data
  )
})
