# trajLevel tests — plot = FALSE throughout
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}
skip_if_not_installed("sf")
skip_if_not_installed("rnaturalearthdata")
skip_if_not_installed("hexbin")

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

traj$nox <- sample(randu$x, replace = TRUE, size = nrow(traj))

tl <- trajLevel(traj, map = FALSE, plot = FALSE)
tl_s <- trajLevel(traj, map = FALSE, plot = FALSE, smooth = TRUE)

tl_cwt <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "cwt",
  map = FALSE,
  plot = FALSE
)
tl_cwt_s <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "cwt",
  map = FALSE,
  plot = FALSE,
  smooth = TRUE
)

tl_pscf <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "pscf",
  map = FALSE,
  plot = FALSE
)
tl_pscf_s <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "pscf",
  map = FALSE,
  plot = FALSE,
  smooth = TRUE
)

tl_hexbin <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "hexbin",
  map = FALSE,
  plot = FALSE
)
tl_hexbin_s <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "hexbin",
  map = FALSE,
  plot = FALSE,
  smooth = TRUE
)

tl_difference <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "difference",
  map = FALSE,
  plot = FALSE
)
tl_difference_s <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "difference",
  map = FALSE,
  plot = FALSE,
  smooth = TRUE
)

tl_sqtba <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "sqtba",
  map = FALSE,
  plot = FALSE
)
tl_sqtba_s <- trajLevel(
  traj,
  pollutant = "nox",
  statistic = "sqtba",
  map = FALSE,
  plot = FALSE,
  smooth = TRUE
)


# --- Return value structure --------------------------------------------------

test_that("trajLevel returns an openair object with expected components", {
  expect_s3_class(tl, "openair")
  expect_named(tl, c("plot", "data", "call"))
  expect_s3_class(tl$plot, "ggplot")
  expect_s3_class(tl$data, "data.frame")
})

test_that("$data has xgrid, ygrid, count and statistic columns for 'frequency'", {
  expect_true(all(
    c("xgrid", "ygrid", "count", "statistic") %in% names(tl$data)
  ))
})

# --- Grid values — frequency -------------------------------------------------

test_that("frequency: count is a non-negative integer", {
  expect_true(all(tl$data$count >= 0))
  expect_true(all(tl$data$count == floor(tl$data$count)))
})

test_that("frequency: xgrid and ygrid are rounded to nearest degree (default lon.inc = 1)", {
  expect_true(all(tl$data$xgrid == round(tl$data$xgrid)))
  expect_true(all(tl$data$ygrid == round(tl$data$ygrid)))
})

# --- statistic = "pscf" ------------------------------------------------------

test_that("statistic = 'pscf' returns values in [0, 1]", {
  non_na <- tl_pscf$data$nox[!is.na(tl_pscf$data$nox)]
  expect_true(all(non_na >= 0 & non_na <= 1))
  expect_true("percentile" %in% names(tl_pscf$data))
})

# --- statistic = "cwt" -------------------------------------------------------

test_that("statistic = 'cwt' returns non-negative values", {
  non_na <- tl_cwt$data$nox[!is.na(tl_cwt$data$nox)]
  expect_true(all(non_na >= 0))
})

# --- lon.inc / lat.inc -------------------------------------------------------

test_that("finer grid produces more cells than coarser grid", {
  tl_fine <- trajLevel(traj, lon.inc = 0.5, map = FALSE, plot = FALSE)
  tl_coarse <- trajLevel(traj, lon.inc = 2.0, map = FALSE, plot = FALSE)
  expect_gt(nrow(tl_fine$data), nrow(tl_coarse$data))
})

# --- Input validation --------------------------------------------------------

test_that("invalid statistic raises an error", {
  expect_error(
    trajLevel(traj, statistic = "mean", map = FALSE, plot = FALSE),
    regexp = "statistic"
  )
})

test_that("sqtba with non-default type raises an error", {
  expect_error(
    trajLevel(
      traj,
      statistic = "sqtba",
      type = "month",
      map = FALSE,
      plot = FALSE
    ),
    regexp = "type"
  )
})

test_that("smoothed output keeps the statistic columns", {
  expect_true("statistic" %in% names(tl_cwt_s$data))
  expect_true(all(c("statistic", "percentile") %in% names(tl_pscf_s$data)))
})

test_that("pollutant can be passed as a variable", {
  p <- "nox"
  out <- trajLevel(
    traj,
    pollutant = p,
    statistic = "cwt",
    map = FALSE,
    plot = FALSE
  )
  expect_true("nox" %in% names(out$data))
})

test_that("theme gives differences a diverging palette, other statistics a sequential one", {
  fill_levels <- function(statistic) {
    out <- trajLevel(
      traj,
      pollutant = "nox",
      statistic = statistic,
      theme = "dark",
      map = FALSE,
      plot = FALSE
    )
    lv <- levels(out$data$nox)
    sc <- ggplot2::ggplot_build(out$plot)$plot$scales$get_scales("fill")
    sc$map(factor(lv, levels = lv))
  }
  # berlin (diverging) is light at both ends and dark in the middle
  diff_cols <- fill_levels("difference")
  brightness <- colSums(grDevices::col2rgb(diff_cols))
  mid <- ceiling(length(brightness) / 2)
  expect_lt(brightness[mid], brightness[1])
  expect_lt(brightness[mid], brightness[length(brightness)])

  # frequencies keep the theme's sequential palette (batlow)
  freq_cols <- fill_levels("frequency")
  expect_false(any(freq_cols %in% diff_cols))
})

# --- lon / lat ---------------------------------------------------------------

test_that("lon and lat can be any columns", {
  renamed <- dplyr::rename(traj, x = "lon", y = "lat")
  # not used in preference to the columns asked for
  decoy <- dplyr::mutate(renamed, lon = 0, lat = NA_real_)

  level <- function(data, statistic) {
    trajLevel(
      data,
      lon = "x",
      lat = "y",
      pollutant = "nox",
      statistic = statistic,
      map = FALSE,
      plot = FALSE
    )$data
  }

  expect_equal(level(renamed, "cwt"), tl_cwt$data)
  expect_equal(level(decoy, "cwt"), tl_cwt$data)
  expect_equal(level(renamed, "hexbin"), tl_hexbin$data)
  expect_equal(level(renamed, "sqtba"), tl_sqtba$data)
  expect_equal(level(decoy, "sqtba"), tl_sqtba$data)
})
