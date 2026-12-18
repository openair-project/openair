# TheilSen tests — plot = FALSE throughout
# Bootstrap simulations make this moderately slow; skip on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# Three years gives enough monthly data for stable Theil-Sen estimates
dat <- selectByDate(mydata, year = 2001:2003)

# Shared result — default settings
ts_res <- TheilSen(dat, pollutant = "nox", plot = FALSE, progress = FALSE)

# =============================================================================
# Return value structure
# =============================================================================

test_that("TheilSen returns an openair object with expected components", {
  expect_s3_class(ts_res, "openair")
  expect_named(ts_res, c("plot", "data", "call"))
  expect_s3_class(ts_res$plot, "ggplot")
})

test_that("$data is a list with main.data and res2 elements", {
  expect_type(ts_res$data, "list")
  expect_true(all(c("main.data", "res2") %in% names(ts_res$data)))
})

test_that("main.data has date, conc, slope, lower, upper columns", {
  expect_true(all(
    c("date", "conc", "slope", "lower", "upper") %in%
      names(ts_res$data$main.data)
  ))
})

test_that("res2 has slope, lower, upper, p.stars columns", {
  expect_true(all(
    c("slope", "lower", "upper", "p.stars") %in%
      names(ts_res$data$res2)
  ))
})

# =============================================================================
# Statistical values
# =============================================================================

test_that("res2 has exactly one row for type = 'default'", {
  expect_equal(nrow(ts_res$data$res2), 1L)
})

test_that("lower <= slope <= upper (confidence interval wraps the estimate)", {
  r <- ts_res$data$res2
  expect_lte(r$lower, r$slope)
  expect_lte(r$slope, r$upper)
})

test_that("p.stars is one of the expected significance codes", {
  valid <- c("***", "**", "*", "+", "")
  expect_true(all(ts_res$data$res2$p.stars %in% valid))
})

test_that("main.data has one row per monthly average", {
  monthly <- timeAverage(dat, avg.time = "month", progress = FALSE)
  expect_equal(nrow(ts_res$data$main.data), nrow(monthly))
})

# =============================================================================
# avg.time
# =============================================================================

test_that("avg.time = 'year' produces fewer rows in main.data than 'month'", {
  # NB: three years are too few for a trend
  expect_warning(
    ts_yr <- TheilSen(
      dat,
      pollutant = "nox",
      avg.time = "year",
      plot = FALSE,
      progress = FALSE
    ),
    "Too few data"
  )
  expect_lt(nrow(ts_yr$data$main.data), nrow(ts_res$data$main.data))
})

# =============================================================================
# slope.percent
# =============================================================================

test_that("slope.percent = TRUE adds slope.percent to res2", {
  ts_pct <- TheilSen(
    dat,
    pollutant = "nox",
    slope.percent = TRUE,
    plot = FALSE,
    progress = FALSE
  )
  expect_true("slope.percent" %in% names(ts_pct$data$res2))
})

# =============================================================================
# type conditioning
# =============================================================================

test_that("type = 'season' produces four rows in res2", {
  ts_s <- TheilSen(
    dat,
    pollutant = "nox",
    type = "season",
    plot = FALSE,
    progress = FALSE
  )
  expect_equal(nrow(ts_s$data$res2), 4L)
  expect_true("season" %in% names(ts_s$data$res2))
})

# =============================================================================
# Input validation
# =============================================================================

test_that("invalid avg.time raises an error", {
  expect_error(
    TheilSen(
      dat,
      pollutant = "nox",
      avg.time = "week",
      plot = FALSE,
      progress = FALSE
    ),
    regexp = "avg.time"
  )
})

# =============================================================================
# deseason
# =============================================================================

test_that("deseason = TRUE warns for non-monthly avg.time", {
  expect_warning(
    TheilSen(
      dat,
      pollutant = "nox",
      deseason = TRUE,
      avg.time = "season",
      plot = FALSE,
      progress = FALSE
    ),
    "monthly data"
  )
})

test_that("deseason = TRUE warns when there are too few data to deseason", {
  expect_warning(
    TheilSen(
      selectByDate(dat, year = 2003),
      pollutant = "nox",
      deseason = TRUE,
      plot = FALSE,
      progress = FALSE
    ),
    "2 years"
  )
})

test_that("imputed points follow `size`", {
  dat_gap <- dat
  dat_gap$nox[
    dat_gap$date >= as.POSIXct("2002-03-01", tz = "GMT") &
      dat_gap$date < as.POSIXct("2002-04-01", tz = "GMT")
  ] <- NA
  ts_gap <- suppressMessages(TheilSen(
    dat_gap,
    pollutant = "nox",
    deseason = TRUE,
    size = 6,
    plot = FALSE,
    progress = FALSE
  ))
  point_layers <- purrr::keep(
    ts_gap$plot$layers,
    \(l) inherits(l$geom, "GeomPoint")
  )
  sizes <- purrr::map_dbl(point_layers, \(l) l$aes_params$size)
  expect_length(sizes, 2L)
  # the regular points and the imputed points share the size
  expect_equal(unique(sizes), 6)
})

test_that("gaps in the data don't give 'removed rows' warnings when drawn", {
  dat_gap <- dplyr::filter(
    mydata,
    lubridate::year(date) %in% 2001:2004,
    lubridate::year(date) != 2002
  )
  ts_gap <- TheilSen(dat_gap, pollutant = "no2", plot = FALSE, progress = FALSE)
  expect_equal(nrow(ts_gap$data$res2), 1L)
  expect_no_warning(ggplot2::ggplotGrob(ts_gap$plot))
})

# =============================================================================
# Behaviour shared with smoothTrend()
# =============================================================================

test_that("`silent` is deprecated in favour of `progress`", {
  lifecycle::expect_deprecated(
    ts_silent <- TheilSen(dat, pollutant = "nox", silent = TRUE, plot = FALSE),
    "`silent` argument of `TheilSen\\(\\)`"
  )
  expect_s3_class(ts_silent, "openair")
})

test_that("supplying percentile sets statistic", {
  expect_message(
    TheilSen(
      dat,
      pollutant = "nox",
      percentile = 95,
      plot = FALSE,
      progress = FALSE
    ),
    "percentile"
  )
})

test_that("too few data give an error rather than NULL", {
  expect_error(
    TheilSen(
      selectByDate(dat, year = 2001, month = 1),
      pollutant = "nox",
      plot = FALSE,
      progress = FALSE
    ),
    "too few data"
  )
})

test_that("panels with too few data for a trend give a warning", {
  expect_warning(
    TheilSen(
      selectByDate(dat, year = 2001, month = 1:4),
      pollutant = "nox",
      plot = FALSE,
      progress = FALSE
    ),
    "Too few data"
  )
})

test_that("there is no x-axis label by default", {
  expect_null(ts_res$plot$labels$x)
})

test_that("the series are returned in `variable`, as in smoothTrend()", {
  expect_equal(unique(as.character(ts_res$data$main.data$variable)), "nox")
  expect_equal(unique(as.character(ts_res$data$res2$variable)), "nox")
})

test_that("the deseason warning isn't wrapped by dplyr", {
  w <- character()
  withCallingHandlers(
    TheilSen(
      selectByDate(dat, year = 2001:2002),
      pollutant = "o3",
      deseason = TRUE,
      plot = FALSE,
      progress = FALSE
    ),
    warning = \(cnd) {
      w <<- c(w, conditionMessage(cnd))
      invokeRestart("muffleWarning")
    }
  )
  expect_true(any(grepl("not been deseasonalised", w)))
  expect_false(any(grepl("mutate", w)))
})

test_that("TheilSen() doesn't reset the user's random seed, but is reproducible", {
  set.seed(42)
  expected <- runif(1)
  set.seed(42)
  res <- TheilSen(dat, pollutant = "nox", plot = FALSE, progress = FALSE)
  expect_identical(runif(1), expected)
  expect_identical(res$data$res2, ts_res$data$res2)
})
