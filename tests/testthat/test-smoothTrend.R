# smoothTrend tests — plot = FALSE throughout
# GAM fitting is involved; skip on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# Three years gives enough monthly data for a stable GAM trend
dat <- selectByDate(mydata, year = 2001:2003)

# Shared result
st <- smoothTrend(dat, pollutant = "nox", plot = FALSE, progress = FALSE)

# =============================================================================
# Return value structure
# =============================================================================

test_that("smoothTrend returns an openair object with expected components", {
  expect_s3_class(st, "openair")
  expect_named(st, c("plot", "data", "call"))
  expect_s3_class(st$plot, "ggplot")
})

test_that("$data is a list with 'data' and 'fit' elements", {
  expect_type(st$data, "list")
  expect_true(all(c("data", "fit") %in% names(st$data)))
})

test_that("$data$data has date, conc and variable columns", {
  expect_true(all(c("date", "conc", "variable") %in% names(st$data$data)))
})

test_that("$data$fit has date, pred, lower and upper columns", {
  expect_true(all(c("date", "pred", "lower", "upper") %in% names(st$data$fit)))
})

# =============================================================================
# Data values
# =============================================================================

test_that("fit$date is POSIXct", {
  expect_s3_class(st$data$fit$date, "POSIXct")
})

test_that("fit: lower <= pred <= upper", {
  fit <- st$data$fit
  ok <- !is.na(fit$pred) & !is.na(fit$lower) & !is.na(fit$upper)
  expect_true(all(fit$lower[ok] <= fit$pred[ok]))
  expect_true(all(fit$pred[ok] <= fit$upper[ok]))
})

test_that("fit has 100 rows by default (n = 100 prediction points)", {
  expect_equal(nrow(st$data$fit), 100L)
})

test_that("data$data rows equal number of non-NA monthly means", {
  monthly <- timeAverage(dat, avg.time = "month", progress = FALSE)
  n_months <- sum(!is.na(monthly$nox))
  expect_equal(nrow(st$data$data), n_months)
})

# =============================================================================
# Multiple pollutants
# =============================================================================

test_that("multiple pollutants produce one variable level per pollutant", {
  st_multi <- smoothTrend(
    dat,
    pollutant = c("nox", "no2"),
    plot = FALSE,
    progress = FALSE
  )
  expect_setequal(levels(st_multi$data$data$variable), c("nox", "no2"))
})

# =============================================================================
# statistic and percentile
# =============================================================================

test_that("statistic = 'percentile' with percentile = 95 runs without error", {
  expect_no_error(
    smoothTrend(
      dat,
      pollutant = "o3",
      statistic = "percentile",
      percentile = 95,
      plot = FALSE,
      progress = FALSE
    )
  )
})

test_that("multiple percentiles produce one variable level per percentile", {
  st_pct <- smoothTrend(
    dat,
    pollutant = "o3",
    percentile = c(5, 50, 95),
    statistic = "percentile",
    plot = FALSE,
    progress = FALSE
  )
  expect_equal(nlevels(st_pct$data$data$variable), 3L)
})

# =============================================================================
# type conditioning
# =============================================================================

test_that("type = 'season' produces four variable groups in $data$data", {
  # NB: 9 months per season is too few for a GAM, so a loess fallback warning
  # is expected (tested below)
  st_s <- suppressWarnings(smoothTrend(
    dat,
    pollutant = "nox",
    type = "season",
    plot = FALSE,
    progress = FALSE
  ))
  expect_true("season" %in% names(st_s$data$data))
  expect_equal(dplyr::n_distinct(st_s$data$data$season), 4L)
})

# =============================================================================
# deseason
# =============================================================================

test_that("deseason = TRUE produces a different trend from deseason = FALSE", {
  st_ds <- smoothTrend(
    dat,
    pollutant = "nox",
    deseason = TRUE,
    plot = FALSE,
    progress = FALSE
  )
  st_raw <- st # deseason = FALSE by default

  # deseasoned concentrations differ from raw monthly means
  expect_false(isTRUE(all.equal(st_ds$data$data$conc, st_raw$data$data$conc)))
})

# =============================================================================
# ci = FALSE
# =============================================================================

test_that("ci = FALSE returns the same fit but the plot still builds", {
  st_noci <- smoothTrend(
    dat,
    pollutant = "nox",
    ci = FALSE,
    plot = FALSE,
    progress = FALSE
  )
  expect_s3_class(st_noci$plot, "ggplot")
  # Fit data should be the same; CI ribbon is suppressed in the plot, not the data
  expect_equal(st_noci$data$fit$pred, st$data$fit$pred, tolerance = 1e-6)
})

# =============================================================================
# Bug fixes
# =============================================================================

test_that("deseason = TRUE errors for non-monthly avg.time", {
  expect_error(
    smoothTrend(
      dat,
      pollutant = "nox",
      deseason = TRUE,
      avg.time = "week",
      plot = FALSE,
      progress = FALSE
    ),
    "monthly"
  )
})

test_that("deseason = TRUE warns (not errors) for avg.time = 'year'", {
  # NB: 8 years is also too few for a GAM, so expect a loess warning too
  warnings <- testthat::capture_warnings(
    smoothTrend(
      mydata,
      pollutant = "nox",
      deseason = TRUE,
      avg.time = "year",
      plot = FALSE,
      progress = FALSE
    )
  )
  expect_true(any(grepl("not been deseasonalised", warnings)))
})

test_that("deseason = TRUE warns (not errors) for avg.time = 'season'", {
  warnings <- testthat::capture_warnings(
    smoothTrend(
      dat,
      pollutant = "nox",
      deseason = TRUE,
      avg.time = "season",
      plot = FALSE,
      progress = FALSE
    )
  )
  expect_true(any(grepl("not been deseasonalised", warnings)))
})

test_that("deseason = TRUE warns when there are too few data to deseason", {
  expect_warning(
    smoothTrend(
      selectByDate(dat, year = 2003),
      pollutant = "nox",
      deseason = TRUE,
      plot = FALSE,
      progress = FALSE
    ),
    "2 years"
  )
})

test_that("imputed points build without warnings", {
  dat_gap <- dat
  dat_gap$nox[
    dat_gap$date >= as.POSIXct("2002-03-01", tz = "GMT") &
      dat_gap$date < as.POSIXct("2002-04-01", tz = "GMT")
  ] <- NA
  st_gap <- suppressWarnings(suppressMessages(smoothTrend(
    dat_gap,
    pollutant = "nox",
    deseason = TRUE,
    plot = FALSE,
    progress = FALSE
  )))
  expect_true(any(st_gap$data$data$imputed))
  expect_no_warning(ggplot2::ggplotGrob(st_gap$plot))
})

test_that("bootstrap refits use the same k as the original fit", {
  formulas <- character()
  real_gam <- mgcv::gam
  local_mocked_bindings(
    gam = function(formula, ...) {
      formulas <<- c(formulas, deparse(formula))
      real_gam(formula, ...)
    },
    .package = "mgcv"
  )
  smoothTrend(
    dat,
    pollutant = "nox",
    k = 4,
    simulate = TRUE,
    n = 5,
    plot = FALSE,
    progress = FALSE
  )
  expect_length(formulas, 6L)
  expect_true(all(grepl("k = k", formulas, fixed = TRUE)))
})

test_that("falling back to loess gives one warning and is recorded", {
  expect_warning(
    st_lo <- smoothTrend(
      selectByDate(dat, year = 2003),
      pollutant = "nox",
      k = 50,
      plot = FALSE,
      progress = FALSE
    ),
    "loess"
  )
  expect_equal(unique(st_lo$data$fit$method), "loess")
  expect_equal(unique(st$data$fit$method), "gam")

  # one warning naming all the panels, not one per panel
  warnings <- testthat::capture_warnings(
    smoothTrend(
      dat,
      pollutant = "nox",
      type = "season",
      plot = FALSE,
      progress = FALSE
    )
  )
  expect_length(warnings, 1L)
  expect_match(warnings, "4 panels")
})

test_that("type = 'variable' works despite the internal 'variable' column", {
  dat_var <- dat
  dat_var$variable <- ifelse(dat_var$ws > 4, "windy", "calm")
  st_var <- suppressWarnings(smoothTrend(
    dat_var,
    pollutant = "nox",
    type = "variable",
    plot = FALSE,
    progress = FALSE
  ))
  expect_setequal(unique(st_var$data$data$theVar), c("calm", "windy"))
  expect_no_error(suppressWarnings(ggplot2::ggplotGrob(st_var$plot)))
})

test_that("NA months (e.g., type = 'season') don't warn when drawn", {
  st_s <- suppressWarnings(smoothTrend(
    dat,
    pollutant = "nox",
    type = "season",
    plot = FALSE,
    progress = FALSE
  ))
  expect_no_warning(ggplot2::ggplotGrob(st_s$plot))
})

test_that("fitted dates keep the data's timezone", {
  expect_equal(attr(st$data$fit$date, "tzone"), "GMT")
})

# --- group ---------------------------------------------------------------------

test_that("group fits a separate trend for each group", {
  st_grp <- smoothTrend(
    dat,
    pollutant = "nox",
    group = "weekend",
    plot = FALSE,
    progress = FALSE
  )
  expect_setequal(
    as.character(unique(st_grp$data$data$variable)),
    c("weekday", "weekend")
  )
  expect_setequal(
    as.character(unique(st_grp$data$fit$variable)),
    c("weekday", "weekend")
  )
  expect_true("weekend" %in% names(st_grp$data$data))
  expect_true("weekend" %in% names(st_grp$data$fit))
  # one colour per group
  cols <- ggplot2::layer_data(st_grp$plot, 2)$colour
  expect_length(unique(cols), 2L)
})

test_that("group needs a single pollutant and can't also be a type", {
  expect_error(
    smoothTrend(dat, c("nox", "no2"), group = "weekend", plot = FALSE),
    "single"
  )
  expect_error(
    smoothTrend(dat, "nox", type = "weekend", group = "weekend", plot = FALSE),
    "also used in"
  )
})

test_that("pollutants are shown in the order given", {
  st_ord <- smoothTrend(
    dat,
    pollutant = c("o3", "nox"),
    plot = FALSE,
    progress = FALSE
  )
  expect_equal(levels(st_ord$data$data$variable), c("o3", "nox"))
})

test_that("key.title sets the legend title", {
  st_kt <- smoothTrend(
    dat,
    pollutant = c("nox", "no2"),
    key.title = "pollutant",
    auto.text = FALSE,
    plot = FALSE,
    progress = FALSE
  )
  expect_equal(st_kt$plot$labels$colour, "pollutant")
})

test_that("the data and fit are returned as subsets", {
  expect_equal(st$data$subsets, c("data", "fit"))
  expect_equal(nrow(as.data.frame(st, subset = "fit")), nrow(st$data$fit))
})
