# na_to_null() tests

test_that("na_to_null() only changes vectors which are all NA", {
  rlang::local_options(lifecycle_verbosity = "quiet")
  expect_null(na_to_null(NA))
  expect_null(na_to_null(c(NA, NA_real_)))
  expect_null(na_to_null(NULL))
  expect_equal(na_to_null(c(NA, 1)), c(NA, 1))
  expect_equal(na_to_null("a"), "a")
  expect_equal(na_to_null(data.frame(x = NA)), data.frame(x = NA))
})

test_that("NA is deprecated, naming the argument and function", {
  f <- function(percentile = NULL) na_to_null(percentile)
  lifecycle::expect_deprecated(f(NA), "`percentile = NA` in `f\\(\\)`")
  lifecycle::expect_deprecated(f(NA), "`percentile = NULL` instead")
  lifecycle::expect_deprecated(do.call(f, list(NA)), "`percentile = NA`")

  rlang::local_options(lifecycle_verbosity = "error")
  expect_no_error(f())
  expect_no_error(f(50))
})

# --- Use in functions --------------------------------------------------------

dat <- selectByDate(mydata, year = 2003, month = 1:2)
long <- selectByDate(mydata, year = 2000:2002)

# the same results with an argument unset, or set to NULL or NA
expect_same <- function(f, data, ..., args, get = \(x) x$data) {
  run <- function(value) {
    extra <- rlang::set_names(rep(list(value), length(args)), args)
    set.seed(1)
    suppressMessages(suppressWarnings(
      get(rlang::exec(f, data, ..., !!!extra))
    ))
  }
  set.seed(1)
  unset <- suppressMessages(suppressWarnings(get(f(data, ...))))
  expect_equal(run(NULL), unset)
  expect_equal(run(NA), unset)
}

test_that("NA still works for data functions", {
  expect_same(
    timeAverage,
    dat,
    data.thresh = 50,
    progress = FALSE,
    args = c("percentile", "start.date", "end.date", "interval"),
    get = identity
  )
  expect_same(
    calcPercentile,
    dat,
    args = c("start.date", "end.date"),
    get = identity
  )
  # bootstrapped columns are random
  expect_same(
    binData,
    dat,
    args = c("interval", "breaks"),
    get = \(x) x[c("interval", "nox", "mean")]
  )
})

test_that("NA still works for plotting functions", {
  expect_same(timePlot, dat, plot = FALSE, args = "percentile")
  expect_same(
    timePlot,
    dat,
    avg.time = "day",
    plot = FALSE,
    args = "percentile"
  )
  expect_same(windRose, dat, plot = FALSE, args = c("ws2", "wd2"))
  expect_same(polarFreq, dat, plot = FALSE, args = "ws.upper")
  expect_same(polarAnnulus, dat, plot = FALSE, args = "percentile")
  expect_same(
    polarPlot,
    dat,
    plot = FALSE,
    args = c("percentile", "upper", "x_error", "y_error")
  )
  expect_same(polarCluster, dat, n.clusters = 2, plot = FALSE, args = "after")
  expect_same(
    scatterPlot,
    dat,
    smooth = TRUE,
    plot = FALSE,
    args = c("z", "percentile", "k", "group")
  )
})

test_that("percentile = NA doesn't change the statistic of trends", {
  expect_same(
    TheilSen,
    long,
    plot = FALSE,
    progress = FALSE,
    args = "percentile",
    get = \(x) x$data$main.data[c("date", "conc")]
  )
  expect_same(
    smoothTrend,
    long,
    plot = FALSE,
    progress = FALSE,
    args = "percentile"
  )
  expect_message(
    smoothTrend(long, percentile = 95, plot = FALSE, progress = FALSE),
    "setting `statistic` to"
  )
})

test_that("the function the user called is named once", {
  # `calcPercentile()` calls `timeAverage()` with these arguments
  rlang::local_options(lifecycle_verbosity = "warning")
  warnings <- testthat::capture_warnings(
    calcPercentile(dat, start.date = NA, percentile = c(5, 95))
  )
  expect_length(warnings, 1)
  expect_match(warnings, "`start.date = NA` in `calcPercentile()`", fixed = TRUE)

  warnings <- testthat::capture_warnings(
    scatterPlot(dat, group = NA, z = NA, avg.time = "day", plot = FALSE)
  )
  expect_length(warnings, 2)
  expect_match(warnings, "in `scatterPlot()`", fixed = TRUE)
})

test_that("percentileRose() only shows the mean for NULL or NA", {
  mean_only <- percentileRose(dat, percentile = NULL, plot = FALSE)
  lifecycle::expect_deprecated(
    with_na <- percentileRose(dat, percentile = NA, plot = FALSE)
  )
  expect_equal(with_na$data, mean_only$data)
})

test_that("a missing percentile is still reported", {
  expect_error(timeAverage(dat, statistic = "percentile"), "No `percentile`")
  expect_warning(
    polarPlot(dat, statistic = "cpf", plot = FALSE),
    "missing, using 75"
  )
  expect_error(
    timeAverage(dat, statistic = "percentile", percentile = c(5, 95)),
    "`percentile` must be a single number"
  )
})
