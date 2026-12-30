# check_number() and check_string() tests

# --- check_number() ----------------------------------------------------------

test_that("valid numbers are returned invisibly", {
  expect_invisible(check_number(1))
  expect_equal(check_number(-2.5), -2.5)
  expect_no_error(check_number(Inf))
  expect_no_error(check_number(3, min = 3, max = 3, whole = TRUE))
  expect_no_error(check_number(3L, whole = TRUE))
  expect_no_error(check_number(0.1, above = 0))
  expect_no_error(check_number(NULL, null = TRUE))
})

test_that("anything other than a single number is an error", {
  for (x in list("a", "1", NA, NA_real_, NaN, c(1, 2), numeric(), NULL, TRUE)) {
    expect_error(check_number(x), "`x` must be a single number, not")
  }
})

test_that("the limits are checked and described", {
  expect_error(check_number(1, min = 2), "of at least 2, not 1")
  expect_error(check_number(3, max = 2), "of at most 2, not 3")
  expect_error(check_number(3, min = 0, max = 2), "between 0 and 2, not 3")
  expect_error(check_number(0, above = 0), "greater than 0, not 0")
  expect_error(
    check_number(3, above = 0, max = 2),
    "greater than 0 and at most 2, not 3"
  )
})

test_that("whole numbers are checked", {
  expect_error(check_number(1.5, whole = TRUE), "whole number, not 1.5")
  expect_error(check_number(Inf, whole = TRUE), "whole number, not Inf")
  # too large to be an integer
  expect_error(check_number(1e10, whole = TRUE), "whole number")
})

test_that("the error mentions NULL only if it is allowed", {
  expect_error(check_number("a", null = TRUE), "number or `NULL`, not")
  expect_error(check_number("a"), "number, not a string")
})

test_that("errors name the argument and function", {
  f <- function(width) check_number(width, min = 1)
  err <- expect_error(f(0), "`width` must be")
  expect_equal(err$call, quote(f(0)))
})

# --- check_whole_numbers() ---------------------------------------------------

test_that("check_whole_numbers() accepts one or more whole numbers", {
  expect_equal(check_whole_numbers(c(1, 5L)), c(1, 5))
  for (x in list("a", NULL, NA, numeric(), 0, 1.5, Inf, 1e10, c(1, NA))) {
    expect_error(check_whole_numbers(x), "`x` must be one or more whole numbers")
  }
  expect_error(check_whole_numbers(c(2, 5), min = 3), "at least 3, not 2 and 5")
})

# --- check_timezone() --------------------------------------------------------

test_that("check_timezone() accepts NULL or a known time zone", {
  skip_if(length(suppressWarnings(OlsonNames())) == 0L)
  expect_no_error(check_timezone(NULL))
  expect_equal(check_timezone("Europe/London"), "Europe/London")
  expect_error(check_timezone("Mars/Base"), "not a known time zone")
  expect_error(check_timezone(1), "single string or `NULL`")
})

# --- check_string() ----------------------------------------------------------

test_that("check_string accepts a single name", {
  expect_equal(check_string("nox"), "nox")
  expect_no_error(check_string(NULL, null = TRUE))
})

test_that("check_string rejects anything else", {
  expect_error(check_string(c("nox", "no2")), "single string, not \"nox\"")
  for (x in list(1, NULL, NA, NA_character_, character())) {
    expect_error(check_string(x), "`x` must be a single string, not")
  }
  expect_error(check_string(1, null = TRUE), "string or `NULL`, not")
})

# --- Use in functions --------------------------------------------------------

dat <- selectByDate(mydata, year = 2003, month = 1)

test_that("functions which need one pollutant say so", {
  two <- c("nox", "no2")
  msg <- "`pollutant` must be a single string"

  expect_error(calcPercentile(dat, two), msg)
  expect_error(calendarPlot(dat, two, plot = FALSE), msg)
  expect_error(pollutionRose(dat, two, plot = FALSE), msg)
  expect_error(polarFreq(dat, two, statistic = "mean", plot = FALSE), msg)
  expect_error(rollingMean(dat, two), msg)
  expect_error(rollingQuantile(dat, two), msg)
  expect_error(selectRunning(dat, two), msg)
  expect_error(TheilSen(dat, two, plot = FALSE), msg)
  expect_error(timeProp(dat, two, proportion = "so2", plot = FALSE), msg)
  expect_error(trendLevel(dat, two, plot = FALSE), msg)
  expect_error(windRose(dat, pollutant = two, plot = FALSE), msg)
})

test_that("numbers which can't make sense are errors", {
  expect_error(kzFilter(dat, data.thresh = 75), "between 0 and 1")
  expect_error(kzaFilter(dat, data.thresh = 75), "between 0 and 1")
  expect_error(polarFreq(dat, min.bin = NA, plot = FALSE), "min.bin")
  expect_error(polarFreq(dat, ws.int = 0, plot = FALSE), "ws.int")
  expect_error(rollingMean(dat, width = "a"), "width")
  expect_error(rollingMean(dat, width = 2.5), "whole number")
  expect_error(rollingQuantile(dat, width = 0), "width")
  expect_error(WhittakerSmooth(dat, lambda = -5), "lambda")
  expect_error(windRose(dat, angle = "a", plot = FALSE), "angle")
  expect_error(windRose(dat, ws.int = -1, plot = FALSE), "ws.int")
})

test_that("values which used to crash R are errors", {
  for (x in list(NA, NA_real_, NaN, Inf, 1e10, "a")) {
    expect_error(GaussianSmooth(dat, "nox", sigma = x), "`sigma` must be")
    expect_error(kzFilter(dat, "nox", m = x, k = 3), "`m` must be")
    expect_error(kzaFilter(dat, "nox", m = x, k = 3), "`m` must be")
    expect_error(kzFilter(dat, "nox", m = 5, k = x), "`k` must be")
    expect_error(WhittakerSmooth(dat, "nox", d = x), "`d` must be")
  }
  expect_error(kzaFilter(dat, "nox", sensitivity = "a"), "`sensitivity` must be")
})

test_that("values which used to be silently accepted are errors", {
  expect_error(WhittakerSmooth(dat, d = 1.5), "`d` must be")
  expect_error(kzFilter(dat, m = 5, k = 1.5), "`k` must be")
  expect_error(kzaFilter(dat, sensitivity = -1), "`sensitivity` must be")
  expect_error(bootMeanDF(1:50, B = 0), "`B` must be")
  expect_error(binData(dat, B = 0), "`B` must be")
  expect_error(timeVariation(dat, B = 0, plot = FALSE), "`B` must be")
  expect_error(variationPlot(dat, B = 0, plot = FALSE), "`B` must be")
  expect_error(cutData(dat, "nox", n.levels = 0), "`n.levels` must be")
  expect_error(cutData(dat, "nox", n.levels = 2.5), "`n.levels` must be")
  expect_error(cutData(dat, "hour", latitude = 500), "`latitude` must be")
  expect_error(cutData(dat, "hour", longitude = 350), "`longitude` must be")
  expect_error(corPlot(dat, r.thresh = 5, plot = FALSE), "`r.thresh` must be")
  expect_error(polarCluster(dat, n.clusters = 2.5), "`n.clusters` must be")
  expect_error(smoothTrend(dat, k = -5, plot = FALSE), "`k` must be")
  expect_error(smoothTrend(dat, n = 0, plot = FALSE), "`n` must be")
  expect_error(windRose(dat, seg = 2, plot = FALSE), "`seg` must be")
  expect_error(windRose(dat, width = 0, plot = FALSE), "`width` must be")
})

test_that("unknown time zones are errors", {
  skip_if(length(suppressWarnings(OlsonNames())) == 0L)
  tz <- "Mars/Base"
  expect_error(cutData(dat, "dst", local.tz = tz), "time zone")
  expect_error(polarAnnulus(dat, local.tz = tz, plot = FALSE), "time zone")
  expect_error(timeVariation(dat, local.tz = tz, plot = FALSE), "time zone")
  expect_error(variationPlot(dat, local.tz = tz, plot = FALSE), "time zone")
})

test_that("WhittakerSmooth still accepts lambda = NA", {
  expect_no_error(WhittakerSmooth(dat, lambda = NA))
})
