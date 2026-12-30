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
})

test_that("whole numbers are checked", {
  expect_error(check_number(1.5, whole = TRUE), "whole number, not 1.5")
  expect_error(check_number(Inf, whole = TRUE), "whole number, not Inf")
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

test_that("WhittakerSmooth still accepts lambda = NA", {
  expect_no_error(WhittakerSmooth(dat, lambda = NA))
})
