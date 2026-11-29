# Tests for internal helpers in R/utilities.R

test_that("map_type() handles zero-row and non-data-frame results", {
  df <- data.frame(g = c("a", "b"), x = 1:2)

  zero <- map_type(df, type = "g", fun = \(d) d[0, "x", drop = FALSE])
  expect_equal(nrow(zero), 0L)
  expect_named(zero, c("g", "x"))

  vec <- map_type(df, type = "g", fun = \(d) d$x, .row_bind = FALSE)
  expect_equal(vec, list(a = 1L, b = 2L))
})

test_that("check_key_header() combines header and footer without stray newlines", {
  expect_warning(
    expect_equal(check_key_header("x", list(key.header = "a")), "a"),
    "deprecated"
  )
  expect_warning(
    expect_equal(
      check_key_header("x", list(key.header = "a", key.footer = "b")),
      "a\nb"
    ),
    "deprecated"
  )
  expect_equal(check_key_header("x", list()), "x")
})

test_that("check_key_position() errors from the calling function", {
  f <- function(key.position) check_key_position(key.position, NULL)
  err <- expect_error(f("middle"), "key.position")
  expect_equal(conditionCall(err)[[1]], quote(f))
})

test_that("check_duplicate_rows() checks dates within each type", {
  df <- data.frame(date = c(1, 1), site = c("a", "b"))
  expect_no_warning(check_duplicate_rows(df, "site"))
  expect_warning(check_duplicate_rows(df), "Duplicate dates")
  expect_error(
    check_duplicate_rows(df, fn = cli::cli_abort),
    "Duplicate dates"
  )
})

test_that("format_resolution() recognises formats containing a time", {
  expect_null(format_resolution("%Y-%m-%d %H:%M"))
  expect_null(format_resolution("%Y-%m-%d %X"))
  expect_null(format_resolution("%c"))
  expect_equal(format_resolution("%Y-%m-%d"), lubridate::days(1))
  expect_equal(format_resolution("%Y-%m"), lubridate::period(1, "month"))
  expect_equal(format_resolution("%Y"), lubridate::years(1))
})

test_that("as_strict_datetime() returns POSIXct for POSIXlt input", {
  x <- as.POSIXlt("2020-01-01 12:00", tz = "UTC")
  expect_s3_class(as_strict_datetime(x, "%Y", tz = "UTC"), "POSIXct")
})

test_that("fill_ts_gaps() copes with braces in pollutant names", {
  x <- ts(c(1, NA, 3:24), frequency = 12)
  expect_message(out <- fill_ts_gaps(x, "pm{x}"), "pm{x}", fixed = TRUE)
  expect_false(anyNA(out))
})

test_that("pad_string() pads to a consistent width", {
  expect_equal(pad_string(c(1, 10, 100)), c("001", "010", "100"))
  expect_equal(pad_string(5, 3), "005")
})

test_that("resolve_type() treats NULL as no conditioning", {
  expect_equal(resolve_type(NULL), "default")
  expect_equal(resolve_type("default"), "default")
  expect_equal(resolve_type(c("season", "site")), c("season", "site"))
})

test_that("type = NULL and type = 'default' give identical results", {
  dat <- selectByDate(mydata, year = 2003, month = 1)
  expect_equal(
    timeAverage(dat, "day", progress = FALSE),
    timeAverage(dat, "day", type = "default", progress = FALSE)
  )
  expect_equal(
    modStats(dat, mod = "no2", obs = "nox", type = NULL),
    modStats(dat, mod = "no2", obs = "nox", type = "default")
  )
  expect_equal(
    windRose(dat, plot = FALSE)$data,
    windRose(dat, type = "default", plot = FALSE)$data
  )
})
