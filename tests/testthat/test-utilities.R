# Tests for internal helpers in R/utilities.R

test_that("ordinal() gives the right English suffixes", {
  expect_equal(
    ordinal(c(1, 2, 3, 4, 11, 12, 13, 21, 22, 23, 50, 95, 99, 101, 111, 112)),
    c(
      "1st",
      "2nd",
      "3rd",
      "4th",
      "11th",
      "12th",
      "13th",
      "21st",
      "22nd",
      "23rd",
      "50th",
      "95th",
      "99th",
      "101st",
      "111th",
      "112th"
    )
  )
  expect_equal(ordinal(99.5), "99.5th")
})

test_that("map_type() handles zero-row and non-data-frame results", {
  df <- data.frame(g = c("a", "b"), x = 1:2)

  zero <- map_type(df, type = "g", fun = \(d) d[0, "x", drop = FALSE])
  expect_equal(nrow(zero), 0L)
  expect_named(zero, c("g", "x"))

  vec <- map_type(df, type = "g", fun = \(d) d$x, .row_bind = FALSE)
  expect_equal(vec, list(a = 1L, b = 2L))
})

test_that("check_key_header() combines header and footer without stray newlines", {
  # called from a function, as in a plotting function
  f <- function(...) check_key_header("x", list(...))
  lifecycle::expect_deprecated(expect_equal(f(key.header = "a"), "a"))
  lifecycle::expect_deprecated(
    expect_equal(f(key.header = "a", key.footer = "b"), "a\nb")
  )
  expect_equal(f(), "x")
})

test_that("check_key_position() errors from the calling function", {
  f <- function(key.position) check_key_position(key.position, NULL)
  err <- expect_error(f("middle"), "key.position")
  expect_equal(conditionCall(err)[[1]], quote(f))
})

test_that("check_data_duplicates() checks dates within each type", {
  df <- data.frame(date = c(1, 1), site = c("a", "b"))
  expect_no_warning(check_data_duplicates(df, "site"))
  expect_warning(check_data_duplicates(df), "Duplicate dates")
  expect_error(
    check_data_duplicates(df, fn = cli::cli_abort),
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

test_that("normalise_type() turns 'default' into NULL", {
  expect_null(normalise_type(NULL))
  expect_null(normalise_type("default"))
  expect_equal(normalise_type(c("default", "season")), "season")
  expect_equal(normalise_type(c("season", "site")), c("season", "site"))
})

test_that("map_type() with NULL type applies fun once, adding no columns", {
  df <- data.frame(g = c("a", "b"), x = 1:2)
  expect_equal(
    map_type(df, type = NULL, fun = function(d) d[1, "x", drop = FALSE]),
    df[1, "x", drop = FALSE]
  )
  expect_equal(
    map_type(df, type = NULL, fun = nrow, .row_bind = FALSE),
    list(2L)
  )
})

test_that("join_by_type() cross joins when type is NULL", {
  x <- data.frame(a = 1:2, s = c("p", "q"))
  y <- data.frame(s = c("p", "q"), b = 3:4)
  expect_equal(join_by_type(dplyr::left_join, x, y, "s")$b, 3:4)
  one <- data.frame(b = 9)
  expect_equal(join_by_type(dplyr::left_join, x, one, NULL)$b, c(9, 9))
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

test_that("no `default` column is returned when there is no type", {
  dat <- selectByDate(mydata, year = 2003, month = 1)
  expect_false("default" %in% names(timeAverage(dat, "day", progress = FALSE)))
  expect_false(
    "default" %in% names(aqStats(dat, pollutant = "no2", progress = FALSE))
  )
  expect_false("default" %in% names(modStats(dat, mod = "no2", obs = "nox")))
  expect_false("default" %in% names(rollingMean(dat, pollutant = "o3")))
  expect_false("default" %in% names(windRose(dat, plot = FALSE)$data))
  expect_false("default" %in% names(polarFreq(dat, plot = FALSE)$data))
})

test_that("group and proportion accept NULL, and old 'no group' values", {
  dat <- selectByDate(mydata, year = 2003, month = 1)
  seeded <- function(expr) {
    set.seed(1)
    expr
  }
  expect_equal(
    seeded(variationPlot(dat, "nox", group = "default", plot = FALSE))$data,
    seeded(variationPlot(dat, "nox", group = NULL, plot = FALSE))$data
  )
  expect_equal(
    distPlot(dat, "nox", group = "default", plot = FALSE)$data,
    distPlot(dat, "nox", group = NULL, plot = FALSE)$data
  )
  rlang::local_options(lifecycle_verbosity = "quiet")
  expect_equal(
    scatterPlot(dat, "nox", "no2", group = NA, plot = FALSE)$data,
    scatterPlot(dat, "nox", "no2", group = NULL, plot = FALSE)$data
  )

  prop <- timeProp(dat, pollutant = "so2", proportion = NULL, plot = FALSE)
  expect_false(any(c("default", "wd") %in% names(prop$data)))
  expect_equal(
    length(unique(ggplot2::ggplot_build(prop$plot)$data[[1]]$fill)),
    1L
  )
  expect_equal(
    timeProp(dat, pollutant = "so2", proportion = "default", plot = FALSE)$data,
    prop$data
  )
})

test_that("check_percentage() accepts 0-100 and names the argument otherwise", {
  expect_no_error(check_percentage(0))
  expect_no_error(check_percentage(c(50, 100)))
  data.thresh <- 120
  expect_error(check_percentage(data.thresh), "data.thresh")
  expect_error(check_percentage(-1), "between")
  expect_error(check_percentage(NA_real_), "between")
  expect_error(
    rollingMean(mydata[1:100, ], "nox", data.thresh = 101),
    "data.thresh"
  )
  expect_error(
    timeAverage(mydata[1:100, ], "day", data.thresh = 200),
    "data.thresh"
  )
})

test_that("set_theme_map_args() fills only the missing map arguments", {
  f <- function(
    theme,
    map.cols,
    map.border,
    map.lwd,
    map.lty,
    map.alpha,
    grid.col
  ) {
    set_theme_map_args(theme)
    list(map.cols, map.border, map.lwd, map.lty, map.alpha, grid.col)
  }
  defaults <- get_theme_map("dark")
  out <- f("dark", map.cols = "red", grid.col = "green")
  expect_equal(out[[1]], "red")
  expect_equal(out[[6]], "green")
  expect_equal(out[[2]], defaults$border)
  expect_equal(out[[3]], defaults$lwd)
})

test_that("annotate_compass_points() draws nothing when annotate is FALSE", {
  expect_null(annotate_compass_points(list(annotate = FALSE), theme = NULL))
  expect_null(annotate_compass_points(list(), theme = NULL, annotate = FALSE))
  expect_false(is.null(annotate_compass_points(list(), theme = NULL)))
})
