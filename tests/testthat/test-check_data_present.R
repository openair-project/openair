# check_data_present() and check_prep(require_data = TRUE) tests
dat <- data.frame(
  date = as.POSIXct("2020-01-01", tz = "GMT") + 3600 * 0:2,
  num = c(1.5, 2, NA),
  all_na = NA_real_
)

test_that("check_data_present() errors for empty data or all-missing variables", {
  expect_error(check_data_present(dat[0, ], "num"), regexp = "has no rows")
  expect_error(
    check_data_present(dat, c("num", "all_na")),
    regexp = "only missing values"
  )
  expect_no_error(check_data_present(dat, "num"))
})

test_that("check_prep() only checks for data when require_data = TRUE", {
  # off by default, so non-plotting functions can accept these inputs
  expect_no_error(check_prep(dat[0, ], c("date", "num"), "default"))
  expect_no_error(check_prep(dat, c("date", "all_na"), "default"))

  expect_error(
    check_prep(dat[0, ], c("date", "num"), "default", require_data = TRUE),
    regexp = "has no rows"
  )
  expect_error(
    check_prep(dat, c("date", "all_na"), "default", require_data = TRUE),
    regexp = "only missing values"
  )
  expect_no_error(
    check_prep(dat, c("date", "num"), "default", require_data = TRUE)
  )
})

test_that("check_prep() checks for data after removing invalid values", {
  # all wind speeds are negative, so are removed, leaving nothing to plot
  neg_ws <- data.frame(ws = c(-1, -2), wd = c(90, 180))
  expect_error(
    suppressWarnings(
      check_prep(neg_ws, c("ws", "wd"), "default", require_data = TRUE)
    ),
    regexp = "only missing values"
  )
})

test_that("plotting functions give a clear error when there is no data", {
  dat_plot <- openair::mydata[1:200, ]
  dat_plot$nox <- NA_real_

  # errors are reported from the user-facing function
  err <- tryCatch(
    polarPlot(dat_plot, pollutant = "nox", plot = FALSE),
    error = function(e) e
  )
  expect_match(conditionMessage(err), "only missing values")
  expect_identical(as.character(conditionCall(err)[[1]]), "polarPlot")

  expect_error(
    timePlot(dat_plot[0, ], pollutant = "no2", plot = FALSE),
    regexp = "has no rows"
  )
  expect_error(
    timeVariation(dat_plot, pollutant = "nox", plot = FALSE),
    regexp = "only missing values"
  )
})

test_that("check_prep() errors clearly on variables named like date types", {
  # date-based names are fine as `type`, but not as variables to select
  expect_error(
    check_prep(dat, c("date", "weekday"), "default"),
    regexp = "Can't find the variable"
  )
  expect_no_error(check_prep(dat, c("date", "num"), "weekday"))
})
