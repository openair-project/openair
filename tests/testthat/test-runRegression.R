# runRegression() - rolling regressions
dat <- selectByDate(mydata, year = 2004, month = 1)
rr <- runRegression(dat, x = "nox", y = "pm10", run.len = 3)

# hourly data with a simple date sequence
make_data <- function(x, y) {
  data.frame(
    date = as.POSIXct("2020-01-01", tz = "GMT") + 3600 * (seq_along(x) - 1),
    a = x,
    b = y
  )
}

test_that("runRegression returns the expected columns", {
  expect_s3_class(rr, "tbl_df")
  expect_named(
    rr,
    c(
      "date",
      "date_start",
      "date_end",
      "intercept",
      "slope",
      "r_squared",
      "nox_1",
      "nox_2",
      "pm10_1",
      "pm10_2",
      "delta_nox",
      "delta_pm10"
    )
  )
})

test_that("regressions match lm() for each window", {
  for (i in c(1, 100, 400)) {
    window <- dplyr::filter(
      dat,
      .data$date >= rr$date_start[i],
      .data$date <= rr$date_end[i]
    )
    mod <- stats::lm(pm10 ~ nox, data = window)
    expect_equal(rr$slope[i], unname(stats::coef(mod)[2]))
    expect_equal(rr$intercept[i], unname(stats::coef(mod)[1]))
    expect_equal(rr$r_squared[i], summary(mod)$r.squared)
  }
})

test_that("run.len must be a whole number of at least 3", {
  expect_error(runRegression(dat, "nox", "pm10", run.len = 2), "at least 3")
  expect_error(runRegression(dat, "nox", "pm10", run.len = 1), "at least 3")
  expect_error(runRegression(dat, "nox", "pm10", run.len = 3.5), "whole number")
  expect_error(runRegression(dat, "nox", "pm10", run.len = "3"), "whole number")
  expect_error(
    runRegression(dat, "nox", "pm10", run.len = c(3, 4)),
    "whole number"
  )
})

test_that("too little data for run.len gives a clear error", {
  expect_error(
    runRegression(make_data(1:3, 1:3), "a", "b", run.len = 5),
    "No rolling regressions"
  )
})

test_that("type calculates regressions separately for each group", {
  two_sites <- dplyr::bind_rows(
    dplyr::mutate(dat[1:48, ], site = "a"),
    dplyr::mutate(dat[49:96, ], site = "b", date = dat$date[1:48])
  )

  # without type, duplicate dates are an error
  expect_error(runRegression(two_sites, "nox", "pm10"), "type")

  by_site <- runRegression(two_sites, "nox", "pm10", type = "site")
  expect_setequal(unique(by_site$site), c("a", "b"))
  expect_equal(which(names(by_site) == "site"), 4L)

  # each site matches running it on its own
  site_a <- runRegression(
    dplyr::filter(two_sites, .data$site == "a"),
    "nox",
    "pm10"
  )
  expect_equal(
    dplyr::select(dplyr::filter(by_site, .data$site == "a"), -"site"),
    site_a
  )
})

test_that("`...` is passed to cutData() for type", {
  out <- runRegression(
    dat,
    "nox",
    "pm10",
    type = "season",
    hemisphere = "southern"
  )
  expect_equal(unique(as.character(out$season)), "summer (DJF)")
})
