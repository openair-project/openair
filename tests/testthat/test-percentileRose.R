if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# percentileRose tests — plot = FALSE throughout
# One month is enough; wd and a pollutant are all that's needed
dat <- selectByDate(mydata, year = 2003, month = 1)

# Shared result — default percentiles, fill = TRUE
pr <- percentileRose(dat, pollutant = "nox", plot = FALSE)

# --- Return value structure --------------------------------------------------

test_that("percentileRose returns an openair object with expected components", {
  expect_s3_class(pr, "openair")
  expect_named(pr, c("plot", "data", "call"))
  expect_s3_class(pr$plot, "ggplot")
  expect_s3_class(pr$data, "data.frame")
})

test_that("$data has wd, pollutant value and percentile columns", {
  expect_true(all(c("wd", "nox", "percentile") %in% names(pr$data)))
})

# --- Wind direction coverage -------------------------------------------------

test_that("wd values are multiples of angle (default 10)", {
  non_na <- pr$data$wd[!is.na(pr$data$wd)]
  expect_true(all(non_na %% (10 / 2) == 0))
})

# --- percentile = NULL (mean only) -------------------------------------------

test_that("percentile = NULL returns a result without error", {
  expect_no_error(percentileRose(
    dat,
    pollutant = "nox",
    percentile = NULL,
    plot = FALSE
  ))
})

# --- fill = FALSE ------------------------------------------------------------

test_that("fill = FALSE also returns a valid openair object", {
  pr_line <- percentileRose(dat, pollutant = "nox", fill = FALSE, plot = FALSE)
  expect_s3_class(pr_line, "openair")
  expect_s3_class(pr_line$plot, "ggplot")
})

# --- smooth = TRUE -----------------------------------------------------------

test_that("smooth = TRUE returns a result with more wd values than smooth = FALSE", {
  pr_smooth <- percentileRose(
    dat,
    pollutant = "nox",
    smooth = TRUE,
    plot = FALSE
  )
  pr_nosmooth <- pr # default is smooth = FALSE
  expect_gt(
    length(unique(pr_smooth$data$wd)),
    length(unique(pr_nosmooth$data$wd))
  )
})

# --- method = "cpf" ----------------------------------------------------------

test_that("method = 'cpf' with a single percentile returns a valid object", {
  pr_cpf <- percentileRose(
    dat,
    pollutant = "nox",
    method = "cpf",
    percentile = 90,
    fill = TRUE,
    plot = FALSE
  )
  expect_s3_class(pr_cpf, "openair")
})

test_that("method = 'cpf' doesn't count missing values as samples", {
  # east always has the highest values, and half of its data are missing
  dat_na <- data.frame(
    wd = rep(c(90, 270), each = 20),
    nox = c(rep(c(100, NA), 10), rep(1, 20))
  )
  cpf <- function(dat) {
    res <- percentileRose(
      dat,
      pollutant = "nox",
      method = "cpf",
      percentile = 50,
      plot = FALSE
    )$data
    res <- res[res$percentile == 50 & res$wd %in% c(85, 95), ]
    unique(res$pollutant[!is.na(res$pollutant)])
  }

  expect_equal(cpf(dat_na), 1)
  # rows with no measurement make no difference
  expect_equal(cpf(dat_na), cpf(stats::na.omit(dat_na)))
})

test_that("directions with no measurements are not filled in", {
  dat_gap <- data.frame(
    wd = rep(seq(10, 360, by = 10), each = 10),
    nox = rep(1:10, 36)
  )
  dat_gap$nox[dat_gap$wd == 90] <- NA
  rose <- function(dat, ...) {
    percentileRose(dat, pollutant = "nox", percentile = 50, plot = FALSE, ...)$data
  }

  gap <- rose(dat_gap, method = "cpf")
  gap_wd <- unique(gap$wd[is.na(gap$pollutant)])
  expect_equal(gap_wd, c(85, 95))

  for (method in c("default", "cpf")) {
    expect_equal(
      rose(dat_gap, method = method, smooth = TRUE),
      rose(stats::na.omit(dat_gap), method = method, smooth = TRUE)
    )
  }
})

test_that("method = 'cpf' with multiple percentiles raises an error", {
  expect_error(
    percentileRose(
      dat,
      pollutant = "nox",
      method = "cpf",
      percentile = c(75, 90),
      plot = FALSE
    ),
    regexp = "one percentile"
  )
})

# --- multiple pollutants -----------------------------------------------------

test_that("multiple pollutants add a 'variable' column to the data", {
  pr_multi <- percentileRose(dat, pollutant = c("nox", "no2"), plot = FALSE)
  expect_true("variable" %in% names(pr_multi$data))
  expect_true(all(c("nox", "no2") %in% pr_multi$data$variable))
})

# --- type conditioning -------------------------------------------------------

test_that("type = 'weekend' adds a weekend column to the data", {
  pr_type <- percentileRose(
    dat,
    pollutant = "nox",
    type = "weekend",
    plot = FALSE
  )
  expect_true("weekend" %in% names(pr_type$data))
})
