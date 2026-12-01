# polarPlot tests — plot = FALSE throughout
# GAM fitting is slow; skip on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# Small slice — two months gives enough data for stable GAM fits
dat <- selectByDate(mydata, year = 2003, month = 1:2)

# Shared result — default statistic = "mean"
pp <- polarPlot(dat, pollutant = "nox", plot = FALSE)

# =============================================================================
# Return value structure
# =============================================================================

test_that("polarPlot returns an openair object with expected components", {
  expect_s3_class(pp, "openair")
  expect_named(pp, c("plot", "data", "call"))
  expect_s3_class(pp$plot, "ggplot")
  expect_s3_class(pp$data, "data.frame")
})

test_that("$data has u, v, z, x and wd columns", {
  expect_true(all(c("u", "v", "z", "x", "wd") %in% names(pp$data)))
})

test_that("$data carries a radial_scale attribute", {
  expect_false(is.null(attr(pp$data, "radial_scale")))
  expect_length(attr(pp$data, "radial_scale"), 2L)
})

# =============================================================================
# Data values
# =============================================================================

test_that("wd is in [0, 360]", {
  non_na <- pp$data$wd[!is.na(pp$data$wd)]
  expect_true(all(non_na >= 0 & non_na <= 360))
})

test_that("x (ws) is non-negative", {
  non_na <- pp$data$x[!is.na(pp$data$x)]
  expect_true(all(non_na >= 0))
})

test_that("z values are finite or NA (no NaN / Inf)", {
  non_na <- pp$data$z[!is.na(pp$data$z)]
  expect_true(all(is.finite(non_na)))
})

test_that("force.positive = TRUE keeps z non-negative", {
  non_na <- pp$data$z[!is.na(pp$data$z)]
  expect_true(all(non_na >= 0))
})

# =============================================================================
# statistic variants
# =============================================================================

test_that("statistic = 'median' returns a valid object with finite z", {
  pp_med <- polarPlot(
    dat,
    pollutant = "nox",
    statistic = "median",
    plot = FALSE
  )
  expect_s3_class(pp_med, "openair")
  non_na <- pp_med$data$z[!is.na(pp_med$data$z)]
  expect_true(all(is.finite(non_na)))
})

test_that("statistic = 'frequency' returns non-negative integer z values", {
  pp_freq <- polarPlot(
    dat,
    pollutant = "nox",
    statistic = "frequency",
    plot = FALSE
  )
  non_na <- pp_freq$data$z[!is.na(pp_freq$data$z)]
  expect_true(all(non_na >= 0))
})

test_that("statistic = 'cpf' returns z values in [0, 1]", {
  pp_cpf <- polarPlot(
    dat,
    pollutant = "nox",
    statistic = "cpf",
    percentile = 90,
    plot = FALSE
  )
  non_na <- pp_cpf$data$z[!is.na(pp_cpf$data$z)]
  expect_true(all(non_na >= 0 & non_na <= 1))
})

test_that("statistic = 'r' (Pearson) requires two pollutants", {
  expect_error(
    polarPlot(dat, pollutant = "nox", statistic = "r", plot = FALSE),
    regexp = "two pollutants"
  )
})

test_that("statistic = 'r' with two pollutants returns z in [-1, 1]", {
  pp_r <- polarPlot(
    dat,
    pollutant = c("nox", "no2"),
    statistic = "r",
    plot = FALSE
  )
  non_na <- pp_r$data$z[!is.na(pp_r$data$z)]
  expect_true(all(non_na >= -1 & non_na <= 1))
})

# =============================================================================
# normalise
# =============================================================================

test_that("normalise = TRUE centres z around 1", {
  pp_norm <- polarPlot(dat, pollutant = "nox", normalise = TRUE, plot = FALSE)
  expect_equal(mean(pp_norm$data$z, na.rm = TRUE), 1, tolerance = 0.1)
})

# =============================================================================
# multiple pollutants (non-correlation)
# =============================================================================

test_that("multiple pollutants add a 'variable' column to $data", {
  pp_multi <- polarPlot(dat, pollutant = c("nox", "no2"), plot = FALSE)
  expect_true("variable" %in% names(pp_multi$data))
})

# =============================================================================
# type conditioning
# =============================================================================

test_that("type = 'weekend' adds a weekend column to $data", {
  pp_type <- polarPlot(dat, pollutant = "nox", type = "weekend", plot = FALSE)
  expect_true("weekend" %in% names(pp_type$data))
})

# =============================================================================
# Input validation
# =============================================================================

test_that("invalid statistic raises an error", {
  expect_error(
    polarPlot(
      dat,
      pollutant = "nox",
      statistic = "geometric_mean",
      plot = FALSE
    ),
    regexp = "not recognised"
  )
})

test_that("more than two types raises an error", {
  expect_error(
    polarPlot(
      dat,
      pollutant = "nox",
      type = c("season", "weekend", "year"),
      plot = FALSE
    ),
    regexp = "at most 2 values"
  )
})

test_that("weights of wrong length raises an error", {
  expect_error(
    polarPlot(dat, pollutant = "nox", weights = c(0.5, 1), plot = FALSE),
    regexp = "weights"
  )
})

# input checks ------------------------------------------------------------

test_that("invalid arguments give informative errors", {
  d <- selectByDate(mydata, year = 2003, month = 1)
  pp <- function(...) polarPlot(d, plot = FALSE, ...)

  expect_error(pp(statistic = c("mean", "max")), "single string")
  expect_error(pp(statistic = "meen"), "Must be one of")
  expect_error(
    pp(pollutant = c("nox", "no2", "o3"), statistic = "r"),
    "exactly two pollutants"
  )
  expect_error(
    pp(pollutant = c("nox", "no2"), statistic = "york_slope"),
    "needs `x_error` and `y_error`"
  )
  expect_error(pp(statistic = "percentile", percentile = 150), "between 0")
  expect_error(
    pp(statistic = "percentile", percentile = c(10, 90)),
    "single number"
  )
  expect_error(
    pp(statistic = "cpf", percentile = c(90, 10)),
    "must be increasing"
  )
  expect_warning(
    pp(statistic = "percentile", percentile = 0.9),
    "percentile = 90"
  )
  expect_error(pp(upper = -1), "`upper` must be")
  expect_error(pp(min.bin = -1), "`min.bin` must be")
  expect_error(pp(weights = c("a", "b", "c")), "`weights` must be")
  expect_error(pp(limits = 100), "`limits` must be")
  expect_error(
    pp(pollutant = c("nox", "no2"), statistic = "r", kernel = "epan"),
    "must be one of"
  )
  expect_warning(pp(uncertainty = TRUE, type = "season"), "ignored")
})

test_that("statistic = 'percentile' works", {
  d <- selectByDate(mydata, year = 2003, month = 1)
  out <- polarPlot(
    d,
    statistic = "percentile",
    percentile = 90,
    plot = FALSE
  )
  expect_s3_class(out, "openair")
})

test_that("unusable data give informative errors and warnings", {
  d <- selectByDate(mydata, year = 2003, month = 1)

  x <- d
  x$ws <- 3
  expect_error(polarPlot(x, plot = FALSE), "only one value")

  x <- d
  x$wd <- x$wd * pi / 180
  w <- testthat::capture_warnings(polarPlot(x, plot = FALSE))
  expect_match(w, "radians", all = FALSE)

  expect_warning(
    polarPlot(d[1:50, ], plot = FALSE),
    "Not enough data to fit a surface"
  )
  w <- testthat::capture_warnings(
    polarPlot(d[1:100, ], type = "weekday", plot = FALSE)
  )
  expect_match(w, "for panel \"Wednesday\"", all = FALSE)
  expect_error(
    polarPlot(d[1:50, ], uncertainty = TRUE, plot = FALSE),
    "uncertainty = TRUE"
  )
  expect_error(
    suppressWarnings(polarPlot(d, min.bin = 1000, plot = FALSE)),
    "No surface values"
  )
  expect_error(
    polarPlot(transform(d, nox = 0), normalise = TRUE, plot = FALSE),
    "normalise = TRUE"
  )
})

test_that("min.bin keeps removed areas near data as missing values", {
  out <- polarPlot(dat, pollutant = "nox", min.bin = 3, plot = FALSE)
  # removed bins are kept (shown in col.na) rather than dropped
  expect_true(any(is.na(out$data$z)))
  expect_false("near_data" %in% names(out$data))

  # also works when the surface can't be fitted
  small <- suppressWarnings(
    polarPlot(dat[1:60, ], pollutant = "nox", min.bin = 2, plot = FALSE)
  )
  expect_true(any(is.na(small$data$z)))
})

test_that("smoothed values stay within the statistic's natural range", {
  out <- suppressWarnings(polarPlot(
    dat,
    pollutant = "nox",
    statistic = "cpf",
    percentile = 90,
    force.positive = FALSE,
    plot = FALSE
  ))
  expect_gte(min(out$data$z, na.rm = TRUE), 0)
  expect_lte(max(out$data$z, na.rm = TRUE), 1)

  # correlations are kept within [-1, 1] before, not after, normalising
  out <- polarPlot(
    dat,
    pollutant = c("pm25", "pm10"),
    statistic = "r",
    normalise = TRUE,
    plot = FALSE
  )
  expect_equal(mean(out$data$z, na.rm = TRUE), 1)
})

test_that("polar_cpf_threshold() handles thresholds, intervals and trims", {
  x <- 1:100
  expect_equal(unname(polar_cpf_threshold(x, 90)), unname(quantile(x, 0.9)))
  expect_equal(
    unname(polar_cpf_threshold(x, c(50, 90))),
    unname(quantile(x, c(0.5, 0.9)))
  )
  # trim: only values >= 1.5 x mean (75.75) are used
  expect_equal(
    unname(polar_cpf_threshold(x, c(0, 100, 1.5))),
    c(76, 100)
  )
  # negative trim: absolute concentrations
  expect_equal(polar_cpf_threshold(x, c(10, 20, -1)), c(10, 20))
})

test_that("polar_caption() builds the caption from the parts that apply", {
  cap <- function(...) {
    polar_caption(
      ...,
      pollutant = c("y", "x"),
      x = "ws",
      formula.label = TRUE,
      annotate = TRUE
    )
  }
  # no trailing empty line when there is nothing else to show
  expect_equal(
    cap("mean", percentile = NA, Pval = NULL),
    "Radial axis shows ws"
  )
  expect_equal(
    cap("cpf", percentile = 1, Pval = 21),
    "Radial axis shows ws\nCPF at the 1st percentile (=21)"
  )
  expect_equal(
    cap("slope", percentile = NA, Pval = NULL),
    "Radial axis shows ws\nFormula: y = m.x + c"
  )
  # formula.label = FALSE hides CPF intervals as well as thresholds
  expect_equal(
    polar_caption(
      "cpf",
      pollutant = "nox",
      x = "ws",
      percentile = c(50, 90),
      Pval = c(150, 300),
      formula.label = FALSE,
      annotate = TRUE
    ),
    "Radial axis shows ws"
  )
  expect_null(
    polar_caption(
      "mean",
      pollutant = "nox",
      x = "ws",
      percentile = NA,
      Pval = NULL,
      formula.label = TRUE,
      annotate = FALSE
    )
  )
})

test_that("a supplied k is used for statistic = 'nwr'", {
  default <- polarPlot(dat, pollutant = "nox", statistic = "nwr", plot = FALSE)
  k50 <- polarPlot(
    dat,
    pollutant = "nox",
    statistic = "nwr",
    k = 50,
    plot = FALSE
  )
  expect_false(isTRUE(all.equal(default$data$z, k50$data$z)))
})

test_that("cluster = FALSE does not switch on clustering resolution", {
  off <- polarPlot(dat, pollutant = "nox", cluster = FALSE, plot = FALSE)
  on <- polarPlot(dat, pollutant = "nox", cluster = TRUE, plot = FALSE)
  expect_equal(nrow(off$data), nrow(pp$data))
  expect_lt(nrow(on$data), nrow(off$data))
})

test_that("the negative data warning names the pollutants concerned", {
  d <- dat
  d$neg <- d$nox - 200
  w <- testthat::capture_warnings(
    polarPlot(d, pollutant = c("nox", "neg"), plot = FALSE)
  )
  expect_match(w, "More than 10% of neg is negative", all = FALSE)
  expect_no_match(w, "nox", all = TRUE)
  expect_length(
    testthat::capture_warnings(
      polarPlot(d, pollutant = c("nox", "no2"), plot = FALSE)
    ),
    0
  )
})
