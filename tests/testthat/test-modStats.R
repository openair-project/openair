# modStats tests
# The individual statistic functions (MB, FAC2, etc.) are pure, so we test
# them directly with small synthetic data for exact numerical checks.
# modStats() itself is tested with mydata (no2 ~ nox).

dat <- selectByDate(mydata, year = 2003)

# Shared modStats result (all default statistics)
ms <- modStats(dat, mod = "no2", obs = "nox")

# Synthetic pair with known properties for exact checks
perfect <- data.frame(obs = 1:10 * 10, mod = 1:10 * 10) # perfect model
biased <- data.frame(obs = 1:10 * 10, mod = 1:10 * 10 * 2) # mod = 2 * obs

# =============================================================================
# modStats — output structure
# =============================================================================

test_that("modStats returns a tibble with all default statistic columns", {
  expect_s3_class(ms, "tbl_df")
  expect_true(all(
    c(
      "n",
      "FAC2",
      "MB",
      "MGE",
      "NMB",
      "NMGE",
      "RMSE",
      "r",
      "P",
      "COE",
      "IOA"
    ) %in%
      names(ms)
  ))
})

test_that("modStats returns one row for type = 'default'", {
  expect_equal(nrow(ms), 1L)
})

test_that("modStats type = 'season' returns 4 rows", {
  ms_season <- modStats(dat, mod = "no2", obs = "nox", type = "season")
  expect_equal(nrow(ms_season), 4L)
  expect_true("season" %in% names(ms_season))
})

test_that("selecting a subset of statistics returns only those columns", {
  ms_sub <- modStats(
    dat,
    mod = "no2",
    obs = "nox",
    statistic = c("n", "MB", "r")
  )
  expect_true(all(c("n", "MB", "r", "P") %in% names(ms_sub)))
  expect_false("FAC2" %in% names(ms_sub))
})

test_that("n equals number of complete pairs", {
  n_complete <- sum(complete.cases(dat[, c("no2", "nox")]))
  expect_equal(ms$n, n_complete)
})

# =============================================================================
# Individual statistic functions — exact numerical checks
# =============================================================================

test_that("MB is 0 for a perfect model and positive when mod > obs", {
  expect_equal(stat_mb(perfect)$MB, 0)
  expect_gt(stat_mb(biased)$MB, 0)
})

test_that("MB equals mean(mod - obs)", {
  d <- data.frame(obs = c(10, 20, 30), mod = c(12, 18, 33))
  expect_equal(stat_mb(d)$MB, mean(d$mod - d$obs))
})

test_that("MGE is 0 for a perfect model and equals MB when all errors are positive", {
  expect_equal(stat_mge(perfect)$MGE, 0)
  # biased: mod = 2*obs, so mod - obs = obs, all positive; MGE == MB
  expect_equal(stat_mge(biased)$MGE, stat_mb(biased)$MB)
})

test_that("NMB is 0 for a perfect model", {
  expect_equal(stat_nmb(perfect)$NMB, 0)
})

test_that("NMGE is 0 for a perfect model and >= |NMB|", {
  d <- data.frame(obs = c(10, 20, 30), mod = c(5, 25, 35))
  expect_equal(stat_nmge(perfect)$NMGE, 0)
  expect_gte(stat_nmge(d)$NMGE, abs(stat_nmb(d)$NMB))
})

test_that("RMSE is 0 for a perfect model and > MB for asymmetric errors", {
  expect_equal(stat_rmse(perfect)$RMSE, 0)
  d <- data.frame(obs = c(10, 10, 10), mod = c(0, 10, 30))
  expect_gt(stat_rmse(d)$RMSE, abs(stat_mb(d)$MB))
})

test_that("FAC2 is 1 for a perfect model and < 1 when mod = 3 * obs", {
  expect_equal(stat_fac2(perfect)$FAC2, 1)
  extreme <- data.frame(obs = 1:10, mod = 1:10 * 3)
  expect_lt(stat_fac2(extreme)$FAC2, 1)
})

test_that("r is 1 for a perfect model and returns both r and P", {
  result <- stat_r(perfect)
  expect_equal(result$r, 1, tolerance = 1e-9)
  expect_true("P" %in% names(result))
  expect_gte(result$P, 0)
})

test_that("COE is 1 for a perfect model and <= 1 otherwise", {
  expect_equal(stat_coe(perfect)$COE, 1)
  d <- data.frame(obs = c(10, 20, 30), mod = c(15, 15, 25))
  expect_lte(stat_coe(d)$COE, 1)
})

test_that("IOA is 1 for a perfect model and in [-1, 1]", {
  expect_equal(stat_ioa(perfect)$IOA, 1)
  d <- data.frame(obs = c(10, 20, 30), mod = c(5, 25, 35))
  expect_gte(stat_ioa(d)$IOA, -1)
  expect_lte(stat_ioa(d)$IOA, 1)
})

test_that("MGE >= MB.abs: gross error is always >= absolute mean bias", {
  set.seed(1)
  d <- data.frame(obs = runif(50, 5, 100), mod = runif(50, 5, 100))
  expect_gte(stat_mge(d)$MGE, abs(stat_mb(d)$MB))
})

test_that("RMSE >= MGE: squared errors penalise outliers more", {
  set.seed(2)
  d <- data.frame(obs = runif(50, 5, 100), mod = runif(50, 5, 100))
  expect_gte(stat_rmse(d)$RMSE, stat_mge(d)$MGE)
})

# =============================================================================
# Robustness and ranking
# =============================================================================

models <- rbind(
  transform(dat, model = "A", pred = nox * 1.1),
  transform(dat, model = "B", pred = nox * 0.5),
  transform(dat, model = "C", pred = no2 * 3)
)

test_that("a group with fewer than 3 pairs gives NA for r, not an error", {
  d <- dat
  d$site <- "a"
  d$site[1:2] <- "b"
  out <- modStats(d, mod = "no2", obs = "nox", type = "site")
  expect_true(is.na(out$r[out$site == "b"]))
  expect_true(is.na(out$P[out$site == "b"]))
  expect_false(is.na(out$MB[out$site == "b"]))
})

test_that("degenerate statistics are NA rather than Inf or -1", {
  d <- dat
  d$nox <- 5
  out <- modStats(d, mod = "no2", obs = "nox")
  expect_true(is.na(out$COE))
  expect_true(is.na(out$IOA))
  expect_true(is.na(out$r))

  d$nox <- 0
  out <- modStats(d, mod = "no2", obs = "nox", statistic = c("NMB", "NMGE"))
  expect_true(is.na(out$NMB))
  expect_true(is.na(out$NMGE))

  empty <- modStats(data.frame(mod = c(1, NA), obs = c(NA, 2)))
  expect_equal(empty$n, 0L)
  expect_true(all(is.na(unlist(empty[-1]))))
})

test_that("method is passed to cor.test()", {
  out <- modStats(
    dat,
    mod = "no2",
    obs = "nox",
    statistic = "r",
    method = "spearman"
  )
  pairs <- stats::na.omit(dat[c("no2", "nox")])
  expect_equal(
    out$r,
    unname(stats::cor(pairs$no2, pairs$nox, method = "spearman"))
  )
})

test_that("rank.name ranks models by COE", {
  out <- modStats(
    models,
    mod = "pred",
    obs = "nox",
    type = "model",
    rank.name = "model"
  )
  expect_equal(as.character(out$model), c("A", "C", "B"))
  expect_false(is.unsorted(rev(out$COE)))
})

test_that("rank.name is added to type if needed, and COE to statistic", {
  out <- modStats(
    models,
    mod = "pred",
    obs = "nox",
    rank.name = "model",
    statistic = "MB"
  )
  expect_named(out, c("model", "MB", "COE"))
  expect_equal(nrow(out), 3L)
})

test_that("rank.name ranks within other types", {
  out <- modStats(
    models,
    mod = "pred",
    obs = "nox",
    type = "season",
    rank.name = "model",
    statistic = "COE"
  )
  expect_named(out, c("season", "model", "COE"))
  by_season <- split(out$COE, out$season)
  expect_true(all(vapply(by_season, \(x) !is.unsorted(rev(x)), logical(1))))
})

test_that("invalid statistic and rank.name give clear errors", {
  expect_error(modStats(dat, mod = "no2", obs = "nox", statistic = "R2"), "R2")
  expect_error(
    modStats(models, mod = "pred", obs = "nox", rank.name = c("model", "x")),
    "rank.name"
  )
})

test_that("statistics are returned in a consistent order", {
  out <- modStats(dat, mod = "no2", obs = "nox", statistic = c("RMSE", "MB"))
  expect_named(out, c("MB", "RMSE"))
})

test_that("statistic matching is case-insensitive", {
  expect_equal(
    modStats(dat, mod = "no2", obs = "nox", statistic = c("rmse", "Mb", "R")),
    modStats(dat, mod = "no2", obs = "nox", statistic = c("RMSE", "MB", "r"))
  )
  expect_error(
    modStats(dat, mod = "no2", obs = "nox", statistic = "rmsee"),
    "RMSE"
  )
})
