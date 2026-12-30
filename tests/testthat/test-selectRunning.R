# selectRunning tests
# Use a small slice and also construct minimal synthetic data for precise checks
dat <- selectByDate(mydata, year = 2003, month = 1)

# Shared results — one flag run, one filter run
sr_flag <- selectRunning(
  dat,
  pollutant = "nox",
  criterion = ">",
  run.len = 5,
  threshold = 100,
  mode = "flag"
)
sr_filter <- selectRunning(
  dat,
  pollutant = "nox",
  criterion = ">",
  run.len = 5,
  threshold = 100,
  mode = "filter"
)

# --- Output structure --------------------------------------------------------

test_that("mode = 'flag' returns same number of rows as input with a new column", {
  expect_equal(nrow(sr_flag), nrow(dat))
  expect_true("criterion" %in% names(sr_flag))
})

test_that("mode = 'filter' returns a subset of rows, all meeting the criterion", {
  expect_lte(nrow(sr_filter), nrow(dat))
  expect_true(all(sr_filter$nox > 100, na.rm = TRUE))
})

test_that("flag column contains only the two result labels", {
  expect_true(all(sr_flag$criterion %in% c("yes", "no")))
})

test_that("custom name and result labels are used", {
  result <- selectRunning(
    dat,
    pollutant = "nox",
    criterion = ">",
    run.len = 5,
    threshold = 100,
    name = "episode",
    result = c("in", "out")
  )
  expect_true("episode" %in% names(result))
  expect_true(all(result$episode %in% c("in", "out")))
})

# --- Correctness with synthetic data -----------------------------------------

# Build a known sequence: 6 consecutive hours above threshold then a gap
make_synthetic <- function() {
  dates <- seq(
    as.POSIXct("2023-01-01 00:00", tz = "GMT"),
    by = "1 hour",
    length.out = 20
  )
  nox <- c(rep(600, 6), rep(50, 4), rep(600, 3), rep(50, 7))
  data.frame(date = dates, nox = nox)
}
syn <- make_synthetic()

test_that("run of exactly run.len hours is flagged 'yes'", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = ">",
    run.len = 6,
    threshold = 500,
    mode = "flag"
  )
  # First 6 rows: run of 6 -> should be flagged yes
  expect_true(all(result$criterion[1:6] == "yes"))
})

test_that("run shorter than run.len is not flagged", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = ">",
    run.len = 6,
    threshold = 500,
    mode = "flag"
  )
  # Rows 11-13: run of only 3 -> should be no
  expect_true(all(result$criterion[11:13] == "no"))
})

test_that("rows below threshold are never flagged 'yes'", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = ">",
    run.len = 2,
    threshold = 500,
    mode = "flag"
  )
  below <- result[result$nox <= 500, ]
  expect_true(all(below$criterion == "no"))
})

test_that("mode = 'filter' returns only rows in qualifying runs", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = ">",
    run.len = 6,
    threshold = 500,
    mode = "filter"
  )
  expect_equal(nrow(result), 6L)
  expect_true(all(result$nox > 500))
})

test_that("run.len = 1 flags every row meeting the criterion", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = ">",
    run.len = 1,
    threshold = 500,
    mode = "flag"
  )
  expected_yes <- sum(syn$nox > 500)
  expect_equal(sum(result$criterion == "yes"), expected_yes)
})

# --- Criteria ----------------------------------------------------------------

test_that("criterion '<' flags runs below threshold", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = "<",
    run.len = 4,
    threshold = 100,
    mode = "flag"
  )
  # rows 7-10 are 50 (4 in a row below 100) -> all yes
  expect_true(all(result$criterion[7:10] == "yes"))
  expect_true(all(result$criterion[1:6] == "no"))
})

test_that("criterion '>=' flags values equal to threshold", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = ">=",
    run.len = 6,
    threshold = 600,
    mode = "flag"
  )
  expect_true(all(result$criterion[1:6] == "yes"))
})

# --- run.len edge case -------------------------------------------------------

test_that("run.len longer than any run returns no 'yes' flags", {
  result <- selectRunning(
    syn,
    pollutant = "nox",
    criterion = ">",
    run.len = 99,
    threshold = 500,
    mode = "flag"
  )
  expect_true(all(result$criterion == "no"))
})

# --- Input validation --------------------------------------------------------

test_that("invalid criterion raises an error", {
  expect_error(
    selectRunning(
      dat,
      pollutant = "nox",
      criterion = "~>",
      run.len = 5,
      threshold = 100
    ),
    regexp = "criterion"
  )
})

test_that("invalid mode raises an error", {
  expect_error(
    selectRunning(
      dat,
      pollutant = "nox",
      mode = "summarise",
      run.len = 5,
      threshold = 100
    ),
    regexp = "mode"
  )
})

# --- Non-numeric input -------------------------------------------------------

test_that("numbers stored as text are compared numerically, not alphabetically", {
  chr <- dat
  chr$nox <- as.character(chr$nox)

  expect_warning(
    sr_chr <- selectRunning(
      chr,
      pollutant = "nox",
      criterion = ">",
      run.len = 5,
      threshold = 100,
      mode = "flag"
    ),
    regexp = "Converted"
  )
  expect_equal(sr_chr$criterion, sr_flag$criterion)
})

test_that("non-numeric pollutant errors", {
  bad <- dat
  bad$nox <- "a"
  expect_error(
    selectRunning(bad, pollutant = "nox", threshold = 100),
    regexp = "must be numeric"
  )
})

# --- Gaps, order and types ---------------------------------------------------

# Hourly data starting at midnight on Monday 2 January 2023
make_hourly <- function(nox) {
  data.frame(
    date = as.POSIXct("2023-01-02", tz = "GMT") + 3600 * (seq_along(nox) - 1),
    nox = nox
  )
}
flags <- function(...) {
  selectRunning(..., threshold = 500, run.len = 3)$criterion == "yes"
}

test_that("missing values end a run", {
  expect_equal(
    flags(make_hourly(c(600, 600, NA, 600, 600, 600))),
    c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE)
  )
})

test_that("gaps in the dates are filled, and end a run", {
  gap <- make_hourly(rep(600, 6))[-3, ]
  out <- selectRunning(gap, threshold = 500, run.len = 3)

  expect_equal(out$date, make_hourly(1:6)$date)
  expect_equal(out$nox, c(600, 600, NA, 600, 600, 600))
  expect_equal(out$criterion, rep(c("no", "yes"), each = 3))
  expect_equal(
    selectRunning(gap, threshold = 500, run.len = 3, mode = "filter")$date,
    gap$date[3:5]
  )
})

test_that("data don't need to be in date order", {
  expect_equal(
    selectRunning(syn[nrow(syn):1, ], run.len = 6),
    selectRunning(syn, run.len = 6),
    ignore_attr = TRUE
  )
})

test_that("runs are found separately for each site", {
  sites <- dplyr::bind_rows(
    a = make_hourly(c(600, 600, 50, 50)),
    b = make_hourly(c(600, 600, 600, 50))[-4, ],
    c = make_hourly(rep(600, 4))[-2, ],
    .id = "site"
  )
  out <- selectRunning(sites, threshold = 500, run.len = 3, type = "site")

  expect_equal(as.character(out$site), rep(c("a", "b", "c"), c(4, 3, 4)))
  expect_equal(out$criterion == "yes", rep(c(FALSE, TRUE, FALSE), c(4, 3, 4)))
  expect_error(selectRunning(sites), "Duplicate dates")
})

test_that("date-based types don't add rows or change labels", {
  for (type in c("weekday", "season", "hour")) {
    out <- selectRunning(dat, threshold = 100, type = type)

    expect_equal(out$date, dat$date)
    expect_equal(out$nox, dat$nox)
    expect_equal(out[[type]], cutData(dat, type)[[type]])
  }
})

test_that("rows filling a gap get the right date-based type", {
  days <- make_hourly(rep(600, 72))[-(20:30), ]
  out <- selectRunning(days, threshold = 500, type = "weekday")

  expect_equal(nrow(out), 72)
  expect_equal(
    as.character(out$weekday),
    rep(c("Monday", "Tuesday", "Wednesday"), each = 24)
  )
})

test_that("runs end when the type changes", {
  # 4 hours either side of midnight
  x <- make_hourly(rep(c(50, 600, 50), c(20, 8, 20)))

  expect_equal(sum(selectRunning(x, run.len = 8)$criterion == "yes"), 8)
  expect_equal(
    sum(selectRunning(x, run.len = 5, type = "weekday")$criterion == "yes"),
    0
  )
})

test_that("type = 'hour' finds runs of the same hour on consecutive days", {
  # high at 08:00 on days 1-3 and 5, and at 09:00 on day 1
  x <- make_hourly(rep(50, 24 * 5))
  x$nox[c(9, 33, 57, 105, 10)] <- 600
  out <- selectRunning(x, run.len = 3, type = "hour")

  expect_equal(which(out$criterion == "yes"), c(9, 33, 57))
})

test_that("types cut from values only join neighbouring rows", {
  x <- make_hourly(rep(600, 8))
  x$o3 <- c(1, 1, 9, 9, 1, 1, 9, 9)
  out <- selectRunning(x, run.len = 3, type = "o3", n.levels = 2)

  expect_equal(nrow(out), 8)
  expect_true(all(out$criterion == "no"))
})

test_that("site and date-based types can be combined", {
  sites <- dplyr::bind_rows(a = dat, b = dat[-(100:200), ], .id = "site")
  out <- selectRunning(sites, threshold = 100, type = c("site", "weekday"))

  expect_equal(nrow(out), 2 * nrow(dat))
  expect_equal(
    out$criterion[out$site == "a"],
    selectRunning(dat, threshold = 100, type = "weekday")$criterion
  )
})

# --- Output column -----------------------------------------------------------

test_that("an existing flag column is replaced", {
  once <- selectRunning(dat, threshold = 100)
  twice <- selectRunning(once, threshold = 200)

  expect_named(twice, names(once))
  expect_equal(twice, selectRunning(dat, threshold = 200))
})

test_that("name can't replace a column which is used", {
  expect_error(selectRunning(dat, name = "nox"), "can't be")
  expect_error(selectRunning(dat, name = "date"), "can't be")
  expect_error(
    selectRunning(dat, name = "season", type = "season"),
    "can't be"
  )
})

# --- Comparisons and arguments -----------------------------------------------

test_that("all column names can be used", {
  odd <- stats::setNames(syn, c("date", "NOx ug/m3"))
  expect_equal(
    selectRunning(odd, pollutant = "NOx ug/m3")$criterion,
    selectRunning(syn)$criterion
  )
})

test_that("threshold is compared exactly", {
  x <- make_hourly(rep(2 / 3, 3))
  for (criterion in c(">=", "<=", "==")) {
    out <- selectRunning(
      x,
      criterion = criterion,
      threshold = 2 / 3,
      run.len = 3
    )
    expect_equal(out$criterion, rep("yes", 3))
  }
})

test_that("invalid arguments are errors", {
  expect_error(selectRunning(dat, threshold = NA), "threshold")
  expect_error(selectRunning(dat, threshold = c(1, 2)), "threshold")
  expect_error(selectRunning(dat, run.len = NA), "run.len")
  expect_error(selectRunning(dat, run.len = 0), "run.len")
  expect_error(selectRunning(dat, run.len = 2.5), "run.len")
  expect_error(selectRunning(dat, result = "yes"), "result")
  expect_error(selectRunning(dat, name = c("a", "b")), "name")
  expect_error(selectRunning(dat, pollutant = c("nox", "no2")), "pollutant")
  expect_error(selectRunning(dat, pollutant = "nope"), "Can't find")
})
