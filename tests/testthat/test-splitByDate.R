# splitByDate tests
# Use a small slice of mydata plus a tiny synthetic frame for exact checks
dat <- selectByDate(mydata, year = 2003)

# Shared results
sbd_single <- splitByDate(
  dat,
  dates = "1/7/2003",
  labels = c("before", "after")
)
sbd_multi <- splitByDate(
  dat,
  dates = c("1/4/2003", "1/10/2003"),
  labels = c("early", "mid", "late")
)

# --- Output structure --------------------------------------------------------

test_that("splitByDate returns a data frame with one more column than input", {
  expect_equal(ncol(sbd_single), ncol(dat) + 1L)
  expect_true("split.by" %in% names(sbd_single))
})

test_that("row count is unchanged", {
  expect_equal(nrow(sbd_single), nrow(dat))
})

test_that("custom name argument is used for the new column", {
  result <- splitByDate(
    dat,
    dates = "1/7/2003",
    labels = c("before", "after"),
    name = "period"
  )
  expect_true("period" %in% names(result))
  expect_false("split.by" %in% names(result))
})

test_that("new column is an ordered factor with the supplied labels", {
  expect_true(is.factor(sbd_single$split.by))
  expect_true(is.ordered(sbd_single$split.by))
  expect_equal(levels(sbd_single$split.by), c("before", "after"))
})

# --- Correctness with known split --------------------------------------------

test_that("single split: all rows are labelled 'before' or 'after'", {
  expect_true(all(sbd_single$split.by %in% c("before", "after")))
})

test_that("single split: rows before split date are 'before', on/after are 'after'", {
  split_dt <- as.POSIXct("2003-07-01", tz = "GMT")
  expect_true(all(sbd_single$split.by[dat$date < split_dt] == "before"))
  expect_true(all(sbd_single$split.by[dat$date > split_dt] == "after"))
})

test_that("multiple splits produce correct label for each partition", {
  early_dt <- as.POSIXct("2003-04-01", tz = "GMT")
  late_dt <- as.POSIXct("2003-10-01", tz = "GMT")

  expect_true(all(sbd_multi$split.by[dat$date < early_dt] == "early"))
  expect_true(all(sbd_multi$split.by[dat$date > late_dt] == "late"))
  mid_rows <- dat$date > early_dt & dat$date < late_dt
  expect_true(all(sbd_multi$split.by[mid_rows] == "mid"))
})

test_that("all three labels are present in a three-partition split", {
  expect_setequal(levels(sbd_multi$split.by), c("early", "mid", "late"))
  expect_true(all(c("early", "mid", "late") %in% sbd_multi$split.by))
})

# --- Date input formats ------------------------------------------------------

test_that("YYYY/MM/DD string format is accepted", {
  result <- splitByDate(
    dat,
    dates = "2003/07/01",
    labels = c("before", "after")
  )
  expect_setequal(as.character(unique(result$split.by)), c("before", "after"))
})

test_that("R Date object is accepted as dates argument", {
  result <- splitByDate(
    dat,
    dates = as.POSIXct("2003-07-01", tz = "GMT"),
    labels = c("before", "after")
  )
  expect_true(all(result$split.by %in% c("before", "after")))
})

# --- Synthetic data (Date class, not POSIXct) --------------------------------

test_that("works correctly with a Date-class date column", {
  df <- data.frame(
    date = seq(as.Date("2020-01-01"), as.Date("2020-12-31"), by = "day"),
    x = rnorm(366)
  )
  result <- splitByDate(df, dates = "2020/07/01", labels = c("h1", "h2"))
  expect_true(is.ordered(result$split.by))
  expect_true(all(result$split.by[df$date < as.Date("2020-07-01")] == "h1"))
  expect_true(all(result$split.by[df$date > as.Date("2020-07-01")] == "h2"))
})

# --- Input validation --------------------------------------------------------

test_that("mismatched dates and labels raises an informative error", {
  # 1 date needs exactly 2 labels
  expect_error(
    splitByDate(dat, dates = "1/7/2003", labels = c("only_one")),
    regexp = "mismatch"
  )
  expect_error(
    splitByDate(dat, dates = "1/7/2003", labels = c("a", "b", "c")),
    regexp = "mismatch"
  )
})

# --- Boundary handling (`right`) ---------------------------------------------

test_that("by default (right = TRUE) the split instant is in the earlier partition", {
  split_dt <- as.POSIXct("2003-07-01", tz = "GMT")
  expect_equal(
    as.character(sbd_single$split.by[dat$date == split_dt]),
    "before"
  )
})

test_that("right = FALSE puts the split instant in the later partition", {
  result <- splitByDate(
    dat,
    labels = c("before", "after"),
    dates = "1/7/2003",
    right = FALSE
  )
  split_dt <- as.POSIXct("2003-07-01", tz = "GMT")
  expect_equal(as.character(result$split.by[dat$date == split_dt]), "after")
  expect_true(all(result$split.by[dat$date < split_dt] == "before"))
  expect_true(all(result$split.by[dat$date >= split_dt] == "after"))
})

test_that("right applies to Date-class data", {
  df <- data.frame(date = as.Date("2020-01-01") + 0:4)
  expect_equal(
    as.character(
      splitByDate(df, labels = c("before", "after"), "2020-01-03")$split.by
    ),
    c("before", "before", "before", "after", "after")
  )
  expect_equal(
    as.character(
      splitByDate(
        df,
        labels = c("before", "after"),
        "2020-01-03",
        right = FALSE
      )$split.by
    ),
    c("before", "before", "after", "after", "after")
  )
})

test_that("invalid right raises an error", {
  expect_error(splitByDate(dat, right = NA), "right")
  expect_error(splitByDate(dat, right = "yes"), "right")
})

# --- Date parsing, consistent with selectByDate() ----------------------------

test_that("ISO, slash and dd/mm/yyyy strings, with or without times, agree", {
  ref <- splitByDate(dat, dates = "1/7/2003 12:00:00")$split.by
  expect_equal(splitByDate(dat, dates = "2003-07-01 12:00")$split.by, ref)
  expect_equal(splitByDate(dat, dates = "2003-07-01 12:00:00")$split.by, ref)
  expect_equal(splitByDate(dat, dates = "2003/07/01 12:00")$split.by, ref)
  expect_equal(splitByDate(dat, dates = "1/7/2003 12:00")$split.by, ref)
})

test_that("custom format is used", {
  expect_equal(
    splitByDate(
      dat,
      labels = c("before", "after"),
      dates = "07/01/2003",
      format = "%m/%d/%Y"
    )$split.by,
    sbd_single$split.by
  )
})

test_that("unparseable dates give an informative error", {
  expect_error(splitByDate(dat, dates = "foo"), "Could not parse")
  expect_error(splitByDate(dat, dates = NA), "dates")
})

test_that("a Date split works on POSIXct data, and vice versa", {
  expect_equal(
    splitByDate(
      dat,
      labels = c("before", "after"),
      dates = as.Date("2003-07-01")
    )$split.by,
    sbd_single$split.by
  )
  df <- data.frame(date = as.Date("2020-01-01") + 0:4)
  expect_equal(
    splitByDate(df, dates = as.POSIXct("2020-01-03", tz = "UTC"))$split.by,
    splitByDate(df, dates = "2020-01-03")$split.by
  )
})

test_that("POSIXct dates keep their instant, not their clock time", {
  gmt1 <- dat
  gmt1$date <- lubridate::with_tz(gmt1$date, "Etc/GMT-1")
  split_dt <- as.POSIXct("2003-07-01", tz = "UTC")
  result <- splitByDate(gmt1, labels = c("before", "after"), dates = split_dt)
  expect_true(all(result$split.by[gmt1$date <= split_dt] == "before"))
  expect_true(all(result$split.by[gmt1$date > split_dt] == "after"))
})

test_that("character dates are read in the time zone of the data", {
  gmt1 <- dat
  gmt1$date <- lubridate::with_tz(gmt1$date, "Etc/GMT-1")
  result <- splitByDate(
    gmt1,
    labels = c("before", "after"),
    dates = "2003-07-01"
  )
  split_dt <- as.POSIXct("2003-07-01", tz = "Etc/GMT-1")
  expect_true(all(result$split.by[gmt1$date <= split_dt] == "before"))
  expect_true(all(result$split.by[gmt1$date > split_dt] == "after"))
})

# --- Edge cases --------------------------------------------------------------

test_that("split dates at or beyond the ends of the data work", {
  last <- max(dat$date)
  result <- splitByDate(dat, labels = c("before", "after"), dates = last)
  expect_equal(sum(result$split.by == "after"), 0L)
  expect_equal(levels(result$split.by), c("before", "after"))

  result <- splitByDate(
    dat,
    dates = c("2000-01-01", "2010-01-01"),
    labels = c("a", "b", "c")
  )
  expect_true(all(result$split.by == "b"))
  expect_equal(levels(result$split.by), c("a", "b", "c"))
})

test_that("unsorted or duplicated dates raise an error", {
  expect_error(
    splitByDate(
      dat,
      dates = c("1/10/2003", "1/4/2003"),
      labels = c("a", "b", "c")
    ),
    "increasing"
  )
  expect_error(
    splitByDate(
      dat,
      dates = c("1/4/2003", "1/4/2003"),
      labels = c("a", "b", "c")
    ),
    "increasing"
  )
})

test_that("duplicated labels raise an error", {
  expect_error(splitByDate(dat, labels = c("a", "a")), "unique")
})

test_that("invalid name raises an error", {
  expect_error(splitByDate(dat, name = "date"), "name")
  expect_error(splitByDate(dat, name = c("a", "b")), "name")
})

test_that("missing or invalid date column raises an error", {
  expect_error(splitByDate(data.frame(x = 1)), "date")
  expect_error(splitByDate(data.frame(date = "2003-01-01")), "date")
})

test_that("data are otherwise returned unchanged", {
  input <- dat[c(3, 1, 2), ]
  input$date[2] <- NA
  input$wd[1] <- 0
  input$ws[1] <- -1
  input$nox[1] <- Inf
  input$site <- NA_character_
  input <- dplyr::group_by(input, site)

  result <- splitByDate(input, dates = "1/7/2003")
  expect_equal(dplyr::select(result, -split.by), input)
  expect_true(is.na(result$split.by[2]))
})

# --- Automatic labels --------------------------------------------------------

test_that("labels are generated from dates by default", {
  expect_equal(
    levels(splitByDate(dat, dates = "1/7/2003")$split.by),
    c("before 2003-07-01", "after 2003-07-01")
  )
  expect_equal(
    levels(splitByDate(dat, dates = "1/7/2003", right = FALSE)$split.by),
    c("before 2003-07-01", "after 2003-07-01")
  )
  expect_equal(
    levels(splitByDate(dat, dates = c("2003-04-01", "2003-10-01"))$split.by),
    c("<= 2003-04-01", "2003-04-01 to 2003-10-01", "> 2003-10-01")
  )
  expect_equal(
    levels(
      splitByDate(
        dat,
        dates = c("2003-04-01", "2003-10-01"),
        right = FALSE
      )$split.by
    ),
    c("< 2003-04-01", "2003-04-01 to 2003-10-01", ">= 2003-10-01")
  )
})

test_that("generated labels show times only when needed", {
  expect_equal(
    levels(
      splitByDate(dat, dates = c("2003-04-01", "2003-10-01 12:30"))$split.by
    ),
    c(
      "<= 2003-04-01 00:00",
      "2003-04-01 00:00 to 2003-10-01 12:30",
      "> 2003-10-01 12:30"
    )
  )
  expect_equal(
    levels(splitByDate(dat, dates = "2003-07-01 06:00:30")$split.by),
    c("before 2003-07-01 06:00:30", "after 2003-07-01 06:00:30")
  )
})

test_that("generated labels are in the time zone of the data", {
  gmt1 <- dat
  gmt1$date <- lubridate::with_tz(gmt1$date, "Etc/GMT-1")
  result <- splitByDate(gmt1, dates = as.POSIXct("2003-07-01", tz = "UTC"))
  expect_equal(
    levels(result$split.by),
    c("before 2003-07-01 01:00", "after 2003-07-01 01:00")
  )
})

test_that("generated labels work with Date-class data", {
  df <- data.frame(date = as.Date("2020-01-01") + 0:4)
  expect_equal(
    as.character(splitByDate(df, dates = as.Date("2020-01-03"))$split.by),
    c(rep("before 2020-01-03", 3), rep("after 2020-01-03", 2))
  )
})

test_that("parse errors name the `dates` argument", {
  expect_error(splitByDate(dat, dates = c("2003-01-01", "bar")), "`dates`")
})
