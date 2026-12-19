if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# calendarPlot tests — plot = FALSE throughout to skip rendering
# One year, one month subsample where possible for speed
dat <- selectByDate(mydata, year = 2003)
dat1 <- selectByDate(mydata, year = 2003, month = 1)

# Shared result — covers most structural tests
cp <- calendarPlot(dat, pollutant = "o3", year = 2003, plot = FALSE)

# --- Return value structure --------------------------------------------------

test_that("calendarPlot returns an openair object with expected components", {
  expect_s3_class(cp, "openair")
  expect_named(cp, c("plot", "data", "call"))
  expect_s3_class(cp$plot, "ggplot")
  expect_s3_class(cp$data, "data.frame")
})

test_that("calendarPlot$data has calendar grid columns", {
  expect_true(all(
    c("x", "y", "conc.mat", "date.mat", "date") %in% names(cp$data)
  ))
})

test_that("x is in 1:7 (day of week columns) and y is in 1:6 (week rows)", {
  expect_true(all(cp$data$x %in% 1:7))
  expect_true(all(cp$data$y %in% 1:6))
})

# --- Year / month filtering --------------------------------------------------

test_that("year argument filters data to the requested year", {
  non_na <- cp$data$date[!is.na(cp$data$date)]
  expect_true(all(lubridate::year(non_na) == 2003))
})

test_that("month argument retains only the requested months", {
  cp_months <- calendarPlot(
    dat,
    pollutant = "o3",
    year = 2003,
    month = c(1, 6),
    plot = FALSE
  )
  non_na <- cp_months$data$date[!is.na(cp_months$data$date)]
  expect_true(all(lubridate::month(non_na) %in% c(1, 6)))
})

test_that("12 months of data produces 12 unique cuts labels", {
  n_months <- dplyr::n_distinct(cp$data$cuts, na.rm = TRUE)
  expect_equal(n_months, 12L)
})

# --- Data values -------------------------------------------------------------

test_that("conc.mat values (non-NA) stay within the observed daily range", {
  daily <- timeAverage(dat, avg.time = "day", progress = FALSE)
  obs_range <- range(daily$o3, na.rm = TRUE)
  non_na <- cp$data$conc.mat[!is.na(cp$data$conc.mat)]
  expect_true(all(non_na >= obs_range[1] - 1e-9))
  expect_true(all(non_na <= obs_range[2] + 1e-9))
})

# --- statistic ---------------------------------------------------------------

test_that("statistic = 'max' produces values >= statistic = 'mean'", {
  cp_max <- calendarPlot(
    dat1,
    pollutant = "o3",
    year = 2003,
    month = 1,
    statistic = "max",
    plot = FALSE
  )
  cp_mean <- calendarPlot(
    dat1,
    pollutant = "o3",
    year = 2003,
    month = 1,
    statistic = "mean",
    plot = FALSE
  )

  non_na <- !is.na(cp_max$data$conc.mat) & !is.na(cp_mean$data$conc.mat)
  expect_true(all(
    cp_max$data$conc.mat[non_na] >= cp_mean$data$conc.mat[non_na]
  ))
})

# --- annotate ----------------------------------------------------------------

test_that("annotate options are accepted without error", {
  for (ann in c("date", "value", "none")) {
    expect_no_error(
      calendarPlot(
        dat1,
        pollutant = "o3",
        year = 2003,
        month = 1,
        annotate = ann,
        plot = FALSE
      )
    )
  }
})

# --- categorical scale -------------------------------------------------------

test_that("supplying breaks produces a factor conc.mat column", {
  cp_cat <- calendarPlot(
    dat1,
    pollutant = "o3",
    year = 2003,
    month = 1,
    breaks = breakOpts(
      breaks = c(0, 40, 80, 200),
      labels = c("low", "mid", "high")
    ),
    plot = FALSE
  )
  expect_true(is.factor(cp_cat$data$conc.mat))
  expect_true(all(levels(cp_cat$data$conc.mat) %in% c("low", "mid", "high")))
})

# --- remove.empty ------------------------------------------------------------

test_that("remove.empty = TRUE produces fewer rows than remove.empty = FALSE for sparse data", {
  sparse <- selectByDate(mydata, year = 2003, month = c(1, 6))
  cp_rm <- calendarPlot(
    sparse,
    pollutant = "o3",
    year = 2003,
    remove.empty = TRUE,
    plot = FALSE
  )
  cp_keep <- calendarPlot(
    sparse,
    pollutant = "o3",
    year = 2003,
    remove.empty = FALSE,
    plot = FALSE
  )
  expect_lte(nrow(cp_rm$data), nrow(cp_keep$data))
})

# --- Input validation --------------------------------------------------------

test_that("more than two type values raises an error", {
  expect_error(
    calendarPlot(
      dat,
      pollutant = "o3",
      year = 2003,
      type = c("month", "season", "year"),
      plot = FALSE
    ),
    regexp = "at most 2 values"
  )
})

test_that("two types without 'month' raise an error for several months", {
  expect_error(
    calendarPlot(
      dat,
      pollutant = "o3",
      year = 2003,
      type = c("season", "year"),
      plot = FALSE
    ),
    regexp = "one month, not 12"
  )
})

test_that("two types without 'month' facet a single month", {
  res <- calendarPlot(
    dat1,
    pollutant = "o3",
    type = c("weekend", "season"),
    plot = FALSE
  )
  expect_equal(names(res$plot$facet$params$cols), "weekend")
  expect_equal(names(res$plot$facet$params$rows), "season")
  expect_match(as.character(res$plot$labels$title), "January-2003")
  expect_setequal(levels(droplevels(res$data$cuts)), "January-2003")
})

test_that("type = c('year', type) compares one month across years", {
  dat_jan <- selectByDate(mydata, year = 2002:2003, month = 1)
  res <- calendarPlot(
    dat_jan,
    pollutant = "o3",
    type = c("year", "weekend"),
    plot = FALSE
  )
  expect_match(as.character(res$plot$labels$title), "January")
  # each year's grid only holds that year's dates
  dated <- dplyr::filter(res$data, !is.na(.data$date))
  expect_equal(
    as.character(lubridate::year(dated$date)),
    as.character(dated$year)
  )
})

test_that("w.shift outside [0, 6] raises an error", {
  expect_error(
    calendarPlot(
      dat1,
      pollutant = "o3",
      year = 2003,
      month = 1,
      w.shift = 7,
      plot = FALSE
    ),
    regexp = "w.shift"
  )
})

test_that("non-integer w.shift raises an error", {
  expect_error(
    calendarPlot(
      dat1,
      pollutant = "o3",
      month = 1,
      w.shift = 1.5,
      plot = FALSE
    ),
    regexp = "whole number"
  )
})

# --- Layout and defaults -----------------------------------------------------

test_that("a month starting on the first weekday has no leading padding row", {
  # February 2003 starts on a Saturday, the first column when w.shift = 0
  feb <- calendarPlot(dat, pollutant = "o3", month = 2, plot = FALSE)$data
  first_day <- feb[feb$date == as.Date("2003-02-01") & !is.na(feb$date), ]
  expect_equal(first_day$x, 1L)
  expect_equal(first_day$y, 6L)

  # Monday-first layout: September 2003 starts on a Monday
  sep <- calendarPlot(
    dat,
    pollutant = "o3",
    month = 9,
    w.shift = 2,
    plot = FALSE
  )$data
  first_day <- sep[sep$date == as.Date("2003-09-01") & !is.na(sep$date), ]
  expect_equal(first_day$x, 1L)
  expect_equal(first_day$y, 6L)
})

test_that("cex.date controls the size of the date labels", {
  small <- calendarPlot(
    dat1,
    pollutant = "o3",
    month = 1,
    cex.date = 0.5,
    plot = FALSE
  )
  big <- calendarPlot(
    dat1,
    pollutant = "o3",
    month = 1,
    cex.date = 2,
    plot = FALSE
  )
  size_of <- function(p) max(ggplot2::layer_data(p$plot, 3)$size)
  expect_gt(size_of(big), size_of(small))
})

test_that("missing year picks the earliest year, even in unsorted data", {
  two_years <- selectByDate(mydata, year = 2003:2004, month = 1)
  two_years <- two_years[order(two_years$date, decreasing = TRUE), ]
  expect_warning(
    res <- calendarPlot(two_years, pollutant = "o3", plot = FALSE),
    regexp = "2003"
  )
  expect_true(all(lubridate::year(stats::na.omit(res$data$date)) == 2003))
})

test_that("annotate with windflow warns, but only if annotate was set", {
  expect_warning(
    calendarPlot(
      dat1,
      pollutant = "o3",
      month = 1,
      annotate = "value",
      windflow = TRUE,
      plot = FALSE
    ),
    regexp = "annotate"
  )
  expect_no_warning(
    calendarPlot(
      dat1,
      pollutant = "o3",
      month = 1,
      windflow = TRUE,
      plot = FALSE
    )
  )
  expect_no_warning(
    calendarPlot(
      dat1,
      pollutant = "o3",
      month = 1,
      annotate = "none",
      windflow = TRUE,
      plot = FALSE
    )
  )
})

test_that("remove.empty = FALSE shows the whole year", {
  part <- selectByDate(mydata, year = 2003, month = 3:5)
  keep <- calendarPlot(
    part,
    pollutant = "o3",
    remove.empty = FALSE,
    plot = FALSE
  )
  expect_equal(nlevels(droplevels(keep$data$cuts)), 12L)

  drop <- calendarPlot(part, pollutant = "o3", plot = FALSE)
  expect_equal(nlevels(droplevels(drop$data$cuts)), 3L)

  # `month` still restricts the months shown
  some <- calendarPlot(
    part,
    pollutant = "o3",
    month = c(1, 4),
    remove.empty = FALSE,
    plot = FALSE
  )
  expect_equal(nlevels(droplevels(some$data$cuts)), 2L)
})

test_that("statistic = 'percentile' works without setting percentile", {
  expect_no_error(
    res <- calendarPlot(
      dat1,
      pollutant = "o3",
      month = 1,
      statistic = "percentile",
      auto.text = FALSE,
      plot = FALSE
    )
  )
  expect_equal(res$plot$labels$fill, "95th percentile o3")
})

test_that("percentile key title uses the right ordinal, unless key.title is set", {
  res <- calendarPlot(
    dat1,
    pollutant = "o3",
    month = 1,
    statistic = "percentile",
    percentile = 12,
    auto.text = FALSE,
    plot = FALSE
  )
  expect_equal(res$plot$labels$fill, "12th percentile o3")

  res <- calendarPlot(
    dat1,
    pollutant = "o3",
    month = 1,
    statistic = "percentile",
    key.title = "my title",
    auto.text = FALSE,
    plot = FALSE
  )
  expect_equal(res$plot$labels$fill, "my title")
})

test_that("one type is wrapped when only one month is plotted", {
  res <- calendarPlot(dat1, pollutant = "o3", type = "weekday", plot = FALSE)
  expect_s3_class(res$plot$facet, "FacetWrap")
  expect_equal(names(res$plot$facet$params$facets), "weekday")
  expect_match(as.character(res$plot$labels$title), "January-2003")

  # no type still facets by month, without a title
  res <- calendarPlot(dat1, pollutant = "o3", plot = FALSE)
  expect_null(res$plot$labels$title)
  expect_equal(names(res$plot$facet$params$facets), "cuts")
})

test_that("type = c('month', type) puts the months in the columns", {
  res <- calendarPlot(
    dat,
    pollutant = "o3",
    type = c("month", "weekend"),
    plot = FALSE
  )
  expect_equal(names(res$plot$facet$params$cols), "cuts")
  res <- calendarPlot(dat, pollutant = "o3", type = "weekend", plot = FALSE)
  expect_equal(names(res$plot$facet$params$rows), "cuts")
})

test_that("no data for the requested year raises an error", {
  expect_error(
    calendarPlot(dat, pollutant = "o3", year = 1900, plot = FALSE),
    regexp = "No data"
  )
})

# --- calendar_facets() --------------------------------------------------------

test_that("calendar_facets() lays out every combination of types and months", {
  one <- "January-2003"
  two <- c("January-2003", "February-2003")

  # one month is the title, with the other type(s) as facets
  expect_equal(
    calendar_facets("site", FALSE, one),
    list(facet = "site", title = one)
  )
  expect_equal(
    calendar_facets(c("site", "weekend"), FALSE, one),
    list(facet = c("site", "weekend"), title = one)
  )

  # with nothing else to facet by, months are always facets
  expect_equal(
    calendar_facets(NULL, FALSE, one),
    list(facet = "cuts", title = NULL)
  )
  expect_equal(
    calendar_facets(NULL, FALSE, two),
    list(facet = "cuts", title = NULL)
  )

  # several months are rows, or columns for c("month", type)
  expect_equal(calendar_facets("site", FALSE, two)$facet, c("site", "cuts"))
  expect_equal(calendar_facets("site", TRUE, two)$facet, c("cuts", "site"))

  expect_error(
    calendar_facets(c("site", "weekend"), FALSE, two),
    regexp = "one month, not 2"
  )
})
