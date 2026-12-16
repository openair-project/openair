if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# deprecated arguments still work, with a {lifecycle} warning naming the
# function and argument
dat <- selectByDate(mydata, year = 2003, month = 1)

test_that("deprecate_arg() names the calling function", {
  f <- function() deprecate_arg("3.0.0", "old", with = "new")
  lifecycle::expect_deprecated(f(), "`old` argument of `f\\(\\)`")
  lifecycle::expect_deprecated(f(), "`new` argument")
})

test_that("deprecate_arg() still works if the function's name isn't known", {
  f <- function() deprecate_arg("3.0.0", "old", with = "new")
  lifecycle::expect_deprecated(do.call(f, list()), "The `old` argument")
})

test_that("`key` is deprecated, and `key = FALSE` still removes the legend", {
  lifecycle::expect_deprecated(
    pf <- polarFreq(dat, key = FALSE, plot = FALSE),
    "`key` argument of `polarFreq\\(\\)`"
  )
  expect_equal(pf$plot$theme$legend.position, "none")
})

test_that("`key.header`/`key.footer` are deprecated, and set the key title", {
  lifecycle::expect_deprecated(
    pf <- polarFreq(dat, key.header = "a", key.footer = "b", plot = FALSE),
    "`key.header` argument of `polarFreq\\(\\)`"
  )
  expect_equal(format(pf$plot$labels$fill), format(quickText("a\nb")))
})

test_that("`labels` alongside `breaks` is deprecated", {
  lifecycle::expect_deprecated(
    polarFreq(
      dat,
      breaks = c(0, 10, 50, 1000),
      labels = c("low", "mid", "high"),
      plot = FALSE
    ),
    "`labels` argument of `polarFreq\\(\\)`"
  )
})

test_that("calendarPlot()'s `annotate = 'ws'` and `col.arrow` are deprecated", {
  lifecycle::expect_deprecated(
    calendarPlot(dat, "nox", annotate = "ws", plot = FALSE),
    "annotate"
  )
  lifecycle::expect_deprecated(
    calendarPlot(dat, "nox", windflow = TRUE, col.arrow = "red", plot = FALSE),
    "`col.arrow` argument of `calendarPlot\\(\\)`"
  )
})

test_that("corPlot()'s `lower` is deprecated", {
  lifecycle::expect_deprecated(
    corPlot(dat, lower = TRUE, plot = FALSE),
    "`lower` argument of `corPlot\\(\\)`"
  )
})

test_that("timeVariation()'s `month.last` is deprecated", {
  lifecycle::expect_deprecated(
    timeVariation(dat, "nox", month.last = TRUE, B = 5, plot = FALSE),
    "`month.last` argument of `timeVariation\\(\\)`"
  )
})

test_that("lattice-style `windflow` options are deprecated", {
  lifecycle::expect_deprecated(
    timePlot(dat, "nox", windflow = list(col = "red"), plot = FALSE),
    "Lattice-style `windflow` options"
  )
})
