# check_fraction() and single column tests

test_that("check_fraction() accepts fractions", {
  expect_no_error(check_fraction(c(0.5, 0.95, 1)))
  expect_no_error(check_fraction(0.95, single = TRUE))
})

test_that("check_fraction() rejects anything else", {
  for (x in list("a", NULL, NA, numeric(), 0, -1, 1.5, c(0.5, NA))) {
    expect_error(check_fraction(x), "`x` must be one or more numbers")
  }
  expect_error(check_fraction(c(0.5, 0.9), single = TRUE), "a single number")
})

test_that("check_fraction() suggests a fix for percentages", {
  expect_error(check_fraction(95), "Did you mean 0.95?", fixed = TRUE)
  err <- expect_error(check_fraction(-1))
  expect_no_match(conditionMessage(err), "Did you mean")
})

# --- Use in functions --------------------------------------------------------

dat <- mydata[1:200, ]

test_that("percentages are errors where fractions are needed", {
  expect_error(bootMeanDF(1:50, conf.int = 95), "Did you mean")
  expect_error(binData(dat, conf.int = 95), "Did you mean")
  expect_error(variationPlot(dat, conf.int = c(75, 95)), "Did you mean")
  expect_error(timeVariation(dat, conf.int = 95), "Did you mean")
  expect_error(TheilSen(dat, alpha = 5), "Did you mean")
})

test_that("arguments which take one column say so", {
  two <- c("nox", "no2")
  one <- function(arg) paste0("`", arg, "` must be a single string")

  expect_error(scatterPlot(dat, x = two), one("x"))
  expect_error(scatterPlot(dat, y = two), one("y"))
  expect_error(scatterPlot(dat, z = two), one("z"))
  expect_error(runRegression(dat, x = two), one("x"))
  expect_error(runRegression(dat, y = two), one("y"))
  expect_error(binData(dat, bin = two), one("bin"))
  expect_error(binData(dat, uncer = two), one("uncer"))
  expect_error(timeProp(dat, proportion = two), one("proportion"))
  expect_error(variationPlot(dat, x = two), one("x"))

  for (f in list(modStats, conditionalQuantile, conditionalEval)) {
    expect_error(f(dat, obs = two), one("obs"))
    expect_error(f(dat, mod = two), one("mod"))
  }
  expect_error(TaylorDiagram(dat, obs = two), one("obs"))
  expect_error(TaylorDiagram(dat, mod = c(two, "o3")), "one or two column")

  for (f in list(windRose, polarFreq, percentileRose)) {
    expect_error(f(dat, ws = two), one("ws"))
    expect_error(f(dat, wd = two), one("wd"))
  }
  for (f in list(polarPlot, polarCluster, polarAnnulus)) {
    expect_error(f(dat, wd = two), one("wd"))
  }
  expect_error(polarPlot(dat, x = two), one("x"))
  expect_error(polarCluster(dat, x = two), one("x"))
  expect_error(polarDiff(dat, dat, x = two), one("x"))
  expect_error(trajLevel(dat, pollutant = two), one("pollutant"))
  expect_error(trajPlot(dat, pollutant = two), "`pollutant` must be")
})
