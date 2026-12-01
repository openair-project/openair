dat <- selectByDate(mydata, year = 2003, month = 1:3)

test_that("type = 'wd' uses the compass facet layout", {
  out <- suppressWarnings(
    distPlot(dat, pollutant = "nox", type = "wd", plot = FALSE)
  )
  expect_s3_class(out$plot$facet, "FacetWinddir")

  out <- distPlot(dat, pollutant = "nox", type = "season", plot = FALSE)
  expect_false(inherits(out$plot$facet, "FacetWinddir"))
})

test_that("density shows density for identity and counts when stacked", {
  out <- distPlot(dat, pollutant = "no2", method = "density", plot = FALSE)
  expect_lt(max(ggplot2::layer_data(out$plot)$y), 1)

  out <- distPlot(
    dat,
    pollutant = "no2",
    method = "density",
    group = "weekend",
    position = "stack",
    plot = FALSE
  )
  expect_gt(max(ggplot2::layer_data(out$plot)$y), 1)
})

test_that("log = TRUE removes values <= 0 with a message", {
  dat0 <- dat
  dat0$nox[1:3] <- c(0, -1, 0)
  expect_message(
    out <- distPlot(dat0, pollutant = "nox", log = TRUE, plot = FALSE),
    "Removing 3 values"
  )
  expect_true(all(out$data$x > 0, na.rm = TRUE))
  expect_no_warning(ggplot2::ggplot_build(out$plot))
})

test_that("group = 'pollutant' overlays several pollutants in one panel", {
  out <- distPlot(
    dat,
    pollutant = c("nox", "no2"),
    group = "pollutant",
    type = "season",
    plot = FALSE
  )
  expect_equal(levels(out$data$group), c("nox", "no2"))
  expect_false(any(c("nox", "no2") %in% out$data$type))
})

test_that("returned data keeps the pollutant name", {
  out <- distPlot(dat, pollutant = "no2", plot = FALSE)
  expect_true("pollutant" %in% names(out$data))
  expect_equal(unique(as.character(out$data$pollutant)), "no2")
})

test_that("unused positions fall back to identity with a message", {
  expect_message(
    distPlot(dat, "no2", method = "freqpoly", position = "dodge", plot = FALSE),
    "dodge"
  )
  expect_message(
    distPlot(dat, "no2", method = "ecdf", position = "fill", plot = FALSE),
    "ecdf"
  )
})
