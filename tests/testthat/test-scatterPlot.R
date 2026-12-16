if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# scatterPlot tests — plot = FALSE throughout to skip rendering
# Small slice; daily averages reduce point count further for level/hexbin
dat <- selectByDate(mydata, year = 2003, month = 1)
dat_day <- timeAverage(dat, avg.time = "day", progress = FALSE)

# Shared results — method = "scatter" is the workhorse
sp_default <- scatterPlot(dat, x = "nox", y = "no2", plot = FALSE)
sp_z <- scatterPlot(dat, x = "nox", y = "no2", z = "o3", plot = FALSE)
sp_group <- scatterPlot(
  dat,
  x = "nox",
  y = "no2",
  group = "weekend",
  plot = FALSE
)

# --- Return value structure --------------------------------------------------

test_that("scatterPlot returns an openair object with expected components", {
  expect_s3_class(sp_default, "openair")
  expect_named(sp_default, c("plot", "data", "call"))
  expect_s3_class(sp_default$plot, "ggplot")
})

test_that("scatterPlot$data contains at least the x and y columns", {
  expect_true(all(c("nox", "no2") %in% names(sp_default$data)))
})

test_that("scatterPlot$data row count matches input after no averaging", {
  expect_equal(nrow(sp_default$data), nrow(dat))
})

# --- z variable --------------------------------------------------------------

test_that("z column is present in data when z is specified", {
  expect_true("o3" %in% names(sp_z$data))
})

# --- group variable ----------------------------------------------------------

test_that("group column is present in data when group is specified", {
  expect_true("weekend" %in% names(sp_group$data))
})

test_that("group and type cannot overlap", {
  expect_error(
    scatterPlot(
      dat,
      x = "nox",
      y = "no2",
      group = "weekend",
      type = "weekend",
      plot = FALSE
    ),
    regexp = "group"
  )
})

# --- type / faceting ---------------------------------------------------------

test_that("type = 'season' adds a season column to the data", {
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    type = "season",
    plot = FALSE
  )
  expect_true("season" %in% names(result$data))
})

# --- avg.time ----------------------------------------------------------------

test_that("avg.time = 'day' reduces row count to number of days", {
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    avg.time = "day",
    plot = FALSE
  )
  expect_lte(nrow(result$data), 31L)
  expect_gt(nrow(result$data), 1L)
})

# --- method variants ---------------------------------------------------------

test_that("method = 'hexbin' returns an openair object with a ggplot", {
  skip_if_not_installed("hexbin")
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    method = "hexbin",
    plot = FALSE
  )
  expect_s3_class(result, "openair")
  expect_s3_class(result$plot, "ggplot")
})

test_that("method = 'density' returns an openair object with a ggplot", {
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    method = "density",
    plot = FALSE
  )
  expect_s3_class(result, "openair")
  expect_s3_class(result$plot, "ggplot")
})

test_that("method = 'level' requires z; errors without it", {
  expect_error(
    scatterPlot(dat_day, x = "nox", y = "no2", method = "level", plot = FALSE),
    regexp = "z"
  )
})

test_that("method = 'level' returns an openair object when z is supplied", {
  result <- scatterPlot(
    dat_day,
    x = "nox",
    y = "no2",
    z = "o3",
    method = "level",
    plot = FALSE
  )
  expect_s3_class(result, "openair")
  expect_s3_class(result$plot, "ggplot")
})

# --- log scales --------------------------------------------------------------

test_that("log.x = TRUE drops non-positive x values", {
  result <- scatterPlot(dat, x = "nox", y = "no2", log.x = TRUE, plot = FALSE)
  expect_true(all(result$data$nox > 0, na.rm = TRUE))
})

test_that("log.y = TRUE drops non-positive y values", {
  result <- scatterPlot(dat, x = "nox", y = "no2", log.y = TRUE, plot = FALSE)
  expect_true(all(result$data$no2 > 0, na.rm = TRUE))
})

# --- Input validation --------------------------------------------------------

test_that("invalid method raises an error", {
  expect_error(
    scatterPlot(dat, x = "nox", y = "no2", method = "violin", plot = FALSE),
    regexp = "method"
  )
})

# --- Date x-axes -------------------------------------------------------------

test_that("date.format and date.breaks work with Date and POSIXct x-axes", {
  dat_date <- dat_day
  dat_date$date <- as.Date(dat_date$date)

  for (input in list(dat_date, dat_day)) {
    sp_date <- scatterPlot(
      input,
      x = "date",
      y = "nox",
      date.format = "%d %b",
      date.breaks = "1 week",
      plot = FALSE
    )
    built <- ggplot2::ggplot_build(sp_date$plot)
    labels <- built$layout$panel_params[[1]]$x$get_labels()
    labels <- labels[!is.na(labels)]
    expect_true(all(grepl("^[0-9]{2} Jan$", labels)))
  }
})

# =============================================================================
# linear = TRUE — fit coefficients (#454)
# =============================================================================

test_that("linear = TRUE returns a table of fit coefficients", {
  result <- scatterPlot(dat, x = "nox", y = "no2", linear = TRUE, plot = FALSE)
  expect_named(result, c("plot", "data", "call", "fit"))
  expect_s3_class(result$fit, "tbl_df")
  expect_named(
    result$fit,
    c("intercept", "intercept.se", "slope", "slope.se", "r.squared", "n")
  )

  mod <- stats::lm(no2 ~ nox, data = dat)
  expect_equal(result$fit$intercept, unname(coef(mod)[1]))
  expect_equal(result$fit$slope, unname(coef(mod)[2]))
  expect_equal(result$fit$r.squared, summary(mod)$r.squared)
  expect_equal(result$fit$n, stats::nobs(mod))
})

test_that("fit has one row per panel and group", {
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    type = "weekend",
    group = "ws",
    linear = TRUE,
    plot = FALSE
  )
  expect_true(all(c("weekend", "ws") %in% names(result$fit)))
  expect_equal(
    nrow(result$fit),
    nrow(dplyr::distinct(result$fit, .data$weekend, .data$ws))
  )
  expect_gt(nrow(result$fit), 1L)
})

test_that("fit is returned for method = 'hexbin'", {
  skip_if_not_installed("hexbin")
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    method = "hexbin",
    linear = TRUE,
    plot = FALSE
  )
  expect_s3_class(result$fit, "tbl_df")
  expect_equal(nrow(result$fit), 1L)
})

test_that("no fit is returned when linear = FALSE", {
  expect_null(sp_default$fit)
})

test_that("fit labels can be drawn for any variable name", {
  long <- "a long pollutant name for the roadside site nox (ug/m3)"
  quoted <- "site's no2"
  d <- dat
  d[[long]] <- d$nox
  d[[quoted]] <- d$no2
  for (auto.text in c(TRUE, FALSE)) {
    result <- scatterPlot(
      d,
      x = long,
      y = quoted,
      linear = TRUE,
      auto.text = auto.text,
      plot = FALSE
    )
    grDevices::pdf(NULL)
    expect_no_error(suppressWarnings(print(result$plot)))
    grDevices::dev.off()
  }
})

# =============================================================================
# Shared axes, scales and fits
# =============================================================================

test_that("dates can be on the y axis as well as the x axis", {
  result <- scatterPlot(dat, x = "no2", y = "date", plot = FALSE)
  built <- suppressWarnings(ggplot2::ggplot_build(result$plot))
  expect_s3_class(built$layout$panel_scales_y[[1]], "ScaleContinuousDatetime")
})

test_that("hexbin linear fits don't message about the formula", {
  skip_if_not_installed("hexbin")
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    method = "hexbin",
    linear = TRUE,
    plot = FALSE
  )
  expect_no_message(suppressWarnings(ggplot2::ggplot_build(result$plot)))
})

test_that("reference lines work with the density method", {
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    method = "density",
    ref.x = 100,
    plot = FALSE
  )
  geoms <- purrr::map_chr(result$plot$layers, \(l) class(l$geom)[1])
  expect_true("GeomVline" %in% geoms)
  expect_no_error(suppressWarnings(ggplot2::ggplotGrob(result$plot)))
})

test_that("continuous colour scales don't use the qualitative 'hue' palette", {
  skip_if_not_installed("hexbin")
  for (method in c("hexbin", "density")) {
    result <- scatterPlot(
      dat,
      x = "nox",
      y = "no2",
      method = method,
      plot = FALSE
    )
    built <- suppressWarnings(ggplot2::ggplot_build(result$plot))
    fill_scale <- built$plot$scales$get_scales("fill")
    expect_equal(
      fill_scale$palette(c(0, 1)),
      scales::pal_gradient_n(resolve_colour_opts("default", 200))(c(0, 1))
    )
  }
})

test_that("`...` is passed to cutData() for `type`, without averaging", {
  result <- scatterPlot(
    selectByDate(mydata, year = 2003),
    x = "nox",
    y = "no2",
    type = "season",
    hemisphere = "southern",
    plot = FALSE
  )
  expect_true("summer (DJF)" %in% result$data$season)
})

# --- breaks --------------------------------------------------------------------

test_that("breaks bin the z colour scale into a legend", {
  b <- breakOpts(c(0, 10, 20, 100), labels = c("low", "mid", "high"))
  result <- scatterPlot(
    dat,
    x = "nox",
    y = "no2",
    z = "o3",
    breaks = b,
    plot = FALSE
  )
  expect_s3_class(result$data$o3, "factor")
  expect_equal(levels(result$data$o3), c("low", "mid", "high"))

  guides <- ggplot2::ggplot_build(result$plot)$plot$guides$guides
  expect_length(guides, 1L)
  expect_s3_class(guides[[1]], "GuideLegend")
})

test_that("breaks work with the level, hexbin and density methods", {
  skip_if_not_installed("hexbin")
  skip_if_not_installed("KernSmooth")
  b <- c(0, 10, 20, 100)
  results <- list(
    scatterPlot(
      dat_day,
      x = "nox",
      y = "no2",
      z = "o3",
      method = "level",
      breaks = b,
      plot = FALSE
    ),
    scatterPlot(
      tidyr::drop_na(dat, "nox", "no2"),
      x = "nox",
      y = "no2",
      method = "hexbin",
      breaks = c(0, 2, 5, 100),
      plot = FALSE
    ),
    scatterPlot(
      dat,
      x = "nox",
      y = "no2",
      method = "density",
      breaks = 3,
      plot = FALSE
    )
  )
  for (result in results) {
    guides <- ggplot2::ggplot_build(result$plot)$plot$guides$guides
    expect_s3_class(guides[[1]], "GuideLegend")
  }
})

test_that("without breaks, colour scales stay continuous", {
  guides <- ggplot2::ggplot_build(sp_z$plot)$plot$guides$guides
  expect_s3_class(guides[[1]], "GuideColourbar")
})

test_that("limits can have one end set by the data", {
  dat <- selectByDate(mydata, year = 2003, month = 1)
  for (method in c("scatter", "level")) {
    for (limits in list(c(0, NA), c(NA, 30))) {
      p <- suppressWarnings(scatterPlot(
        dat,
        "nox",
        "no2",
        z = "o3",
        method = method,
        limits = limits,
        plot = FALSE
      ))
      expect_s3_class(p$plot, "ggplot")
      expect_false(anyNA(p$plot$scales$get_scales("fill")$limits))
    }
  }
})
