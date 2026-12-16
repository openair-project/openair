# windflowOpts() / layer_windflow() tests — plot = FALSE throughout
dat <- selectByDate(mydata, year = 2003, month = 1)

# does the rendered plot actually draw a legend box? (get_guide_data() returns
# key data even when `legend.position = "none"`)
draws_legend <- function(p) {
  g <- suppressWarnings(ggplot2::ggplotGrob(p))
  boxes <- g$grobs[grepl("guide-box", g$layout$name)]
  any(!purrr::map_lgl(boxes, \(x) inherits(x, "zeroGrob")))
}

test_that("windflowOpts() defaults to no legend", {
  opts <- windflowOpts()
  expect_false(opts$legend)
  expect_null(opts$legend.title)
  expect_false(resolve_windflow_opts(TRUE)$legend)
  expect_true(resolve_windflow_opts(list(legend = TRUE))$legend)
})

test_that("windflow legend is absent by default", {
  p <- trendLevel(dat, windflow = TRUE, plot = FALSE)$plot
  expect_null(ggplot2::get_guide_data(p, "ws"))
})

test_that("windflow legend shows wind speed breaks when requested", {
  p <- trendLevel(
    dat,
    windflow = windflowOpts(legend = TRUE, legend.title = "wind speed"),
    plot = FALSE
  )$plot
  key <- ggplot2::get_guide_data(p, "ws")
  expect_s3_class(key, "data.frame")
  expect_gt(nrow(key), 1)
  # labels are wind speeds, arrow lengths (cm) increase with them
  ws_range <- range(dat$ws, na.rm = TRUE)
  expect_true(all(key$.value >= 0 & key$.value <= ws_range[2]))
  expect_true(all(diff(key$ws) > 0))
  expect_equal(ggplot2::get_labs(p)$ws, quickText("wind speed"))
  # renders without error
  expect_no_error(ggplot2::ggplotGrob(p))
})

test_that("windflow arrow length is proportional to wind speed", {
  p <- timePlot(
    dat,
    pollutant = "nox",
    windflow = windflowOpts(legend = TRUE, range = c(0, 2)),
    plot = FALSE
  )$plot
  key <- suppressWarnings(ggplot2::get_guide_data(p, "ws"))
  # lengths (cm) / wind speeds should be constant, and 0 isn't a key
  expect_true(all(key$.value > 0))
  ratio <- key$ws / key$.value
  expect_equal(ratio, rep(ratio[1], length(ratio)))
  expect_equal(ratio[1], 2 / max(dat$ws, na.rm = TRUE))
})

test_that("windflow legend title respects auto.text", {
  opts <- windflowOpts(legend = TRUE)
  p <- trendLevel(dat, windflow = opts, plot = FALSE)$plot
  expect_equal(ggplot2::get_labs(p)$ws, quickText("ws"))
  p <- trendLevel(dat, windflow = opts, auto.text = FALSE, plot = FALSE)$plot
  expect_equal(ggplot2::get_labs(p)$ws, "ws")
  p <- timePlot(
    dat,
    pollutant = "nox",
    windflow = windflowOpts(legend = TRUE, legend.title = "ws (m/s)"),
    plot = FALSE
  )$plot
  # NB: warning is about missing ws/wd in the data
  expect_equal(suppressWarnings(ggplot2::get_labs(p))$ws, quickText("ws (m/s)"))
})

test_that("windflow legend only contains windflow arrows", {
  p <- trendLevel(
    dat,
    windflow = windflowOpts(legend = TRUE),
    plot = FALSE
  )$plot
  # the tile layer must not draw into the ws legend (nor arrows into fill)
  built <- ggplot2::ggplot_build(p)
  guides <- built@plot@guides
  ws_guide <- guides$params[[which(guides$aesthetics == "ws")]]
  expect_length(ws_guide$decor, 1L)
  expect_no_error(ggplot2::ggplotGrob(p))
})

test_that("windflow legend is drawn in timePlot, calendarPlot and scatterPlot", {
  opts <- windflowOpts(legend = TRUE)
  # single series: these hide their own legend, but must keep the windflow one
  plots <- list(
    timePlot(dat, pollutant = "nox", windflow = opts, plot = FALSE)$plot,
    calendarPlot(dat, pollutant = "o3", windflow = opts, plot = FALSE)$plot,
    scatterPlot(dat, x = "nox", y = "no2", windflow = opts, plot = FALSE)$plot
  )
  # NB: warnings are about missing ws/wd in the data, not the legend
  for (p in plots) {
    expect_s3_class(
      suppressWarnings(ggplot2::get_guide_data(p, "ws")),
      "data.frame"
    )
    expect_true(draws_legend(p))
  }
})

test_that("single-series timePlot and scatterPlot still have no legend", {
  expect_false(draws_legend(
    timePlot(dat, pollutant = "nox", windflow = TRUE, plot = FALSE)$plot
  ))
  expect_false(draws_legend(
    scatterPlot(dat, x = "nox", y = "no2", windflow = TRUE, plot = FALSE)$plot
  ))
})

test_that("timeVariation windflow legend requires fixed limits", {
  expect_error(
    timeVariation(
      dat,
      pollutant = "nox",
      windflow = windflowOpts(legend = TRUE),
      plot = FALSE
    ),
    "limits"
  )
  expect_error(
    timeVariation(
      dat,
      pollutant = "nox",
      windflow = windflowOpts(legend = TRUE, limits = c(0, NA)),
      plot = FALSE
    ),
    "limits"
  )
  out <- timeVariation(
    dat,
    pollutant = "nox",
    windflow = windflowOpts(legend = TRUE, limits = c(0, 10)),
    plot = FALSE
  )
  expect_s3_class(out, "openair")
  # no legend, no limits needed
  expect_no_error(
    timeVariation(dat, pollutant = "nox", windflow = TRUE, plot = FALSE)
  )
})

test_that("timePlot windflow works with group = TRUE and no type", {
  out <- timePlot(
    dat,
    pollutant = c("nox", "no2"),
    group = TRUE,
    avg.time = "day",
    windflow = TRUE,
    plot = FALSE
  )
  expect_no_error(ggplot2::ggplotGrob(out$plot))
})

test_that("windflowOpts() validates its inputs", {
  expect_error(windflowOpts(limits = 5), "length 2")
  expect_error(windflowOpts(range = c(-1, 1)), "non-negative")
  expect_error(windflowOpts(legend = "yes"), "legend")
  expect_no_error(windflowOpts(limits = c(0, NA), range = c(0, 1)))
})

test_that("plain windflow lists are resolved without partial matching", {
  expect_false(resolve_windflow_opts(list(legend.title = "Wind"))$legend)
  expect_equal(
    suppressWarnings(resolve_windflow_opts(list(scale = 2)))$range,
    c(0.2, 2)
  )
  expect_warning(
    resolve_windflow_opts(list(colr = "red")),
    "unknown `windflow` option"
  )
})
