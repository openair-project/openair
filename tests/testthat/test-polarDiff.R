# polarDiff tests — plot = FALSE throughout
# Two GAM surface fits (before + after) make this slow; skip on CRAN
if (!identical(Sys.getenv("NOT_CRAN"), "true")) {
  return()
}

# Use two short, non-overlapping periods as before/after
before <- selectByDate(mydata, year = 2002, month = 1:2)
after <- selectByDate(mydata, year = 2003, month = 1:2)

# Shared result
pd <- polarDiff(before, after, pollutant = "nox", plot = FALSE)

# --- Return value structure --------------------------------------------------

test_that("polarDiff returns a list with plot, data and call components", {
  expect_true(all(c("plot", "data", "call") %in% names(pd)))
  expect_s3_class(pd$plot, "ggplot")
  expect_s3_class(pd$data, "data.frame")
})

# --- Data content ------------------------------------------------------------

test_that("$data has u, v, after, before, nox, ws and wd columns", {
  expect_true(all(
    c("u", "v", "after", "before", "nox", "ws", "wd") %in%
      names(pd$data)
  ))
})

test_that("difference column equals after minus before", {
  d <- pd$data
  ok <- !is.na(d$after) & !is.na(d$before) & !is.na(d$nox)
  expect_equal(d$nox[ok], d$after[ok] - d$before[ok], tolerance = 1e-9)
})

test_that("difference values can be negative (surface can go either way)", {
  non_na <- pd$data$nox[!is.na(pd$data$nox)]
  expect_true(any(non_na < 0) || any(non_na > 0))
})

test_that("wd is in [0, 360]", {
  non_na <- pd$data$wd[!is.na(pd$data$wd)]
  expect_true(all(non_na >= 0 & non_na <= 360))
})

test_that("ws (x) is non-negative", {
  non_na <- pd$data$ws[!is.na(pd$data$ws)]
  expect_true(all(non_na >= 0))
})

# --- different pollutant -----------------------------------------------------

test_that("changing pollutant to 'no2' produces a result with an 'no2' column", {
  pd_no2 <- polarDiff(before, after, pollutant = "no2", plot = FALSE)
  expect_true("no2" %in% names(pd_no2$data))
  expect_false("nox" %in% names(pd_no2$data))
})

test_that("compass.points and angle.scale are passed to the final plot", {
  p <- polarDiff(
    before,
    after,
    compass.points = 8,
    angle.scale = 45,
    plot = FALSE
  )
  built <- ggplot2::ggplot_build(p$plot)
  expect_equal(
    built$layout$panel_scales_x[[1]]$get_breaks(),
    seq(0, 315, 45)
  )
  expect_true("NE" %in% unlist(lapply(built$data, \(d) d$label)))
  expect_equal(p$plot$coordinates$r_axis_inside, 45)
})

test_that("display options such as theme are passed to the final plot", {
  p <- polarDiff(before, after, theme = "dark", plot = FALSE)
  expect_false(identical(p$plot$theme, pd$plot$theme))
})

test_that("theme sets the diverging colours, unless cols is given", {
  fill_at <- function(p, z) {
    ggplot2::ggplot_build(p$plot)$plot$scales$get_scales("fill")$map(z)
  }
  dark <- polarDiff(before, after, theme = "dark", plot = FALSE)
  # berlin has a dark midpoint; the default vik a light one
  expect_lt(sum(grDevices::col2rgb(fill_at(dark, 0))), 100)
  expect_gt(sum(grDevices::col2rgb(fill_at(pd, 0))), 600)

  dark_cols <- polarDiff(
    before,
    after,
    theme = "dark",
    cols = "vik",
    plot = FALSE
  )
  expect_gt(sum(grDevices::col2rgb(fill_at(dark_cols, 0))), 600)
})

test_that("polarDiff errors clearly with more than one type", {
  expect_error(
    polarDiff(before, after, type = c("season", "weekend"), plot = FALSE),
    "at most 1"
  )
})

test_that("breaks bins the difference, not the before/after surfaces", {
  pd_breaks <- polarDiff(
    before,
    after,
    pollutant = "nox",
    breaks = c(-50, 0, 50),
    plot = FALSE
  )
  expect_s3_class(pd_breaks$plot, "ggplot")
  expect_true(is.numeric(pd_breaks$data$nox))
  expect_true(is.factor(ggplot2::ggplot_build(pd_breaks$plot)$plot$data$z))
})

test_that("key options are used", {
  p <- polarDiff(
    before,
    after,
    key.title = "my title",
    key.position = "bottom",
    auto.text = FALSE,
    plot = FALSE
  )
  expect_equal(ggplot2::get_labs(p$plot)$fill, "my title")
  expect_equal(p$plot$theme$legend.position, "bottom")
  expect_error(polarDiff(before, after, key.position = "rigth"), "key.position")
})

test_that("k is used for the before/after surfaces", {
  # `k` isn't partially matched to `key`, `key.title`, etc.
  p <- polarDiff(before, after, k = 20, plot = FALSE)
  expect_false(isTRUE(all.equal(p$data$before, pd$data$before)))
})
