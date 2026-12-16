cut_levels <- function(x, ...) {
  opts <- resolve_break_opts(breakOpts(...), list())
  levels(cut_plot_breaks(x, opts))
}

test_that("user-given breakpoints are not rounded", {
  expect_equal(
    cut_levels(c(1, 12.3, 20), breaks = c(0, 12.5, 25)),
    c("0 to 12.5", "12.5 to 25")
  )
  opts <- resolve_break_opts(c(0, 12.5, 25), list())
  expect_equal(as.character(cut_plot_breaks(12.3, opts)), "0 to 12.5")
})

test_that("breaks are extended to the data at the precision of the breaks", {
  expect_equal(
    cut_levels(c(0.01, 0.37), breaks = c(0, 0.1, 0.2)),
    c("0 to 0.1", "0.1 to 0.4")
  )
  expect_equal(
    cut_levels(c(0.01, 0.3), breaks = c(0, 0.1, 0.2)),
    c("0 to 0.1", "0.1 to 0.3")
  )
  expect_equal(
    cut_levels(c(-3.5, 120), breaks = c(0, 50, 100)),
    c("-4 to 50", "50 to 120")
  )
})

test_that("method = 'width' gives bins of equal width", {
  expect_equal(
    cut_levels(c(3, 47), breaks = 10, method = "width"),
    c("0 to 10", "10 to 20", "20 to 30", "30 to 40", "40 to 50")
  )
  expect_equal(
    cut_levels(c(3, 9), breaks = 2.5, method = "width"),
    c("2.5 to 5", "5 to 7.5", "7.5 to 10")
  )
})

test_that("max.bins works with unsorted breaks", {
  expect_equal(
    cut_levels(1:50, breaks = c(50, 0, 10, 20), max.bins = 2),
    c("0 to 10", "10 to 50")
  )
})

test_that("tied quantiles warn, and mismatched labels error", {
  x <- c(rep(0, 50), 1:10)
  expect_warning(cut_levels(x, breaks = 4), "Only 1 of 4")
  expect_error(
    suppressWarnings(cut_levels(x, breaks = 4, labels = letters[1:4])),
    "4 `labels` given for 1 bin"
  )
  expect_error(cut_levels(rep(3, 5), breaks = 4), "all the data are the same")
})

test_that("breakOpts() validates its inputs", {
  expect_error(breakOpts("a"), "must be a number")
  expect_error(breakOpts(5, method = "wd"), "4, 8, 16 or 32")
  expect_error(breakOpts(2.5), "whole number of bins")
  expect_error(breakOpts(-1, method = "width"), "positive bin width")
  expect_error(breakOpts(max.bins = 0), "max.bins")
  expect_error(breakOpts(dig.lab = 1.5), "dig.lab")
  expect_error(breakOpts(right = NA), "right")
  expect_no_error(breakOpts(c(0, 10.5, 20), max.bins = 2, right = FALSE))
})

test_that("unknown options in plain lists warn", {
  expect_warning(
    resolve_break_opts(list(breaks = 3, label = c("a", "b", "c")), list()),
    "unknown `breaks` option"
  )
  expect_warning(
    resolve_colour_opts(list(scheme = "viridis", alpah = 0.5), 3),
    "unknown `cols` option"
  )
})
