test_that("character dates are read like selectByDate()", {
  layers <- layer_ref(
    c("1/6/2002", "2003-06-01 12:00"),
    which = "x",
    type = "datetime",
    other_type = "numeric",
    tz = "Etc/GMT-1"
  )
  x <- c(layers[[1]]$data$xintercept, layers[[2]]$data$xintercept)
  expect_equal(
    x,
    as.POSIXct(c("2002-06-01 00:00", "2003-06-01 12:00"), tz = "Etc/GMT-1")
  )

  layers <- layer_ref("1/6/2002", "x", type = "date", other_type = "numeric")
  expect_equal(layers[[1]]$data$xintercept, as.Date("2002-06-01"))

  expect_error(
    layer_ref("13/13/2002", "x", type = "datetime", other_type = "numeric"),
    "Could not parse `ref.x`"
  )
})

test_that("errors name the right argument", {
  expect_error(
    suppressWarnings(layer_ref("abc", "y", "numeric", "numeric")),
    "`ref.y` must be numeric"
  )
  expect_error(
    layer_ref(refOpts(1:3, method = "band"), "y", "numeric", "numeric"),
    "`ref.y` needs an even number"
  )
})

test_that("plain lists work, and unknown options warn", {
  layers <- layer_ref(list(h = 10, col = "red"), "y", "numeric", "numeric")
  expect_equal(layers[[1]]$aes_params$colour, "red")
  expect_warning(
    layer_ref(list(h = 10, lyt = 2), "y", "numeric", "numeric"),
    "unknown `ref.y` option"
  )
})

test_that("bands are made from pairs of intercepts", {
  layers <- layer_ref(
    refOpts(c(1, 2, 3, 4), method = "band"),
    "y",
    "numeric",
    "numeric"
  )
  expect_length(layers, 2)
})
