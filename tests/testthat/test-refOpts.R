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

test_that("zones shade between consecutive intercepts", {
  zones <- refOpts(c(0, 20, 40, 60), method = "zone")
  expect_length(zones$colour, 3)
  layers <- layer_ref(zones, "y", "numeric", "numeric")
  expect_length(layers, 3)
  expect_equal(layers[[2]]$data$ymin, 20)
  expect_equal(layers[[2]]$data$ymax, 40)

  expect_error(
    layer_ref(refOpts(1, method = "zone"), "y", "numeric", "numeric"),
    "at least two"
  )
  expect_error(
    layer_ref(refOpts(c(3, 1, 2), method = "zone"), "y", "numeric", "numeric"),
    "increasing order"
  )
  expect_error(
    layer_ref(
      refOpts(c(0, 1, 2), method = "zone", label = "a"),
      "y",
      "numeric",
      "numeric"
    ),
    "one `label` per zone"
  )
})

test_that("bands and zones can be open-ended, but lines can't", {
  layers <- layer_ref(
    refOpts(c(40, Inf), method = "band"),
    "y",
    "numeric",
    "numeric"
  )
  expect_equal(layers[[1]]$data$ymax, Inf)

  layers <- layer_ref(
    refOpts(c("2002-01-01", Inf), method = "band"),
    "x",
    type = "datetime",
    other_type = "numeric",
    tz = "GMT"
  )
  expect_equal(as.numeric(layers[[1]]$data$xmax), Inf)

  layers <- layer_ref(
    refOpts(c("-Inf", "1/1/2002"), method = "zone"),
    "x",
    type = "date",
    other_type = "numeric"
  )
  expect_equal(as.numeric(layers[[1]]$data$xmin), -Inf)
  expect_equal(layers[[1]]$data$xmax, as.Date("2002-01-01"))

  expect_error(
    layer_ref(refOpts(c(1, Inf)), "y", "numeric", "numeric"),
    "can't be at an infinite"
  )
})

test_that("bands and zones have no border unless linewidth is set", {
  layers <- layer_ref(
    refOpts(c(0, 20, 40), method = "zone"),
    "y",
    "numeric",
    "numeric"
  )
  expect_true(is.na(layers[[1]]$aes_params$colour))

  layers <- layer_ref(
    refOpts(c(0, 20), method = "band", linewidth = 1, colour = "red"),
    "y",
    "numeric",
    "numeric"
  )
  expect_equal(layers[[1]]$aes_params$colour, "red")
})

test_that("rugs mark each intercept at the plot edge", {
  layers <- layer_ref(
    refOpts(c(10, 20), method = "rug", colour = c("red", "blue")),
    "y",
    "numeric",
    "numeric"
  )
  expect_length(layers, 2)
  expect_s3_class(layers[[1]]$geom, "GeomRug")
  expect_equal(layers[[1]]$geom_params$sides, "l")
  expect_equal(layers[[2]]$aes_params$colour, "blue")

  layers <- layer_ref(
    refOpts("1/6/2002", method = "rug"),
    "x",
    type = "datetime",
    other_type = "numeric",
    tz = "GMT"
  )
  expect_equal(layers[[1]]$geom_params$sides, "b")
  expect_equal(
    layers[[1]]$data$x,
    as.POSIXct("2002-06-01", tz = "GMT")
  )

  expect_error(
    layer_ref(refOpts(c(1, Inf), method = "rug"), "y", "numeric", "numeric"),
    "rugs can't be at an infinite"
  )
})

test_that("`side` controls which edge rugs are drawn on", {
  sides <- function(ref, which) {
    layer_ref(ref, which, "numeric", "numeric")[[1]]$geom_params$sides
  }
  expect_equal(sides(refOpts(1, method = "rug", side = "top"), "x"), "t")
  expect_equal(sides(refOpts(1, method = "rug", side = "both"), "x"), "bt")
  expect_equal(sides(refOpts(1, method = "rug", side = "right"), "y"), "r")
  expect_equal(sides(refOpts(1, method = "rug", side = "both"), "y"), "lr")

  expect_error(
    sides(refOpts(1, method = "rug", side = "left"), "x"),
    "`ref.x` rugs can be drawn on"
  )
  expect_error(refOpts(1, method = "rug", side = "middle"), "must be one of")
  expect_warning(refOpts(1, side = "top"), "only used when")
})
