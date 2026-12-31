# check_data_frame() tests

test_that("check_data_frame() names the argument and function in errors", {
  f <- function(mydata) check_data_frame(mydata)
  expect_no_error(f(data.frame()))
  err <- expect_error(f("a"), "`mydata` must be a data frame, not a string")
  expect_equal(conditionCall(err)[[1]], quote(f))
  expect_error(f(NULL), "not NULL")
})

test_that("every function which takes data checks it is a data frame", {
  for (fn in getNamespaceExports("openair")) {
    f <- getExportedValue("openair", fn)
    if (!is.function(f)) {
      next
    }
    arg <- names(formals(f))[1]
    if (!arg %in% c("mydata", "traj") && fn != "cutData") {
      next
    }
    for (x in list("a", as.list(mydata[1:5, ]), as.matrix(mydata[1:5, 2:4]))) {
      expect_error(
        f(x),
        paste0("`", arg, "` must be a data frame"),
        fixed = TRUE,
        info = fn
      )
    }
  }

  expect_error(polarDiff("a", mydata), "`before` must be a data frame")
  expect_error(polarDiff(mydata, "a"), "`after` must be a data frame")

  # `after` is optional in polarCluster()
  for (x in list("a", TRUE, as.list(mydata[1:5, ]))) {
    expect_error(polarCluster(mydata, after = x), "`after` must be a data frame")
  }
})
