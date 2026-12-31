# check_flags() tests

test_that("check_flags() accepts TRUE and FALSE", {
  a <- TRUE
  b <- FALSE
  expect_no_error(check_flags(a, b))
})

test_that("check_flags() names the argument and function in errors", {
  f <- function(smooth = TRUE, plot = TRUE) check_flags(smooth, plot)
  err <- expect_error(f(plot = "yes"), "`plot` must be `TRUE` or `FALSE`, not")
  expect_equal(conditionCall(err)[[1]], quote(f))

  for (x in list(NA, NULL, 1, "TRUE", c(TRUE, FALSE), logical())) {
    expect_error(f(smooth = x), "`smooth` must be `TRUE` or `FALSE`")
  }
})

test_that("check_flags() only allows NULL if null = TRUE", {
  x <- NULL
  expect_no_error(check_flags(x, null = TRUE))
  x <- NA
  expect_error(check_flags(x, null = TRUE), "`TRUE`, `FALSE` or `NULL`")
})

# --- Use in functions --------------------------------------------------------

# arguments with a default of TRUE or FALSE which can also be something else
not_flags <- list(
  timePlot = c("group", "step"),
  importADMS = "add.prefixes"
)

test_that("every TRUE/FALSE argument in openair is checked", {
  # so lifecycle and discontinued function messages don't get in the way
  rlang::local_options(lifecycle_verbosity = "quiet")
  dat <- mydata[1:100, ]

  for (fn in getNamespaceExports("openair")) {
    f <- getExportedValue("openair", fn)
    if (!is.function(f)) {
      next
    }
    args <- formals(f)
    flags <- names(purrr::keep(args, rlang::is_bool))
    flags <- setdiff(flags, c("trans", not_flags[[fn]]))

    # flags are checked before anything is done with these
    inputs <- list(
      mydata = dat,
      x = dat,
      before = dat,
      after = dat,
      traj = dat,
      text = "nox",
      site = "my1",
      year = 2020,
      file = "file.met"
    )
    required <- names(purrr::keep(args, rlang::is_missing))
    inputs <- inputs[intersect(setdiff(required, "..."), names(inputs))]
    if (fn == "importADMS") {
      inputs$file <- "file.met"
    }

    for (flag in flags) {
      expect_error(
        do.call(f, c(inputs, rlang::set_names(list("yes"), flag))),
        paste0("`", flag, "` must be `TRUE` or `FALSE`"),
        fixed = TRUE,
        info = paste0(fn, "(", flag, ")")
      )
    }
  }
})
