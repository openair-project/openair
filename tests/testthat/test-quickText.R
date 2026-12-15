# quickText() tests

# can the label be drawn? (plotmath only checks an expression when drawing it)
draws <- function(label) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  grid::grid.text(label)
  TRUE
}

# Basics -------------------------------------------------------------------

test_that("auto.text = FALSE and expressions are returned unchanged", {
  expect_identical(quickText("nox", auto.text = FALSE), "nox")
  e <- expression(NO[x])
  expect_identical(quickText(e), e)
})

test_that("plain text is returned as-is, with no trailing space", {
  expect_equal(quickText("count"), expression(paste("count")))
  expect_equal(quickText("% trajectories"), expression(paste("% trajectories")))
  expect_equal(quickText(""), expression(paste("")))
})

test_that("non-character input is shown as text", {
  expect_equal(quickText(NA), expression(paste("NA")))
  expect_equal(quickText(5), expression(paste("5")))
  expect_equal(quickText(c(1, NA)), expression(paste("1"), paste("NA")))
})

test_that("each string gets its own label", {
  expect_equal(
    quickText(c("nox", "count", "o3\nugm-3")),
    c(quickText("nox"), quickText("count"), quickText("o3\nugm-3"))
  )
  expect_equal(quickText(character()), expression())
  expect_equal(quickText(NULL), expression())
  expect_identical(
    quicktext_format(c("nox", "a\nb"), parse = FALSE),
    c("paste(\"NO\"[x])", "paste('a b')")
  )
})

test_that("apostrophes are kept", {
  expect_equal(quickText("it's no2"), expression(paste("it's " * "NO"[2])))
})

test_that("backslashes are kept", {
  expect_equal(quickText("a\\b"), expression(paste("a\\b")))
  expect_equal(quickText("C:\\data"), expression(paste("C:\\data")))
  expect_equal(quickText("x\\"), expression(paste("x\\")))
  expect_equal(quickText("\\'"), expression(paste("\\'")))
})

test_that("text is never run as code", {
  # this broke out of the string in older versions, running `print()`
  text <- "x\\')); print(\"code ran\") #"
  expect_silent(label <- quickText(text))
  expect_equal(label, as.expression(call("paste", text)))
})

test_that("text that looks like code is kept as text", {
  for (text in c("a) + b(", "\"quoted\"", "x' * 'y", "'' * ''", "a\tb")) {
    expect_equal(quickText(text), as.expression(call("paste", text)))
  }
})

# Substitutions ------------------------------------------------------------

test_that("pollutants, units and symbols are formatted", {
  expect_equal(quickText("nox"), expression(paste("NO"[x])))
  expect_equal(quickText("pm2.5"), expression(paste("PM"[2.5])))
  expect_equal(quickText("o3"), expression(paste("O"[3])))
  expect_equal(quickText("ws"), expression(paste("wind spd.")))
  expect_equal(quickText("r2"), expression(paste("R"^2)))
  expect_equal(quickText("tau"), expression(paste(tau)))
  expect_equal(
    quickText("nox (ug/m3)"),
    expression(paste("NO"[x] * " (" * mu * "g m"^-3 * ")"))
  )
  expect_equal(
    quickText("air_temp (degreeC)"),
    expression(paste("temperature" * " (" * degree * "C" * ")"))
  )
})

test_that("matching ignores case", {
  expect_equal(quickText("NO2"), quickText("no2"))
  expect_equal(quickText("NOx"), quickText("nox"))
  expect_equal(quickText("UG/M3"), quickText("ug/m3"))
  expect_equal(quickText("PMcoarse"), quickText("pmcoarse"))
})

test_that("only whole words are matched", {
  expect_equal(quickText("no3"), expression(paste("no3")))
  expect_equal(quickText("pm100"), expression(paste("pm100")))
  expect_equal(quickText("pr2 value"), expression(paste("pr2 value")))
  expect_equal(quickText("disco"), expression(paste("disco")))
  expect_equal(quickText("north"), expression(paste("north")))
  # but underscores and digits around a word don't stop a match
  expect_equal(
    quickText("no2_roadside"),
    expression(paste("NO"[2] * "_roadside"))
  )
  expect_equal(quickText("5 m/s"), expression(paste("5 " * "m s"^-1)))
})

test_that("the longest matching text is used", {
  expect_equal(quickText("pm10"), expression(paste("PM"[10])))
  expect_equal(quickText("pmcoarse"), expression(paste("PM"[coarse])))
  expect_equal(quickText("pmfine"), expression(paste("PM"[fine])))
  expect_equal(quickText("km/hour"), expression(paste("km hr"^-1)))
  expect_equal(quickText("co2"), expression(paste("CO"[2])))
})

test_that("neighbouring matches are joined", {
  expect_equal(
    quickText("nox/no2"),
    expression(paste("NO"[x] * "/" * "NO"[2]))
  )
  expect_equal(
    quickText("pm2.5 - pm10"),
    expression(paste("PM"[2.5] * " - " * "PM"[10]))
  )
})

test_that("delta runs into the next word", {
  expect_equal(quickText("delta nox"), expression(paste(Delta * "NO"[x])))
  expect_equal(quickText("delta"), expression(paste(Delta)))
})

# Line breaks --------------------------------------------------------------

test_that("two lines are stacked", {
  expect_equal(
    quickText("o3\nugm-3"),
    expression(paste(atop(
      displaystyle("O"[3]),
      displaystyle(mu * "g m"^-3)
    )))
  )
})

test_that("every line is kept, however many", {
  expect_equal(
    quickText("a\nb\nc"),
    expression(paste(atop(
      displaystyle("a"),
      displaystyle(atop(displaystyle("b"), displaystyle("c")))
    )))
  )
  expect_true(draws(quickText("a\nb\nc\nd")))
})

test_that("unparsed labels put line breaks on one line", {
  expect_identical(
    quicktext_format("o3\nugm-3", parse = FALSE),
    "paste(\"O\"[3] * ' ' * mu * \"g m\"^-3)"
  )
})

# Lookup table -------------------------------------------------------------

test_that("each lookup entry is unique, ignoring case", {
  expect_false(anyDuplicated(tolower(names(quicktext_lookup))) > 0)
})

test_that("each lookup entry is formatted and can be drawn", {
  for (text in names(quicktext_lookup)) {
    label <- quickText(text)
    expect_false(
      identical(label, expression(paste(text))),
      label = paste("quickText()'s formatting of", text)
    )
    expect_true(draws(label))
  }
})

# Labellers ----------------------------------------------------------------

test_that("quicktext_labels() formats each label", {
  expect_equal(
    unname(quicktext_labels(c("nox", "count"))),
    c(quickText("nox"), quickText("count"))
  )
  expect_identical(quicktext_labels("nox", auto_text = FALSE), "nox")
})

test_that("quicktext_labels() names labels as sapply() did", {
  # ggplot2 matches named labels to discrete breaks by name, so these matter
  old <- \(x, parse = TRUE) sapply(x, \(t) quicktext_format(t, parse = parse))
  for (x in list(c("nox", "count"), c(a = "nox", b = "o3"), c(1, 2))) {
    expect_identical(quicktext_labels(x), old(x))
    expect_identical(quicktext_labels(x, parse = FALSE), old(x, parse = FALSE))
  }
})

test_that("label_openair() returns a labelling function", {
  expect_identical(label_openair()("nox"), quicktext_labels("nox"))
  expect_identical(label_openair(FALSE)("nox"), "nox")
  expect_identical(
    label_openair(parse = FALSE)("nox"),
    quicktext_labels("nox", parse = FALSE)
  )
})

test_that("label_openair() labels a discrete ggplot2 scale", {
  df <- data.frame(x = c("no2", "o3"), y = 1:2)
  p <- ggplot2::ggplot(df, ggplot2::aes(x, y)) +
    ggplot2::scale_x_discrete(labels = label_openair())
  labels <- ggplot2::get_guide_data(p, "x")$.label
  expect_equal(unname(labels), as.list(quickText(c("no2", "o3"))))
})

test_that("labeller_openair() formats facet labels", {
  lab <- labeller_openair()(data.frame(site = c("nox", "no2 site")))[[1]]
  expect_equal(lab[[1]], quickText("nox"))
  expect_equal(lab[[2]], quickText("no2 site"))
  expect_identical(labeller_openair(FALSE), ggplot2::label_value)
})
