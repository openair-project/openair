# kzFilter and kzaFilter tests
# Small synthetic series, so that expected values can be worked out exactly
make_dat <- function(x, name = "o3") {
  out <- data.frame(
    date = as.POSIXct("2024-01-01", tz = "UTC") + 3600 * (seq_along(x) - 1)
  )
  out[[name]] <- x
  out
}

# Direct (slow) versions of the filters, to check the compiled code against
window_mean <- function(x, i, half, thresh) {
  window <- x[max(1, i - half):min(length(x), i + half)]
  if (mean(!is.na(window)) >= thresh) mean(window, na.rm = TRUE) else NA_real_
}

ref_kz <- function(x, m, k, thresh) {
  for (pass in seq_len(k)) {
    x <- purrr::map_dbl(seq_along(x), \(i) window_mean(x, i, m %/% 2, thresh))
  }
  x
}

ref_kza <- function(x, m, k, thresh, sensitivity = 1) {
  base <- ref_kz(x, m, k, thresh)
  change <- abs(dplyr::lead(base) - dplyr::lag(base))
  change <- dplyr::coalesce(change, 0)
  change <- change / max(change, 0.0001)
  half <- floor(m * (1 - pmin(1, change * sensitivity)) / 2)
  purrr::map2_dbl(seq_along(x), half, \(i, h) window_mean(x, i, h, thresh))
}

# Irregular cycle, with isolated and consecutive missing values
noisy <- 50 + 10 * sin(2 * pi * seq_len(200) / 24) + 3 * sin(seq_len(200)^2)
gappy <- noisy
gappy[c(1, 20, 60:75, 120, 199)] <- NA

dat <- make_dat(noisy)
dat$nox <- rev(noisy)
dat_gappy <- make_dat(gappy)

comps <- c("fast", "medium", "slow")

# --- Filter values -----------------------------------------------------------

test_that("kzFilter gives a truncated moving average for a single pass", {
  out <- kzFilter(
    make_dat(c(1, 2, 6, 4, 10)),
    m = 3,
    k = 1,
    components = FALSE,
    comp.names = c("a", "b")
  )
  expect_equal(out$kz_3, c(1.5, 3, 4, 20 / 3, 7))
})

test_that("kzFilter matches a direct calculation, with and without gaps", {
  for (d in list(dat, dat_gappy)) {
    for (thresh in c(0.25, 0.75)) {
      out <- kzFilter(
        d,
        m = c(3, 13),
        k = c(2, 3),
        data.thresh = thresh,
        comp.names = comps
      )
      expect_equal(out$kz_3, ref_kz(d$o3, 3, 2, thresh))
      expect_equal(out$kz_13, ref_kz(d$o3, 13, 3, thresh))
    }
  }
})

test_that("kzaFilter matches a direct calculation, with and without gaps", {
  for (d in list(dat, dat_gappy)) {
    for (sens in c(0.5, 2)) {
      out <- kzaFilter(
        d,
        m = c(5, 13),
        k = c(2, 3),
        sensitivity = sens,
        data.thresh = 0.5,
        comp.names = comps
      )
      expect_equal(out$kza_5, ref_kza(d$o3, 5, 2, 0.5, sens))
      expect_equal(out$kza_13, ref_kza(d$o3, 13, 3, 0.5, sens))
    }
  }
})

test_that("a constant series is unchanged by either filter", {
  flat <- make_dat(rep(5, 50))
  kz <- kzFilter(flat, m = c(3, 13), comp.names = comps)
  kza <- kzaFilter(flat, m = c(3, 13), comp.names = comps)

  expect_equal(kz$kz_13, rep(5, 50))
  expect_equal(kza$kza_13, rep(5, 50))
  expect_equal(kz$fast, rep(0, 50))
  expect_equal(kza$fast, rep(0, 50))
})

test_that("windows wider than the series average all of it", {
  out <- kzFilter(dat, m = c(3, 999), k = 1, comp.names = comps)
  expect_equal(out$kz_999, rep(mean(noisy), 200))
})

test_that("kzaFilter preserves a step better than kzFilter", {
  step <- rep(c(0, 100), each = 50)
  kz <- kzFilter(make_dat(step), m = c(3, 21), k = 3, comp.names = comps)
  kza <- kzaFilter(make_dat(step), m = c(3, 21), k = 3, comp.names = comps)

  expect_lt(mean(abs(kza$kza_21 - step)), mean(abs(kz$kz_21 - step)))
})

test_that("kzaFilter with no sensitivity is a single moving average", {
  out <- kzaFilter(
    dat,
    m = c(3, 13),
    k = 3,
    sensitivity = 0,
    comp.names = comps
  )
  expect_equal(out$kza_13, ref_kz(noisy, 13, 1, 0.5))
})

# --- Missing data ------------------------------------------------------------

test_that("data.thresh controls whether incomplete windows are returned", {
  gap <- make_dat(c(1, 2, NA, 4, 5))
  kz <- \(thresh) {
    kzFilter(
      gap,
      m = c(3, 5),
      k = 1,
      data.thresh = thresh,
      comp.names = comps
    )$kz_3
  }

  expect_equal(kz(0.5), c(1.5, 1.5, 3, 4.5, 4.5))
  expect_equal(kz(1), c(1.5, NA, NA, NA, 4.5))
})

test_that("all-missing data stay missing", {
  empty <- make_dat(rep(NA_real_, 20))
  kz <- kzFilter(empty, m = c(3, 5), comp.names = comps)
  kza <- kzaFilter(empty, m = c(3, 5), comp.names = comps)

  expect_true(all(is.na(kz$kz_5)))
  expect_true(all(is.na(kza$kza_5)))
})

test_that("windows with no data are NA, not NaN, when data.thresh = 0", {
  gap <- make_dat(c(1, 2, NA, NA, NA, NA, NA, 8, 9))
  kz <- kzFilter(gap, m = 3, k = 1, data.thresh = 0)
  kza <- kzaFilter(gap, m = 3, k = 1, data.thresh = 0)

  expect_true(all(is.na(kz$kz_3[4:6])))
  expect_false(any(is.nan(kz$kz_3)))
  expect_equal(kz$kz_3[c(3, 7)], c(2, 8))
  expect_true(all(is.na(kza$kza_3[4:6])))
  expect_false(any(is.nan(kza$kza_3)))
})

# --- Output ------------------------------------------------------------------

# The two functions share an interface, so check both in the same way
filters <- list(kz = kzFilter, kza = kzaFilter)

test_that("default windows give the documented columns", {
  for (prefix in names(filters)) {
    out <- filters[[prefix]](dat)
    expect_named(
      out,
      c(
        names(dat),
        paste0(prefix, "_", c(3, 13, 107, 721, 8761)),
        c("sub_day", "diurnal", "synoptic", "intermediate", "seasonal", "trend")
      )
    )
    expect_equal(out$date, dat$date)
    expect_equal(out$o3, dat$o3)
  }
})

test_that("components are differences between filters and sum to the data", {
  for (prefix in names(filters)) {
    out <- filters[[prefix]](dat, m = c(3, 13), comp.names = comps)
    narrow <- out[[paste0(prefix, "_3")]]
    wide <- out[[paste0(prefix, "_13")]]

    expect_equal(out$fast, out$o3 - narrow)
    expect_equal(out$medium, narrow - wide)
    expect_equal(out$slow, wide)
    expect_equal(out$fast + out$medium + out$slow, out$o3)
  }
})

test_that("components = FALSE only returns the filtered columns", {
  for (prefix in names(filters)) {
    out <- filters[[prefix]](dat, components = FALSE)
    expect_named(
      out,
      c(names(dat), paste0(prefix, "_", c(3, 13, 107, 721, 8761)))
    )
  }
})

test_that("multiple pollutants are filtered separately", {
  for (prefix in names(filters)) {
    fun <- filters[[prefix]]
    both <- fun(dat, c("o3", "nox"), m = c(3, 13), comp.names = comps)
    nox <- fun(dat, "nox", m = c(3, 13), comp.names = comps)

    expect_equal(
      both[[paste0(prefix, "_13_nox")]],
      nox[[paste0(prefix, "_13")]]
    )
    expect_equal(both$fast_nox, nox$fast)
    expect_true(all(paste0(comps, "_o3") %in% names(both)))
  }
})

test_that("to_narrow gives the same components in long format", {
  for (fun in filters) {
    wide <- fun(dat, m = c(3, 13), comp.names = comps)
    long <- fun(dat, m = c(3, 13), comp.names = comps, to_narrow = TRUE)

    expect_named(long, c(names(dat), "component", "value"))
    expect_equal(nrow(long), 3 * nrow(dat))
    expect_equal(levels(long$component), comps)
    for (comp in comps) {
      expect_equal(long$value[long$component == comp], wide[[comp]])
    }
  }
})

test_that("a single window gives two components", {
  for (prefix in names(filters)) {
    fun <- filters[[prefix]]
    wide <- fun(dat, m = 13)
    long <- fun(dat, m = 13, to_narrow = TRUE)

    expect_equal(wide$comp_1, wide$o3 - wide[[paste0(prefix, "_13")]])
    expect_equal(wide$comp_2, wide[[paste0(prefix, "_13")]])
    expect_equal(levels(long$component), c("comp_1", "comp_2"))
    expect_equal(nrow(long), 2 * nrow(dat))
  }
})

test_that("to_narrow labels components by pollutant when there are several", {
  for (fun in filters) {
    long <- fun(
      dat,
      c("o3", "nox"),
      m = c(3, 13),
      comp.names = comps,
      to_narrow = TRUE
    )
    expect_equal(
      levels(long$component),
      c(paste0(comps, "_o3"), paste0(comps, "_nox"))
    )
  }
})

test_that("each type is filtered on its own", {
  other <- make_dat(rev(noisy) + 100)
  sites <- dplyr::bind_rows(a = make_dat(noisy), b = other, .id = "site")

  for (prefix in names(filters)) {
    fun <- filters[[prefix]]
    col <- paste0(prefix, "_13")
    out <- fun(sites, m = c(3, 13), type = "site", comp.names = comps)
    alone <- fun(other, m = c(3, 13), comp.names = comps)

    expect_equal(nrow(out), nrow(sites))
    expect_equal(out[[col]][out$site == "b"], alone[[col]])
  }
})

# --- Arguments ---------------------------------------------------------------

test_that("a single k is used for every window", {
  for (fun in filters) {
    expect_equal(
      fun(dat, m = c(3, 13), k = 2, comp.names = comps),
      fun(dat, m = c(3, 13), k = c(2, 2), comp.names = comps)
    )
  }
})

test_that("comp.names of the wrong length are replaced with a warning", {
  for (fun in filters) {
    expect_warning(
      out <- fun(dat, m = c(3, 13), comp.names = "a"),
      "numbered names"
    )
    expect_true(all(paste0("comp_", 1:3) %in% names(out)))
  }
})

test_that("comp.names only warns when set by the user and used", {
  for (fun in filters) {
    expect_no_warning(out <- fun(dat, m = c(3, 13)))
    expect_true(all(paste0("comp_", 1:3) %in% names(out)))
    expect_no_warning(fun(dat, m = c(3, 13), components = FALSE))
    expect_no_warning(
      fun(dat, m = c(3, 13), components = FALSE, comp.names = "a")
    )
  }
})

test_that("invalid k is an error", {
  for (fun in filters) {
    expect_error(fun(dat, m = c(3, 13), k = 1:3), "must have length")
    expect_error(fun(dat, m = c(3, 13), k = 0), "at least")
  }
})

test_that("windows must be at least 3", {
  for (fun in filters) {
    expect_error(fun(dat, m = c(2, 13)), "at least")
    expect_error(fun(dat, m = 1), "at least")
  }
})

test_that("missing and non-numeric pollutants are errors", {
  bad <- dat
  bad$o3 <- "a"
  for (fun in filters) {
    expect_error(fun(dat, "nope"), "Can't find")
    expect_error(fun(bad, "o3"), "must be numeric")
  }
})

test_that("duplicate dates are an error", {
  for (fun in filters) {
    expect_error(
      fun(dplyr::bind_rows(dat, dat)),
      "duplicate",
      ignore.case = TRUE
    )
  }
})
