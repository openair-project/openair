#' (Adaptive) Kolmogorov-Zurbenko (KZ) Filter
#'
#' [kzFilter()] applies a Kolmogorov-Zurbenko filter to one or more pollutant
#' columns in a data frame at multiple window sizes and returns the decomposed
#' components. The KZ filter is a low-pass filter formed by iterating a simple
#' moving average `k` times with window size `m`. [kzaFilter()] applies an
#' *adaptive* Kolmogorov-Zurbenko filter to one or more pollutant columns in a
#' data frame at multiple window sizes and returns the decomposed components.
#' The KZA filter uses a standard KZ filter to detect structural breaks and
#' shrinks the window near those breaks to preserve sharp features.
#'
#' @section Default window sizes:
#'
#'   With the default window sizes of 3, 13, 107, 721 and 8761 (suited to
#'   hourly data), the function returns six intermediate filtered columns and
#'   six physical components derived by differencing:
#'
#'   - **sub_day** — Short intra-day variations
#'   (`pollutant - kz(a)_3`)
#'
#'   - **diurnal** — daily cycle (`kz(a)_3 - kz(a)_13`)
#'
#'   - **synoptic** — 1–10 day weather systems (`kz(a)_13 - kz(a)_107`)
#'
#'   - **intermediate** — weekly to monthly variability
#'   (`kz(a)_107 - kz(a)_721`)
#'
#'   - **seasonal** — monthly to annual variability (`kz(a)_721 - kz(a)_8761`)
#'
#'   - **trend** — multi-year trend (`kz(a)_8761`)
#'
#' @section Edge effects:
#'
#'   At the start and end of the series the filter window is silently truncated
#'   rather than padded, so no `NA`s are introduced. However, values within the
#'   affected boundary zone are averaged over fewer points than the interior and
#'   should be interpreted with caution.
#'
#'   The affected length at each end of the series for a single filter pass is
#'   `floor(m / 2)` observations. Because the filter is iterated `k` times (each
#'   pass consuming the output of the previous one), the total affected zone at
#'   each end is approximately `k * floor(m / 2)` observations. With the default
#'   `m = c(3, 13, 107, 721, 8761)` and `k = c(5, 5, 5, 5, 3)`, the affected
#'   zones are roughly 5 h, 30 h (~1 day), 265 h (~11 days), 1,800 h (~75
#'   days), and 13,140 h (~1.5 years) at each end respectively. The `trend`
#'   component therefore requires at least 3 years of data for the interior
#'   estimates to be unaffected.
#'
#' @param mydata A data frame containing a `date` field in `Date` or `POSIXct`
#'   format. The input time series must be regular, e.g., hourly or daily.
#'
#' @param pollutant The name of a pollutant, e.g., `pollutant = "o3"`. More than
#'   one pollutant can be supplied as a vector, e.g., `pollutant = c("o3",
#'   "nox")`.
#'
#' @param m Integer vector of window sizes ([kzFilter()]) or maximum window
#'   sizes ([kzaFilter()]). Defaults to `c(3, 13, 107, 721, 8761)` (suited to
#'   hourly data). All values must be >= 3. Values of `m` should be odd; even
#'   values will produce a symmetric window of `m + 1` points rather than `m`.
#'
#' @param k Integer vector of iteration counts, one per value of `m` (a single
#'   value is recycled across all `m`). Controls the number of iterations
#'   applied at each window size ([kzFilter()]), or the number of iterations
#'   for the baseline KZ filter used to detect structural breaks
#'   ([kzaFilter()]). By default, `k = 5` for every window size except `m =
#'   8761`, which uses `k = 3` (a large `k` at this window size is
#'   unnecessarily costly and over-smooths the trend component).
#'
#' @param data.thresh Numeric (0--1). Minimum fraction of valid (non-`NA`)
#'   values required within a window for a filtered value to be returned;
#'   otherwise `NA` is returned. Applies to the actual window size, which is
#'   smaller near the series edges. Default is `0.25` (25%).
#'
#' @param type Used for splitting the data further. Passed to [cutData()].
#'
#' @param components Logical. If `TRUE` (default), component columns are added by
#'   differencing adjacent filtered series. A single `m` value gives two
#'   components: the data minus the filtered series, and the filtered series.
#'
#' @param comp.names Character vector of names for the component columns. Must
#'   have length `length(m) + 1`. Defaults to `c("sub_day", "diurnal", "synoptic",
#'   "intermediate", "seasonal", "trend")` to match the default `m` values. For
#'   other numbers of windows, numbered names (`comp_1`, `comp_2`, ...) are used
#'   by default, or with a warning if `comp.names` is the wrong length.
#'
#' @param to_narrow Logical. If `TRUE`, return the data in tidy (long) format
#'   with a `component` column and a `value` column instead of one column per
#'   component. Intermediate filter columns (`kz(a)_*`) are dropped. Default is
#'   `FALSE`. Ignored when `components = FALSE`.
#'
#' @param ... Passed to [cutData()] for use with `type`.
#'
#' @return When `to_narrow = FALSE` (default), a tibble with the original
#'   columns plus intermediate filter columns (`kz(a)_{m}`) and component
#'   columns. When `to_narrow = TRUE`, a tidy tibble with a `component` column
#'   (factor ordered fast to slow) and a `value` column.
#'
#' @author David Carslaw
#' @order 1
#' @export
#' @examples
#'
#' \dontrun{
#' # Default: 5 window sizes, 6 descriptively named components returned
#' mydata <- kzFilter(mydata, pollutant = "nox")
#'
#' # Tidy long format
#' mydata <- kzFilter(mydata, pollutant = "nox", to_narrow = TRUE)
#'
#' # Single window size (two components returned)
#' mydata <- kzFilter(mydata, pollutant = "nox", m = 24, k = 5)
#' }
kzFilter <- function(
  mydata,
  pollutant = "o3",
  m = c(3L, 13L, 107L, 721L, 8761L),
  k = ifelse(m == 8761L, 3L, 5L),
  data.thresh = 0.25,
  type = NULL,
  components = TRUE,
  comp.names = c(
    "sub_day",
    "diurnal",
    "synoptic",
    "intermediate",
    "seasonal",
    "trend"
  ),
  to_narrow = FALSE,
  ...
) {
  # a fraction, unlike the percentages used elsewhere in openair
  check_number(data.thresh, min = 0, max = 1)

  kz_decompose(
    mydata,
    pollutant = pollutant,
    m = m,
    k = k,
    filter = \(x, m, k) kz_cpp(x, m, k, data.thresh),
    prefix = "kz",
    type = type,
    components = components,
    comp.names = comp.names,
    default_names = missing(comp.names),
    to_narrow = to_narrow,
    ...
  )
}

#' @param sensitivity Numeric. Controls how aggressively the window shrinks at
#'   structural breaks (higher = more aggressive). Used in [kzaFilter()].
#' @rdname kzFilter
#' @order 2
#' @export
#' @examples
#'
#' \dontrun{
#' # Default: 5 window sizes, 6 descriptively named components returned
#' mydata <- kzaFilter(mydata, pollutant = "nox")
#'
#' # Tidy long format
#' mydata <- kzaFilter(mydata, pollutant = "nox", to_narrow = TRUE)
#'
#' # Single window size (two components returned)
#' mydata <- kzaFilter(mydata, pollutant = "nox", m = 24, k = 5)
#' }
kzaFilter <- function(
  mydata,
  pollutant = "o3",
  m = c(3L, 13L, 107L, 721L, 8761L),
  k = ifelse(m == 8761L, 3L, 5L),
  sensitivity = 1.0,
  data.thresh = 0.5,
  type = NULL,
  components = TRUE,
  comp.names = c(
    "sub_day",
    "diurnal",
    "synoptic",
    "intermediate",
    "seasonal",
    "trend"
  ),
  to_narrow = FALSE,
  ...
) {
  # a fraction, unlike the percentages used elsewhere in openair
  check_number(data.thresh, min = 0, max = 1)
  check_number(sensitivity, min = 0)

  kz_decompose(
    mydata,
    pollutant = pollutant,
    m = m,
    k = k,
    filter = \(x, m, k) kza_cpp(x, m, k, sensitivity, data.thresh),
    prefix = "kza",
    type = type,
    components = components,
    comp.names = comp.names,
    default_names = missing(comp.names),
    to_narrow = to_narrow,
    ...
  )
}

#' Shared workings of kzFilter() and kzaFilter()
#'
#' @param filter Function of a numeric vector, a window size and a number of
#'   iterations, returning the filtered vector.
#' @param prefix Prefix of the filtered columns, `"kz"` or `"kza"`.
#' @param default_names Is `comp.names` the default, rather than set by the
#'   user? If so, there is no warning when it doesn't match `m`.
#' @noRd
kz_decompose <- function(
  mydata,
  pollutant,
  m,
  k,
  filter,
  prefix,
  type,
  components,
  comp.names,
  default_names,
  to_narrow,
  ...,
  call = rlang::caller_env()
) {
  check_data_frame(mydata, call = call)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  check_flags(components, to_narrow, call = call)

  # missing or very large values of m crash R
  check_whole_numbers(m, min = 3, call = call)
  check_whole_numbers(k, min = 1, call = call)

  if (length(k) == 1L) {
    k <- rep(k, length(m))
  }
  if (length(k) != length(m)) {
    cli::cli_abort(
      "{.arg k} must have length {.val {1}} or {.val {length(m)}} (the length of {.arg m}), not {.val {length(k)}}.",
      call = call
    )
  }

  # pollutants must be present and numeric
  mydata <- check_data_numeric(mydata, vars = pollutant, call = call)

  # resolve component names
  n_comp <- length(m) + 1L
  if (length(comp.names) != n_comp) {
    # only warn if the user chose the names and they would be used
    if (components && !default_names) {
      cli::cli_warn(
        "{.arg comp.names} has length {length(comp.names)} but {n_comp} components will be produced. Using numbered names."
      )
    }
    comp.names <- paste0("comp_", seq_len(n_comp))
  }

  # columns are only labelled by pollutant when there are several
  name_cols <- function(x, p) {
    if (length(pollutant) > 1L) paste0(x, "_", p) else x
  }

  mydata <- cutData(mydata, type = type, ...)
  check_data_duplicates(mydata, type, fn = cli::cli_abort)

  filter_pollutants <- function(mydata) {
    for (p in pollutant) {
      filtered <- purrr::map2(m, k, \(m, k) {
        filter(mydata[[p]], as.integer(m), as.integer(k))
      })
      mydata[name_cols(paste0(prefix, "_", m), p)] <- filtered

      if (components) {
        # differences between successively smoother series, then the smoothest
        rougher <- c(list(mydata[[p]]), filtered[-length(m)])
        smoothest <- filtered[length(m)]
        mydata[name_cols(comp.names, p)] <-
          c(purrr::map2(rougher, filtered, `-`), smoothest)
      }
    }
    mydata
  }

  mydata <- map_type(mydata, type = type, fun = filter_pollutants)

  if (to_narrow && components) {
    comp_cols <- purrr::map(pollutant, \(p) name_cols(comp.names, p)) |>
      purrr::list_c()

    mydata <- mydata |>
      dplyr::select(-dplyr::matches(paste0("^", prefix, "_\\d+"))) |>
      tidyr::pivot_longer(
        cols = dplyr::all_of(comp_cols),
        names_to = "component",
        values_to = "value"
      ) |>
      dplyr::mutate(component = factor(.data$component, levels = comp_cols))
  }

  mydata
}
