#' Calculate common model evaluation statistics
#'
#' Calculates common numerical model evaluation statistics, comparing modelled
#' values (\eqn{M_i}) with observed values (\eqn{O_i}), with flexible
#' conditioning.
#'
#' All statistics are based on the \eqn{n} complete pairs of `mod` and `obs`.
#' Where a statistic can't be calculated, e.g., if the observations are all the
#' same so that a denominator is zero, it is returned as `NA`.
#'
#' - `n`: the number of complete pairs of data.
#'
#' - `FAC2`: the fraction of predictions within a factor of two of the
#'   observations, i.e., where \eqn{0.5 \le M_i / O_i \le 2}.
#'
#' - `MB`: the mean bias, \deqn{MB = \frac{1}{n}\sum_{i=1}^{n}(M_i -
#'   O_i)}{MB = mean(M - O)}
#'
#' - `MGE`: the mean gross error, \deqn{MGE = \frac{1}{n}\sum_{i=1}^{n}|M_i -
#'   O_i|}{MGE = mean(|M - O|)}
#'
#' - `NMB`: the normalised mean bias, \deqn{NMB = \frac{\sum_{i=1}^{n}(M_i -
#'   O_i)}{\sum_{i=1}^{n}O_i}}{NMB = sum(M - O) / sum(O)}
#'
#' - `NMGE`: the normalised mean gross error, \deqn{NMGE =
#'   \frac{\sum_{i=1}^{n}|M_i - O_i|}{\sum_{i=1}^{n}O_i}}{NMGE = sum(|M - O|) /
#'   sum(O)}
#'
#' - `RMSE`: the root mean squared error, \deqn{RMSE =
#'   \sqrt{\frac{1}{n}\sum_{i=1}^{n}(M_i - O_i)^2}}{RMSE = sqrt(mean((M -
#'   O)^2))}
#'
#' - `r`: the Pearson correlation coefficient. Other methods can be used by
#'   passing `method` (e.g., `method = "spearman"`) through `...`. Also returned
#'   is the P value of the correlation coefficient, `P`, which may present as
#'   `0` for very low values. Needs at least 3 complete pairs.
#'
#' - `COE`: the *Coefficient of Efficiency* based on Legates and McCabe (1999,
#'   2012), \deqn{COE = 1 - \frac{\sum_{i=1}^{n}|M_i -
#'   O_i|}{\sum_{i=1}^{n}|O_i - \bar{O}|}}{COE = 1 - sum(|M - O|) / sum(|O -
#'   mean(O)|)}
#'
#'   There have been many suggestions for measuring model performance over the
#'   years, but the COE is a simple formulation which is easy to interpret. A
#'   perfect model has a COE = 1. As noted by Legates and McCabe, although the
#'   COE has no lower bound, a value of COE = 0.0 has a fundamental meaning. It
#'   implies that the model is no more able to predict the observed values than
#'   does the observed mean. Therefore, since the model can explain no more of
#'   the variation in the observed values than can the observed mean, such a
#'   model can have no predictive advantage. For negative values of COE, the
#'   model is less effective than the observed mean in predicting the variation
#'   in the observations.
#'
#' - `IOA`: the *Index of Agreement* based on Willmott et al. (2011), which
#'   spans between -1 and +1 with values approaching +1 representing better
#'   model performance, \deqn{IOA = \left\{ \begin{array}{ll} 1 -
#'   \frac{\sum_{i=1}^{n}|M_i - O_i|}{2\sum_{i=1}^{n}|O_i - \bar{O}|}, & when
#'   \sum_{i=1}^{n}|M_i - O_i| \le 2\sum_{i=1}^{n}|O_i - \bar{O}| \\
#'   \frac{2\sum_{i=1}^{n}|O_i - \bar{O}|}{\sum_{i=1}^{n}|M_i - O_i|} - 1, &
#'   otherwise \end{array} \right.}{IOA = 1 - E / S if E <= S, otherwise S / E
#'   - 1, where E = sum(|M - O|) and S = 2 * sum(|O - mean(O)|)}
#'
#'   An IOA of 0.5, for example, indicates that the sum of the error-magnitudes
#'   is one half of the sum of the observed-deviation magnitudes. When IOA =
#'   0.0, it signifies that the sum of the magnitudes of the errors and the sum
#'   of the observed-deviation magnitudes are equivalent. When IOA = -0.5, it
#'   indicates that the sum of the error-magnitudes is twice the sum of the
#'   perfect model-deviation and observed-deviation magnitudes. Values of IOA
#'   near -1.0 can mean that the model-estimated deviations about O are poor
#'   estimates of the observed deviations; but, they also can mean that there
#'   simply is little observed variability - so some caution is needed when the
#'   IOA approaches -1.
#'
#' @param mydata A data frame.
#'
#' @param mod Name of a variable in `mydata` that represents modelled values.
#'
#' @param obs Name of a variable in `mydata` that represents measured values.
#'
#' @param statistic The statistics to be calculated. See Details for a
#'   description of each. Matching is case-insensitive, e.g., `"rmse"` works as
#'   well as `"RMSE"`. Statistics are always returned in the order listed in
#'   the default value.
#'
#' @param type `type` determines how the data are split, i.e., conditioned.
#'   `NULL` (the default) will produce statistics using the entire data. `type`
#'   can be one of
#'   the built-in types as detailed in [cutData()], e.g., `"season"`, `"year"`,
#'   `"weekday"` and so on. For example, `type = "season"` will produce four
#'   sets of statistics --- one for each season.
#'
#'   It is also possible to choose `type` as another variable in the data
#'   frame. If that variable is numeric, then the data will be split into four
#'   quantiles (if possible) and labelled accordingly. If type is an existing
#'   character or factor variable, then those categories/levels will be used
#'   directly. This offers great flexibility for understanding the variation of
#'   different variables and how they depend on one another.
#'
#'   More than one type can be considered, e.g., `type = c("season",
#'   "weekday")` will produce statistics split by season and day of the week.
#'
#' @param rank.name Simple model ranking can be carried out if `rank.name` is
#'   supplied. `rank.name` will generally refer to a column representing a model
#'   name, which is to be ranked. It is added to `type` if it isn't already
#'   there, and models are ranked within each combination of any other `type`s.
#'   The ranking is based on the COE performance, as that indicator is arguably
#'   the best single model performance indicator available, so `"COE"` is added
#'   to `statistic` if needed.
#'
#' @param ... Passed to [cutData()] for use with `type` (e.g., `hemisphere`),
#'   and to [stats::cor.test()] for the `r` statistic (`method`, `alternative`,
#'   `exact`, `conf.level` and `continuity`).
#'
#' @export
#' @return Returns a data frame with model evaluation statistics.
#' @author David Carslaw
#' @references Legates DR, McCabe GJ. (1999). Evaluating the use of
#'   goodness-of-fit measures in hydrologic and hydroclimatic model validation.
#'   Water Resources Research 35(1): 233-241.
#'
#'   Legates DR, McCabe GJ. (2012). A refined index of model performance: a
#'   rejoinder, International Journal of Climatology.
#'
#'   Willmott, C.J., Robeson, S.M., Matsuura, K., 2011. A refined index of model
#'   performance. International Journal of Climatology.
#' @family model evaluation functions
#' @examples
#' ## the example below is somewhat artificial --- assuming the observed
#' ## values are given by NOx and the predicted values by NO2.
#'
#' modStats(mydata, mod = "no2", obs = "nox")
#'
#' ## evaluation stats by season
#'
#' modStats(mydata, mod = "no2", obs = "nox", type = "season")
#'
#' ## rank two "models" by COE, within each season
#'
#' models <- rbind(
#'   transform(mydata, model = "A", pred = nox * 1.1),
#'   transform(mydata, model = "B", pred = nox * 0.5)
#' )
#' modStats(
#'   models,
#'   mod = "pred",
#'   obs = "nox",
#'   type = "season",
#'   rank.name = "model"
#' )
modStats <- function(
  mydata,
  mod = "mod",
  obs = "obs",
  statistic = c(
    "n",
    "FAC2",
    "MB",
    "MGE",
    "NMB",
    "NMGE",
    "RMSE",
    "r",
    "COE",
    "IOA"
  ),
  type = NULL,
  rank.name = NULL,
  ...
) {
  # NULL means no conditioning; internally this is "default"
  type <- resolve_type(type)

  # the available statistics, in the order they are returned
  stat_funs <- list(
    n = stat_n,
    FAC2 = stat_fac2,
    MB = stat_mb,
    MGE = stat_mge,
    NMB = stat_nmb,
    NMGE = stat_nmge,
    RMSE = stat_rmse,
    r = stat_r,
    COE = stat_coe,
    IOA = stat_ioa
  )

  # match statistics case-insensitively (e.g., "rmse" -> "RMSE"); anything
  # unrecognised is left as-is for arg_match() to report
  canonical <- names(stat_funs)[
    match(tolower(statistic), tolower(names(stat_funs)))
  ]
  statistic <- dplyr::coalesce(canonical, statistic)
  statistic <- rlang::arg_match(statistic, names(stat_funs), multiple = TRUE)

  # ranking needs the model column as a type, and COE to rank by
  if (!is.null(rank.name)) {
    if (!rlang::is_string(rank.name)) {
      cli::cli_abort(
        "{.arg rank.name} must be a single column name, not {.obj_type_friendly {rank.name}}."
      )
    }
    if (!rank.name %in% type) {
      type <- c(setdiff(type, "default"), rank.name)
    }
    statistic <- union(statistic, "COE")
  }

  # return statistics in a consistent order
  statistic <- intersect(names(stat_funs), statistic)

  # only arguments for cor.test() go to stat_r(); all go to cutData()
  dots <- rlang::list2(...)
  cor_args <- dots[intersect(
    names(dots),
    c("method", "alternative", "exact", "conf.level", "continuity")
  )]

  # check the data
  vars <- c(mod, obs)
  if (any(type %in% date_types)) {
    vars <- c("date", vars)
  }

  mydata <- check_prep(mydata, vars, type) |>
    check_numeric(vars = c(mod, obs))

  mydata <- cutData(mydata, type, ...)

  # calculate all requested statistics for each type
  results <- map_type(
    mydata,
    type = type,
    fun = function(df) {
      purrr::map(statistic, function(stat) {
        if (stat == "r") {
          rlang::exec(stat_r, df, mod = mod, obs = obs, !!!cor_args)
        } else {
          stat_funs[[stat]](df, mod = mod, obs = obs)
        }
      }) |>
        dplyr::bind_cols()
    },
    .include_default = TRUE
  )

  # sort by type; if ranking, by COE (best first) within any other types
  results <- dplyr::arrange(results, dplyr::across(dplyr::all_of(type)))
  if (!is.null(rank.name)) {
    results <- dplyr::arrange(
      results,
      dplyr::across(dplyr::all_of(setdiff(type, rank.name))),
      dplyr::desc(.data$COE)
    )
  }

  dplyr::as_tibble(results)
}

# Individual statistics -------------------------------------------------------
#
# Each takes a data frame `x` and the names of the `mod` and `obs` columns, and
# returns a one-row data frame. Only complete pairs are used. These are also
# used by conditionalEval().

#' Complete pairs of `mod` and `obs`
#' @noRd
complete_pairs <- function(x, mod, obs) {
  stats::na.omit(x[, c(mod, obs)])
}

#' `x / y`, or `NA` if that isn't a finite number (e.g., `y` is zero)
#' @noRd
divide_or_na <- function(x, y) {
  out <- x / y
  if (length(out) != 1L || !is.finite(out)) NA_real_ else out
}

#' `mean(x)`, or `NA` if `x` is empty
#' @noRd
mean_or_na <- function(x) {
  if (length(x) == 0L) NA_real_ else mean(x)
}

#' Number of complete pairs
#' @noRd
stat_n <- function(x, mod = "mod", obs = "obs") {
  data.frame(n = nrow(complete_pairs(x, mod, obs)))
}

#' Fraction of predictions within a factor of two
#' @noRd
stat_fac2 <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  ratio <- stats::na.omit(x[[mod]] / x[[obs]])
  data.frame(
    FAC2 = divide_or_na(sum(ratio >= 0.5 & ratio <= 2), length(ratio))
  )
}

#' Mean bias
#' @noRd
stat_mb <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  data.frame(MB = mean_or_na(x[[mod]] - x[[obs]]))
}

#' Mean gross error
#' @noRd
stat_mge <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  data.frame(MGE = mean_or_na(abs(x[[mod]] - x[[obs]])))
}

#' Normalised mean bias
#' @noRd
stat_nmb <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  data.frame(NMB = divide_or_na(sum(x[[mod]] - x[[obs]]), sum(x[[obs]])))
}

#' Normalised mean gross error
#' @noRd
stat_nmge <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  data.frame(
    NMGE = divide_or_na(sum(abs(x[[mod]] - x[[obs]])), sum(x[[obs]]))
  )
}

#' Root mean square error
#' @noRd
stat_rmse <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  data.frame(RMSE = mean_or_na((x[[mod]] - x[[obs]])^2)^0.5)
}

#' Correlation coefficient and its P value
#'
#' `NA` if there are fewer than 3 complete pairs, or either variable is
#' constant. `...` is passed to [stats::cor.test()], e.g., `method`.
#' @noRd
stat_r <- function(x, mod = "mod", obs = "obs", ...) {
  x <- complete_pairs(x, mod, obs)
  if (nrow(x) < 3L) {
    return(data.frame(r = NA_real_, P = NA_real_))
  }
  res <- suppressWarnings(stats::cor.test(x[[mod]], x[[obs]], ...))
  data.frame(r = unname(res$estimate), P = res$p.value)
}

#' Coefficient of Efficiency
#' @noRd
stat_coe <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  error <- sum(abs(x[[mod]] - x[[obs]]))
  spread <- sum(abs(x[[obs]] - mean(x[[obs]])))
  data.frame(COE = 1 - divide_or_na(error, spread))
}

#' Index of Agreement
#' @noRd
stat_ioa <- function(x, mod = "mod", obs = "obs") {
  x <- complete_pairs(x, mod, obs)
  error <- sum(abs(x[[mod]] - x[[obs]]))
  spread <- 2 * sum(abs(x[[obs]] - mean(x[[obs]])))

  res <- if (nrow(x) == 0L || spread == 0) {
    NA_real_
  } else if (error <= spread) {
    1 - error / spread
  } else {
    spread / error - 1
  }

  data.frame(IOA = res)
}
