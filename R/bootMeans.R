#' Bin data, calculate mean and bootstrap confidence interval in the mean
#'
#' [binData()] summarises data by intervals and calculates the mean and
#' bootstrap confidence intervals (by default 95% CI) in the mean of a chosen
#' variable in a data frame. Any other numeric variables are summarised by their
#' mean intervals. This occurs via [bootMeanDF()], which calculates the
#' uncertainty intervals in the mean of a vector.
#'
#' There are three options for binning. The default is to bin `bin` into 40
#' intervals. Second, the user can choose an binning `interval`, e.g., `interval
#' = 5`. Third, the user can supply their own `breaks` to use as binning
#' intervals. Note that intervals are calculated on the whole dataset before the
#' data is cut into categories using `type`.
#'
#' @param mydata Name of the data frame to process.
#' @param bin The name of the column to divide into intervals.
#' @param uncer The name of the column for which the mean, lower and upper
#'   uncertainties should be calculated for each interval of `bin`.
#' @param type Used for splitting the data further. Passed to [cutData()]. Note
#'   that intervals are calculated on the whole dataset before the data is
#'   categorised, meaning intervals will be the same for the different groups.
#' @param n The number of intervals to split `bin` into.
#' @param interval The interval to be used for binning the data. If `NULL` (the
#'   default), `breaks` or `n` is used.
#' @param breaks User specified breaks to use for binning. If `NULL` (the
#'   default), `n` is used.
#' @param conf.int The confidence interval, defaulting to `0.95` (i.e., the 95%
#'   Confidence Interval).
#' @param B The number of bootstrap simulations.
#' @param ... Passed to [cutData()] for use with `type`.
#'
#' @return Returns a summarised data frame with new columns for the mean and
#'   upper / lower confidence intervals in the mean.
#' @export
#'
#' @rdname bootMeans
#' @order 1
#'
#' @examples
#' # work with vectors
#' test <- rnorm(20, mean = 10)
#' bootMeanDF(test)
#'
#' # how does nox vary by intervals of wind speed?
#' results <- binData(mydata, bin = "ws", uncer = "nox")
#' \dontrun{
#' library(ggplot2)
#' ggplot(results, aes(x = ws, y = mean, ymin = min, ymax = max)) +
#'   geom_pointrange()
#' }
#'
#' # what about weekend vs weekday?
#' results2 <- binData(mydata, bin = "ws", uncer = "nox", type = "weekend")
#' \dontrun{
#' ggplot(results2, aes(x = ws, y = mean, ymin = min, ymax = max)) +
#'   geom_pointrange() +
#'   facet_wrap(vars(weekend))
#' }
#'
binData <- function(
  mydata,
  bin = "nox",
  uncer = "no2",
  type = NULL,
  n = 40,
  interval = NULL,
  breaks = NULL,
  conf.int = 0.95,
  B = 250,
  ...
) {
  check_data_frame(mydata)

  # no conditioning is NULL ("default" is accepted for compatibility)
  type <- normalise_type(type)

  # NA is deprecated in favour of NULL
  interval <- na_to_null(interval)
  breaks <- na_to_null(breaks)

  check_string(bin)
  check_string(uncer)
  check_fraction(conf.int, single = TRUE)
  check_number(B, min = 1, whole = TRUE)

  # bin and uncer must be present and numeric
  mydata <- check_data_numeric(mydata, vars = c(bin, uncer))

  if (!is.null(interval)) {
    mydata$interval <- cut(
      mydata[[bin]],
      sort(unique(round_any(
        mydata[[bin]],
        interval
      ))),
      include.lowest = TRUE
    )
  } else if (!is.null(breaks)) {
    mydata$interval <- cut(
      mydata[[bin]],
      breaks = breaks,
      include.lowest = TRUE
    )
  } else {
    mydata$interval <- cut(mydata[[bin]], breaks = n)
  }

  # cut for type
  mydata <- cutData(mydata, type = type, ...)

  # remove any missing intervals
  mydata <- mydata[!is.na(mydata$interval), ]

  # calculate 95% CI in mean
  uncert <- dplyr::reframe(
    mydata,
    bootMeanDF(.data[[uncer]], conf.int = conf.int, B = B),
    .by = dplyr::all_of(c("interval", type))
  )

  # calculate mean for other variables
  means <- dplyr::summarise(
    mydata,
    dplyr::across(dplyr::where(is.numeric), function(x) {
      mean(x, na.rm = TRUE)
    }),
    .by = dplyr::all_of(c("interval", type))
  )

  # join dataframes
  by <- c("interval", type)
  mydata <- dplyr::inner_join(means, uncert, by = by)

  # drop type column if default

  # return
  return(mydata)
}

#' @param x A vector from which the mean and bootstrap confidence intervals in
#'   the mean are to be calculated
#' @rdname bootMeans
#' @order 2
#' @export
bootMeanDF <- function(x, conf.int = 0.95, B = 1000) {
  if (!rlang::is_atomic(x)) {
    cli::cli_abort(c(
      "x" = "{.arg x} should be a vector.",
      "i" = "{.arg x} is {.obj_type_friendly {x}}."
    ))
  }

  check_fraction(conf.int, single = TRUE)
  check_number(B, min = 1, whole = TRUE)

  # x must be numeric; check_data_numeric() works on data frames
  x <- check_data_numeric(data.frame(x = x), vars = "x")$x

  res <- boot_mean(x = x, conf.int = conf.int, B = B)
  res <- data.frame(
    mean = res[1],
    min = res[2],
    max = res[3],
    n = length(stats::na.omit(x))
  )
  return(res)
}

#' bootstrap confidence intervals in the mean of a vector
#' uses a fast CLT-based method for large samples and a bootstrap method for small samples
#' @noRd
boot_mean <- function(
  x,
  conf.int = 0.95,
  B = 500, # number of bootstrap samples
  switch_point = 1000, # threshold for switching between CLT and bootstrap methods
  ...
) {
  # Remove NAs
  x <- x[!is.na(x)]
  n <- length(x)

  # Failsafe for empty or extremely small vectors
  if (n < 2) {
    return(c(mean = mean(x), lower_ci = NA, upper_ci = NA))
  }

  # Routing logic based on sample size
  if (n >= switch_point) {
    # Fast CLT path for large samples
    sample_mean <- mean(x)
    sem <- stats::sd(x) / sqrt(n)
    t_score <- stats::qt(1 - ((1 - conf.int) / 2), df = n - 1)
    margin <- t_score * sem

    return(c(
      Mean = sample_mean,
      Lower = sample_mean - margin,
      Upper = sample_mean + margin
    ))
  } else {
    # Bootstrap path for small samples
    boot_matrix <- matrix(
      sample(x, size = n * B, replace = TRUE),
      nrow = n,
      ncol = B
    )
    boot_means <- colMeans(boot_matrix)
    ci <- stats::quantile(
      boot_means,
      probs = c((1 - conf.int) / 2, 1 - ((1 - conf.int) / 2)),
      names = FALSE
    )

    return(c(Mean = mean(x), Lower = ci[1], Upper = ci[2]))
  }
}

#' difference between bootmeans
#' @noRd
boot_mean_diff <- function(
  mydata,
  x = "x",
  y = "y",
  conf.int = 0.95,
  B = 1000,
  na.rm = FALSE
) {
  ## calculates bootstrap mean differences
  ## assumes y - x
  x.name <- x
  y.name <- y
  x <- stats::na.omit(mydata[[x]])
  y <- stats::na.omit(mydata[[y]])
  Mean <- mean(y) - mean(x)

  if (nrow(mydata) < 2 || is.na(Mean)) {
    res1 <- data.frame(
      variable = x.name,
      Mean = mean(x),
      Lower = NA,
      Upper = NA,
      stringsAsFactors = FALSE
    )

    res2 <- data.frame(
      variable = y.name,
      Mean = mean(y),
      Lower = NA,
      Upper = NA,
      stringsAsFactors = FALSE
    )

    res <- data.frame(
      variable = paste(y.name, "-", x.name),
      Mean = Mean,
      Lower = NA,
      Upper = NA,
      stringsAsFactors = FALSE
    )

    res <- dplyr::bind_rows(res1, res2, res)
    res$variable <- factor(res$variable)
    return(res)
  }

  x <- boot_mean(x, B = B)
  y <- boot_mean(y, B = B)
  quant1 <- stats::quantile(
    x,
    c((1 - conf.int) / 2, (1 + conf.int) / 2),
    na.rm = na.rm
  )
  quant2 <- stats::quantile(
    y,
    c((1 - conf.int) / 2, (1 + conf.int) / 2),
    na.rm = na.rm
  )
  quant <- stats::quantile(
    y - x,
    c((1 - conf.int) / 2, (1 + conf.int) / 2),
    na.rm = na.rm
  )
  names(quant1) <- NULL
  names(quant2) <- NULL
  names(quant) <- NULL

  res1 <- data.frame(
    variable = x.name,
    Mean = mean(x),
    Lower = quant1[1],
    Upper = quant1[2],
    stringsAsFactors = FALSE
  )

  res2 <- data.frame(
    variable = y.name,
    Mean = mean(y),
    Lower = quant2[1],
    Upper = quant2[2],
    stringsAsFactors = FALSE
  )

  res <- data.frame(
    variable = paste(y.name, "-", x.name),
    Mean = Mean,
    Lower = quant[1],
    Upper = quant[2],
    stringsAsFactors = FALSE
  )

  res <- dplyr::bind_rows(res1, res2, res)
  res$variable <- factor(res$variable)
  res
}
