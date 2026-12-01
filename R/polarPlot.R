#' Function for plotting bivariate polar plots with smoothing
#'
#' Function for plotting pollutant concentration in polar coordinates showing
#' concentration by wind speed (or another numeric variable) and direction. Mean
#' concentrations are calculated for wind speed-direction "bins" (e.g.
#' 0-1, 1-2 m/s,...  and 0-10, 10-20 degrees etc.).  To aid interpretation,
#' `gam` smoothing is carried out using `mgcv`.
#'
#' The bivariate polar plot is a useful diagnostic tool for quickly gaining an
#' idea of potential sources. Wind speed is one of the most useful variables to
#' use to separate source types (see references). For example, ground-level
#' concentrations resulting from buoyant plumes from chimney stacks tend to peak
#' under higher wind speed conditions. Conversely, ground-level, non-buoyant
#' plumes such as from road traffic, tend to have highest concentrations under
#' low wind speed conditions. Other sources such as from aircraft engines also
#' show differing characteristics by wind speed.
#'
#' The function has been developed to allow variables other than wind speed to
#' be plotted with wind direction in polar coordinates. The key issue is that
#' the other variable plotted against wind direction should be discriminating in
#' some way. For example, temperature can help reveal high-level sources brought
#' down to ground level in unstable atmospheric conditions, or show the effect a
#' source emission dependent on temperature e.g. biogenic isoprene.
#'
#' The plots can vary considerably depending on how much smoothing is done.  The
#' approach adopted here is based on the very flexible and capable `mgcv`
#' package that uses *Generalized Additive Models*. While methods do exist to
#' find an optimum level of smoothness, they are not necessarily useful. The
#' principal aim of `polarPlot` is as a graphical analysis rather than for
#' quantitative purposes. In this respect the smoothing aims to strike a balance
#' between revealing interesting (real) features and overly noisy data. The
#' defaults used in [polarPlot()] are based on the analysis of data from many
#' different sources. More advanced users may wish to modify the code and adopt
#' other smoothing approaches.
#'
#' Various statistics are possible to consider e.g. mean, maximum, median.
#' `statistic = "max"` is often useful for revealing sources. Pair-wise
#' statistics between two pollutants can also be calculated.
#'
#' The function can also be used to compare two pollutant species through a
#' range of pair-wise statistics (see help on `statistic`) and Grange et al.
#' (2016) (open-access publication link below).
#'
#' Wind direction is split up into 10 degree intervals and the other variable
#' (e.g. wind speed) 30 intervals. These 2D bins are then used to calculate the
#' statistics.
#'
#' These plots often show interesting features at higher wind speeds (see
#' references below). For these conditions there can be very few measurements
#' and therefore greater uncertainty in the calculation of the surface. There
#' are several ways in which this issue can be tackled. First, it is possible to
#' avoid smoothing altogether and use [polarFreq()]. Second, the effect of
#' setting a minimum number of measurements in each wind speed-direction bin can
#' be examined through `min.bin`. It is possible that a single point at high
#' wind speed conditions can strongly affect the surface prediction. Therefore,
#' setting `min.bin = 3`, for example, will remove all wind speed-direction bins
#' with fewer than 3 measurements *before* fitting the surface. Third, consider
#' setting `uncertainty = TRUE`. This option will show the predicted surface
#' together with upper and lower 95% confidence intervals, which take account of
#' the frequency of measurements.
#'
#' @inheritParams shared_openair_params
#'
#' @param mydata A data frame minimally containing a decimal wind direction,
#'   another variable to plot in polar coordinates (the default is a column
#'   `"ws"` --- wind speed) and a pollutant. Should also contain `date` if plots
#'   by time period are required.
#'
#' @param pollutant Mandatory. A pollutant name corresponding to a variable in a
#'   data frame should be supplied e.g. `pollutant = "nox"`. There can also be
#'   more than one pollutant specified e.g. `pollutant = c("nox", "no2")`. The
#'   main use of using two or more pollutants is for model evaluation where two
#'   species would be expected to have similar concentrations. This saves the
#'   user stacking the data and it is possible to work with columns of data
#'   directly. A typical use would be `pollutant = c("obs", "mod")` to compare
#'   two columns `"obs"` (the observations) and `"mod"` (modelled
#'   values). When pair-wise statistics such as Pearson correlation and
#'   regression techniques are to be plotted, `pollutant` takes two elements
#'   too. For example, `pollutant = c("bc", "pm25")` where `"bc"` is a function
#'   of `"pm25"`.
#'
#' @param x Name of variable to plot against wind direction in polar
#'   coordinates, the default is wind speed, `"ws"`.
#'
#' @param statistic The statistic that should be applied to each wind
#'   speed/direction bin. Because of the smoothing involved, the colour scale
#'   for some of these statistics is only to provide an indication of overall
#'   pattern and should not be interpreted in concentration units e.g. for
#'   `statistic = "weighted.mean"` where the bin mean is multiplied by the bin
#'   frequency and divided by the total frequency. In many cases using
#'   `polarFreq` will be better. Setting `statistic = "weighted.mean"` can be
#'   useful because it provides an indication of the concentration * frequency
#'   of occurrence and will highlight the wind speed/direction conditions that
#'   dominate the overall mean. Can be:
#'
#'   - `"mean"` (default), `"median"`, `"max"`
#'     (maximum), `"frequency"`. `"stdev"` (standard deviation),
#'     `"weighted.mean"`.
#'
#'   - `"percentile"` calculates a percentile of `pollutant` in each bin; see
#'     `percentile`.
#'
#'   - `statistic = "nwr"` Implements the Non-parametric Wind
#'     Regression approach of Henry et al. (2009) that uses kernel smoothers. The
#'     `openair` implementation is not identical because Gaussian kernels are
#'     used for both wind direction and speed. The smoothing is controlled by
#'     `ws_spread` and `wd_spread`.
#'
#'   - `statistic = "cpf"` the conditional probability function (CPF)
#'     is plotted and a single (usually high) percentile level is supplied. The
#'     CPF is defined as CPF = my/ny, where my is the number of samples in the y
#'     bin (by default a wind direction, wind speed interval) with mixing ratios
#'     greater than the *overall* percentile concentration, and ny is the
#'     total number of samples in the same wind sector (see Ashbaugh et al.,
#'     1985). Note that percentile intervals can also be considered; see
#'     `percentile` for details.
#'
#'   - When `statistic = "r"` or `statistic = "Pearson"`, the
#'     Pearson correlation coefficient is calculated for *two* pollutants.
#'     The calculation involves a weighted Pearson correlation coefficient, which
#'     is weighted by Gaussian kernels for wind direction an the radial variable
#'     (by default wind speed). More weight is assigned to values close to a wind
#'     speed-direction interval. Kernel weighting is used to ensure that all data
#'     are used rather than relying on the potentially small number of values in a
#'     wind speed-direction interval.
#'
#'   - When `statistic = "Spearman"`, the Spearman correlation
#'     coefficient is calculated for *two* pollutants. The calculation
#'     involves a weighted Spearman correlation coefficient, which is weighted by
#'     Gaussian kernels for wind direction an the radial variable (by default wind
#'     speed). More weight is assigned to values close to a wind speed-direction
#'     interval. Kernel weighting is used to ensure that all data are used rather
#'     than relying on the potentially small number of values in a wind
#'     speed-direction interval.
#'
#'   - `"slope"` and `"intercept"` are the kernel-weighted least squares
#'     regression slope and intercept for *two* pollutants, where `pollutant =
#'     c("y", "x")` fits `y = m.x + c`. Robust regression is usually preferable.
#'
#'   - `"robust_slope"` and `"robust_intercept"` use robust (M-estimator)
#'     regression, and `"quantile_slope"` and `"quantile_intercept"` use
#'     quantile regression for a particular quantile level (see `tau`).
#'
#'   - `"york_slope"` is another option for pair-wise statistics which
#'     uses the *York regression method* to estimate the slope. In this
#'     method the uncertainties in `x` and `y` are used in the
#'     determination of the slope. The uncertainties are provided by
#'     `x_error` and `y_error` --- see below.
#'
#' @param exclude.missing Setting this option to `TRUE` (the default) removes
#'   points from the plot that are too far from the original data. The smoothing
#'   routines will produce predictions at points where no data exist i.e. they
#'   predict. By removing the points too far from the original data produces a
#'   plot where it is clear where the original data lie. If set to `FALSE`
#'   missing data will be interpolated.
#'
#' @param uncertainty Should the uncertainty in the calculated surface be shown?
#'   If `TRUE` three plots are produced on the same scale showing the predicted
#'   surface together with the estimated lower and upper uncertainties at the
#'   95% confidence interval. Calculating the uncertainties is useful to
#'   understand whether features are real or not.  For example, at high wind
#'   speeds where there are few data there is greater uncertainty over the
#'   predicted values. The uncertainties are calculated using the GAM and
#'   weighting is done by the frequency of measurements in each wind
#'   speed-direction bin. Note that if uncertainties are calculated then the
#'   `type` is set to `NULL`.
#'
#' @param percentile If `statistic = "percentile"` then `percentile` is used,
#'   expressed from 0 to 100. Note that the percentile value is calculated in
#'   the wind speed, wind direction "bins". For this reason it can also
#'   be useful to set `min.bin` to ensure there are a sufficient number of
#'   points available to estimate a percentile. See `quantile` for more details
#'   of how percentiles are calculated.
#'
#'   `percentile` is also used for the Conditional Probability Function (CPF)
#'   plots. `percentile` can be of length two, in which case the percentile
#'   *interval* is considered for use with CPF. For example, `percentile = c(90,
#'   100)` will plot the CPF for concentrations between the 90 and 100th
#'   percentiles. Percentile intervals can be useful for identifying specific
#'   sources. In addition, `percentile` can also be of length 3. The third value
#'   is the "trim" value to be applied. When calculating percentile
#'   intervals many can cover very low values where there is no useful
#'   information. The trim value ensures that values greater than or equal to
#'   the trim * mean value are considered *before* the percentile intervals are
#'   calculated. The effect is to extract more detail from many source
#'   signatures. See the manual for examples. Finally, if the trim value is less
#'   than zero the percentile range is interpreted as absolute concentration
#'   values and subsetting is carried out directly.
#'
#'   For CPF, the concentration threshold(s) are calculated once from all of the
#'   data, so the same threshold is used in every `type` panel and, if there
#'   are several `pollutant`s, for every pollutant. This makes panels directly
#'   comparable (e.g., `pollutant = c("obs", "mod")`), but pollutants on
#'   different scales should be plotted separately.
#'
#' @param weights At the edges of the plot there may only be a few data points
#'   in each wind speed-direction interval, which could in some situations
#'   distort the plot if the concentrations are high. `weights` applies a
#'   weighting to reduce their influence. For example and by default if only a
#'   single data point exists then the weighting factor is 0.25 and for two
#'   points 0.5. To not apply any weighting and use the data as is, use `weights
#'   = c(1, 1, 1)`.
#'
#'   An alternative to down-weighting these points they can be removed
#'   altogether using `min.bin`.
#'
#' @param min.bin The minimum number of points allowed in a wind speed/wind
#'   direction bin.  The default is 1. A value of two requires at least 2 valid
#'   records in each bin an so on; bins with less than 2 valid records are set
#'   to NA. Care should be taken when using a value > 1 because of the risk of
#'   removing real data points. It is recommended to consider your data with
#'   care. Also, the `polarFreq` function can be of use in such circumstances.
#'
#' @param col.na When `min.bin` is > 1 it can be useful to show where data are
#'   removed on the plots. This is done by shading the missing data in `col.na`.
#'   To not highlight missing data when `min.bin` > 1 choose `col.na =
#'   "transparent"`.
#'
#' @param upper This sets the upper limit wind speed to be used. Often there are
#'   only a relatively few data points at very high wind speeds and plotting all
#'   of them can reduce the useful information in the plot.
#'
#' @param units How the radial axis is described in the caption ("Radial axis
#'   shows ..."), when `annotate = TRUE`. Defaults to the name of `x`, e.g.,
#'   `units = "wind speed (m/s)"`.
#'
#' @param force.positive The default is `TRUE`. Sometimes if smoothing data with
#'   steep gradients it is possible for predicted values to be negative.
#'   `force.positive = TRUE` ensures that predictions remain positive. This is
#'   useful for several reasons. First, with lots of missing data more
#'   interpolation is needed and this can result in artefacts because the
#'   predictions are too far from the original data. Second, if it is known
#'   beforehand that the data are all positive, then this option carries that
#'   assumption through to the prediction. The only likely time where setting
#'   `force.positive = FALSE` would be if background concentrations were first
#'   subtracted resulting in data that is legitimately negative. For the vast
#'   majority of situations it is expected that the user will not need to alter
#'   the default option. It has no effect for pair-wise statistics (e.g.,
#'   `statistic = "r"` or `"slope"`), which can legitimately be negative.
#'
#' @param k This is the smoothing parameter used by the `gam` function in
#'   package `mgcv`. Typically, value of around 100 (the default) seems to be
#'   suitable and will resolve important features in the plot. The most
#'   appropriate choice of `k` is problem-dependent; but extensive testing of
#'   polar plots for many different problems suggests a value of `k` of about
#'   100 is suitable. Setting `k` to higher values will not tend to affect the
#'   surface predictions by much but will add to the computation time. Lower
#'   values of `k` will increase smoothing. Sometimes with few data to plot
#'   `polarPlot` will fail. Under these circumstances it can be worth lowering
#'   the value of `k`. When `statistic = "nwr"`, `k` defaults to `200` instead,
#'   as the kernel smoothing already makes the surface smooth.
#'
#' @param normalise If `TRUE` concentrations are normalised by dividing by their
#'   mean value. This is done *after* fitting the smooth surface. This option is
#'   particularly useful if one is interested in the patterns of concentrations
#'   for several pollutants on different scales e.g. NOx and CO. Often useful if
#'   more than one `pollutant` is chosen.
#'
#' @param ws_spread The value of sigma used for Gaussian kernel weighting of
#'   wind speed when `statistic = "nwr"` or when correlation and regression
#'   statistics are used such as *r*. Default is `1.5`.
#'
#' @param wd_spread The value of sigma used for Gaussian kernel weighting of
#'   wind direction when `statistic = "nwr"` or when correlation and regression
#'   statistics are used such as *r*. Default is `5`.
#'
#' @param x_error The `x` error / uncertainty used when `statistic =
#'   "york_slope"`.
#'
#' @param y_error The `y` error / uncertainty used when `statistic =
#'   "york_slope"`.
#'
#' @param kernel Type of kernel used for the weighting procedure for when
#'   correlation or regression techniques are used. Only `"gaussian"` is
#'   supported but this may be enhanced in the future.
#'
#' @param formula.label When pair-wise statistics such as regression slopes are
#'   calculated and plotted, should a formula label be displayed?
#'   `formula.label` will also determine whether the concentration threshold
#'   (or interval) is printed when `statistic = "cpf"`.
#'
#' @param tau The quantile to be estimated when `statistic` is set to
#'   `"quantile.slope"`. Default is `0.5` which is equal to the median and will
#'   be ignored if `"quantile.slope"` is not used.
#'
#' @return an [openair][openair-package] object. `data` contains the predicted
#'   surface, with columns:
#'
#'   - `u` and `v`, the Cartesian coordinates of each grid point, on the scale
#'   of `x` shifted to start at zero.
#'
#'   - `z`, the predicted value of `statistic` at that point (a factor if
#'   `breaks` are used).
#'
#'   - `x` and `wd`, the polar coordinates of each grid point, with `x` on its
#'   original scale (whatever the name of the `x` variable).
#'
#'   - One column per `type`, a `variable` column when several `pollutant`s
#'   are plotted, or an `uncertainty` column when `uncertainty = TRUE`.
#'
#'   The range of `x` is also returned as the `"radial_scale"` attribute of
#'   `data`.
#' @author David Carslaw
#' @family polar directional analysis functions
#' @references
#'
#' Ashbaugh, L.L., Malm, W.C., Sadeh, W.Z., 1985. A residence time probability
#' analysis of sulfur concentrations at ground canyon national park. Atmospheric
#' Environment 19 (8), 1263-1270.
#'
#' Carslaw, D.C., Beevers, S.D, Ropkins, K and M.C. Bell (2006). Detecting and
#' quantifying aircraft and other on-airport contributions to ambient nitrogen
#' oxides in the vicinity of a large international airport.  Atmospheric
#' Environment. 40/28 pp 5424-5434.
#'
#' Carslaw, D.C., & Beevers, S.D. (2013). Characterising and understanding
#' emission sources using bivariate polar plots and k-means clustering.
#' Environmental Modelling & Software, 40, 325-329. DOI:
#' 10.1016/j.envsoft.2012.09.005.
#'
#' Henry, R.C., Chang, Y.S., Spiegelman, C.H., 2002. Locating nearby sources of
#' air pollution by nonparametric regression of atmospheric concentrations on
#' wind direction. Atmospheric Environment 36 (13), 2237-2244.
#'
#' Henry, R., Norris, G.A., Vedantham, R., Turner, J.R., 2009. Source region
#' identification using Kernel smoothing. Environ. Sci. Technol. 43 (11),
#' 4090e4097. DOI: 10.1021/es8011723.
#'
#' Uria-Tellaetxe, I. and D.C. Carslaw (2014). Source identification using a
#' conditional bivariate Probability function. Environmental Modelling &
#' Software, Vol. 59, 1-9.
#'
#' Westmoreland, E.J., N. Carslaw, D.C. Carslaw, A. Gillah and E. Bates (2007).
#' Analysis of air quality within a street canyon using statistical and
#' dispersion modelling techniques. Atmospheric Environment. Vol.  41(39), pp.
#' 9195-9205.
#'
#' Yu, K.N., Cheung, Y.P., Cheung, T., Henry, R.C., 2004. Identifying the impact
#' of large urban airports on local air quality by nonparametric regression.
#' Atmospheric Environment 38 (27), 4501-4507.
#'
#' Grange, S. K., Carslaw, D. C., & Lewis, A. C. 2016. Source apportionment
#' advances with bivariate polar plots, correlation, and regression techniques.
#' Atmospheric Environment. 145, 128-134. DOI: 10.1016/j.atmosenv.2016.09.016.
#' @examples
#'
#' # basic plot
#' polarPlot(mydata, pollutant = "nox")
#' \dontrun{
#'
#' # polarPlots by year on same scale
#' polarPlot(mydata, pollutant = "so2", type = "year", title = "polarPlot of so2")
#'
#' # set minimum number of bins to be used to see if pattern remains similar
#' polarPlot(mydata, pollutant = "nox", min.bin = 3)
#'
#' # plot by day of the week
#' polarPlot(mydata, pollutant = "pm10", type = "weekday")
#'
#' # show the 95% confidence intervals in the surface fitting
#' polarPlot(mydata, pollutant = "so2", uncertainty = TRUE)
#'
#'
#' # Pair-wise statistics
#' # Pearson correlation
#' polarPlot(mydata, pollutant = c("pm25", "pm10"), statistic = "r")
#'
#' # Robust regression slope, takes a bit of time
#' polarPlot(mydata, pollutant = c("pm25", "pm10"), statistic = "robust.slope")
#'
#' # Least squares regression works too but it is not recommended, use robust
#' # regression
#' # polarPlot(mydata, pollutant = c("pm25", "pm10"), statistic = "slope")
#' }
#'
#' @export
polarPlot <-
  function(
    mydata,
    pollutant = "nox",
    x = "ws",
    wd = "wd",
    type = NULL,
    statistic = "mean",
    limits = NULL,
    breaks = NULL,
    trans = FALSE,
    exclude.missing = TRUE,
    uncertainty = FALSE,
    percentile = NA,
    cols = "default",
    theme = "default",
    weights = c(0.25, 0.5, 0.75),
    min.bin = 1,
    col.na = "grey",
    upper = NA,
    angle.scale = 315,
    compass.points = 4,
    units = x,
    force.positive = TRUE,
    k = 100,
    normalise = FALSE,
    key.title = paste(statistic, pollutant, sep = " "),
    key.columns = NULL,
    key.rows = NULL,
    key.position = "right",
    auto.text = TRUE,
    ws_spread = 1.5,
    wd_spread = 5,
    x_error = NA,
    y_error = NA,
    kernel = "gaussian",
    formula.label = TRUE,
    tau = 0.5,
    plot = TRUE,
    key = NULL,
    ...
  ) {
    # no conditioning is NULL ("default" is accepted for compatibility)
    type <- normalise_type(type)

    if (!is.character(statistic) || length(statistic) != 1L) {
      cli::cli_abort(
        "{.arg statistic} must be a single string, not {.obj_type_friendly {statistic}}."
      )
    }

    if (statistic == "percentile" && is.na(percentile[1])) {
      cli::cli_warn("{.arg percentile} value missing, using 50.")
      percentile <- 50
    }

    if (statistic == "cpf" && is.na(percentile[1])) {
      cli::cli_warn("{.arg percentile} value missing, using 75.")
      percentile <- 75
    }

    # Allow for period notation
    statistic <- gsub("\\.| ", "_", statistic)

    all_stats <- c(
      "mean",
      "median",
      "frequency",
      "max",
      "stdev",
      "weighted_mean",
      "percentile",
      "cpf",
      "nwr",
      polar_pair_stats
    )
    if (!statistic %in% all_stats) {
      cli::cli_abort(c(
        "{.arg statistic} {.val {statistic}} not recognised.",
        "i" = "Must be one of {.or {.val {all_stats}}}."
      ))
    }

    if (statistic %in% polar_pair_stats && length(pollutant) != 2) {
      cli::cli_abort(c(
        "{.code statistic = \"{statistic}\"} needs exactly two pollutants.",
        "x" = "{length(pollutant)} {cli::qty(length(pollutant))}pollutant{?s} \\
        given: {.field {pollutant}}."
      ))
    }

    if (
      statistic == "york_slope" &&
        (length(x_error) != 1L ||
          length(y_error) != 1L ||
          is.na(x_error) ||
          is.na(y_error))
    ) {
      cli::cli_abort(c(
        "{.code statistic = \"york_slope\"} needs {.arg x_error} and \\
        {.arg y_error}.",
        "i" = "Set them to the names of the columns holding the \\
        uncertainties in {.field {pollutant[2]}} and {.field {pollutant[1]}}."
      ))
    }

    check_polar_percentile(statistic, percentile)

    check_type(type, max = 2)

    # can't have conditioning here
    if (uncertainty) {
      if (!is.null(type)) {
        cli::cli_warn(
          "{.arg type} is ignored when {.code uncertainty = TRUE}."
        )
      }
      type <- NULL
    }

    if (uncertainty && length(pollutant) > 1) {
      cli::cli_abort(
        "Can only have one {.arg pollutant} when {.code uncertainty = TRUE}."
      )
    }

    if (!is.numeric(weights) || length(weights) != 3 || anyNA(weights)) {
      cli::cli_abort(
        "{.arg weights} must be three numbers, for bins with 1, 2 and 3 \\
        observations."
      )
    }

    if (length(upper) != 1L || !(is.na(upper) || is.numeric(upper))) {
      cli::cli_abort(
        "{.arg upper} must be {.code NA} or a single number, not \\
        {.obj_type_friendly {upper}}."
      )
    }

    if (
      !is.numeric(min.bin) ||
        length(min.bin) != 1L ||
        is.na(min.bin) ||
        min.bin < 0
    ) {
      cli::cli_abort("{.arg min.bin} must be a single number of 0 or more.")
    }

    if (!is.numeric(k) || length(k) != 1L || is.na(k) || k < 1) {
      cli::cli_abort("{.arg k} must be a single positive number.")
    }

    if (
      !is.null(limits) &&
        !(is.numeric(limits) && length(limits) == 2L)
    ) {
      cli::cli_abort(
        "{.arg limits} must be {.code NULL} or two numbers, e.g. \\
        {.code c(0, 100)}."
      )
    }

    kernel <- rlang::arg_match(kernel, "gaussian")

    # check key.position
    key.position <- check_key_position(key.position, key)

    # default colour based on theme
    if (missing(cols)) {
      cols <- get_theme_cols(cols, theme, "seq")
    }
    if (missing(col.na)) {
      col.na <- get_theme_col_na(col.na, theme)
    }

    # extra.args setup
    extra.args <- capture_dots(...)
    col.na <- extra.args$mis.col %||% col.na

    extra.args$annotate <- extra.args$annotate %||% TRUE

    # deal with breaks
    break_opts <- resolve_break_opts(breaks, extra.args)

    # internal: `cluster = TRUE` (passed in `...` by polarCluster(), directly
    # or via polarDiff()) returns a lower resolution surface for clustering
    cluster <- isTRUE(extra.args$cluster)
    extra.args$cluster <- NULL

    # default legend title, e.g., "mean" over "nox"
    if (missing(key.title)) {
      key.title <- polar_key_title(
        statistic,
        pollutant = pollutant,
        percentile = percentile,
        tau = tau,
        normalise = normalise,
        sep = if (key.position %in% c("top", "bottom")) " " else "\n"
      )
    }
    # check if key.header / key.footer are being used
    key.title <- check_key_header(key.title, extra.args)

    # extract variables of interest
    vars <- c(wd, x, pollutant)

    if (statistic == "york_slope") {
      vars <- c(vars, x_error, y_error)
    }

    if (any(type %in% date_types)) {
      vars <- c(vars, "date")
    }

    # `wd` is checked and cleaned like wind direction (e.g., north is 360).
    # `x` is not passed as `ws`, as it may legitimately be negative.
    mydata <- check_prep(
      mydata,
      vars,
      type,
      wd = wd,
      require_data = TRUE
    ) |>
      check_numeric(vars = setdiff(vars, "date"))

    mydata <- stats::na.omit(mydata)

    check_polar_data(mydata, pollutant = pollutant, x = x, wd = wd)

    # pair-wise statistics (correlations, slopes, intercepts) can legitimately
    # be negative, so are never square-root transformed
    if (statistic %in% polar_pair_stats) {
      force.positive <- FALSE
    }

    # warn if a high proportion of any pollutant is negative
    if (force.positive) {
      mostly_negative <- pollutant[purrr::map_lgl(
        pollutant,
        \(p) mean(mydata[[p]] < 0) > 0.1
      )]
      if (length(mostly_negative) > 0) {
        cli::cli_warn(
          "More than 10% of {.field {mostly_negative}} {?is/are} negative; \\
          set {.code force.positive = FALSE}?"
        )
      }
    }

    # shift `x` to start at zero, so the radial axis starts at zero even for
    # variables that can be negative (e.g., temperature). The original range
    # is restored for plotting, and returned as the "radial_scale" attribute
    radial_scale <- range(mydata[[x]])
    mydata[[x]] <- mydata[[x]] - radial_scale[1]

    # several pollutants (e.g., c("obs", "mod")) are stacked and shown in
    # separate panels, as an extra `type` called "variable". Pair-wise
    # statistics instead need the two pollutants side by side.
    if (length(pollutant) > 1 && !statistic %in% polar_pair_stats) {
      if (length(type) > 1) {
        cli::cli_warn(c(
          "Only one {.arg type} can be used with several pollutants; using \\
          {.val {type[1]}}.",
          "i" = "The pollutants are shown in separate panels, as a second \\
          {.arg type}."
        ))
        type <- type[1]
      }

      # use pollutants as conditioning variables
      mydata <- tidyr::pivot_longer(
        mydata,
        cols = dplyr::all_of(pollutant),
        names_to = "variable",
        values_to = "value"
      )
      mydata$variable <- factor(mydata$variable, levels = pollutant)
      # now set pollutant to "value"
      pollutant <- "value"

      type <- c(type, "variable")
    }

    # cutData depending on type
    mydata <- cutData(mydata, type, ...)

    # range of the (shifted) radial variable
    max.ws <- max(mydata[[x]], na.rm = TRUE)
    min.ws <- min(mydata[[x]], na.rm = TRUE)

    # `upper` limits the radial axis; if not set, show all the data. It is
    # given in the units of `x`, so is shifted like `x` for fitting, but the
    # axis limit `rlim` stays on the original scale, as the plot is drawn there
    if (is.na(upper)) {
      upper <- max.ws
      rlim <- c(NA, NA)
      clip <- FALSE
    } else {
      if (upper <= radial_scale[1]) {
        cli::cli_abort(
          "{.arg upper} ({upper}) must be greater than the minimum of \\
          {.field {x}} ({radial_scale[1]})."
        )
      }
      rlim <- c(NA, upper)
      upper <- upper - radial_scale[1]
      clip <- TRUE
    }

    # grid resolution: wd in 10 degree bins if already binned that way, else 5
    # (2 for NWR, which also uses finer x bins and, unless `k` is given, less
    # smoothing)
    nwr <- statistic == "nwr"
    wd.int <- if (all(mydata[[wd]] %% 10 == 0)) 10 else if (nwr) 2 else 5
    ws_bins <- if (nwr) 40 else 30
    if (nwr && missing(k)) {
      k <- 200
    }

    grid <- polar_grid(
      x_range = c(min.ws, max.ws),
      wd.int = wd.int,
      ws_bins = ws_bins,
      upper = upper
    )

    # CPF threshold: one value, or an interval (lower, upper). Calculated from
    # all the data, i.e., across all `type` panels and all pollutants
    Pval <- if (statistic == "cpf") {
      polar_cpf_threshold(mydata[[pollutant]], percentile)
    }

    sub <- polar_caption(
      statistic,
      pollutant = pollutant,
      x = units,
      percentile = percentile,
      Pval = Pval,
      formula.label = formula.label,
      annotate = extra.args$annotate
    )

    # calculate the statistic on the grid and fit a surface, for one panel
    fit_panel <- function(df) {
      bins <- polar_bin(
        df,
        grid = grid,
        wd_col = wd,
        x_col = x,
        pollutant = pollutant,
        statistic = statistic,
        min.bin = min.bin,
        Pval = Pval,
        percentile = percentile,
        tau = tau,
        ws_spread = ws_spread,
        wd_spread = wd_spread,
        x_error = x_error,
        y_error = y_error
      )

      surface <- polar_fit(
        bins,
        grid = grid,
        weights = weights,
        min.bin = min.bin,
        force.positive = force.positive,
        uncertainty = uncertainty,
        exclude.missing = exclude.missing,
        k = k,
        # lower resolution output for clustering
        n_out = if (cluster) 101 else 201
      )

      if (!is.null(surface)) {
        return(surface)
      }

      # the surface couldn't be fitted: explain why, then (unless uncertainty
      # is needed) fall back to the unsmoothed values
      panel <- if (!is.null(type)) {
        paste(
          purrr::map_chr(type, \(t) as.character(df[[t]][1])),
          collapse = ", "
        )
      }
      hints <- polar_fit_hints(
        binned = bins$z,
        x_col = x,
        n_obs = nrow(df),
        k = k,
        min.bin = min.bin,
        statistic = statistic
      )

      if (uncertainty) {
        cli::cli_abort(c(
          "Not enough data to fit a surface with {.code uncertainty = TRUE}.",
          hints
        ))
      }

      cli::cli_warn(c(
        "Not enough data to fit a surface{panel_text(panel)}; showing \\
        unsmoothed values instead.",
        hints
      ))
      polar_unfitted(bins, min.bin = min.bin)
    }

    # if min.bin > 1, `res` also flags points near any data (`near_data`) so
    # bins removed by min.bin can be shown in `col.na`
    res <- map_type(mydata, type, fit_panel)

    # smoothing can overshoot a statistic's natural range, especially at the
    # edges where there are few data: keep probabilities within [0, 1] and
    # correlations within [-1, 1]
    z_range <- if (statistic == "cpf") {
      c(0, 1)
    } else if (statistic %in% c("r", "Pearson", "Spearman")) {
      c(-1, 1)
    }
    if (!is.null(z_range)) {
      res$z <- pmin(pmax(res$z, z_range[1]), z_range[2])
    }

    # remove wind speeds > upper to make a circle
    if (clip) {
      outside <- (res$u^2 + res$v^2)^0.5 > upper
      res$z[outside] <- NA
      if ("near_data" %in% names(res)) res$near_data[outside] <- FALSE
    }

    # normalise by dividing by the mean of each panel, if needed
    if (normalise) {
      res <- dplyr::mutate(
        res,
        z = .data$z / mean(.data$z, na.rm = TRUE),
        .by = dplyr::all_of(type)
      )
    }

    # uncertainty: show the prediction and its lower and upper intervals as
    # three panels, in a row unless the user set the layout
    if (uncertainty) {
      type <- "uncertainty"
      if (is.null(extra.args$nrow) && is.null(extra.args$ncol)) {
        extra.args$ncol <- 3L
        extra.args$nrow <- 1L
      }
    }

    # restore to polar coordinates
    plot_data <-
      res |>
      dplyr::mutate(
        x = sqrt(.data$u^2 + .data$v^2),
        wd = 270 - atan2(.data$v, .data$u) * (180 / pi),
        wd = (wd + 180) %% 360
      )

    # if not exclude missing, ensure a 'circular' plot limited by `upper`
    if (!exclude.missing) {
      plot_data <- dplyr::filter(plot_data, .data$x <= upper)
    }

    # if min.bin removed bins, keep missing z near data (shown in `col.na`);
    # otherwise drop all missing z
    if ("near_data" %in% names(plot_data)) {
      plot_data <- dplyr::filter(
        plot_data,
        !is.na(.data$z) | .data$near_data
      ) |>
        dplyr::select(!"near_data")
    } else {
      plot_data <- tidyr::drop_na(plot_data, "z")
    }

    if (all(is.na(plot_data$z))) {
      cli::cli_abort(c(
        "No surface values could be calculated, so there is nothing to plot.",
        "i" = if (normalise) {
          "{.code normalise = TRUE} divides by the mean, which is zero or \\
          missing here."
        },
        "i" = "See any warnings above for details."
      ))
    }

    # undo the shift of `x` to start at zero
    plot_data <-
      dplyr::mutate(
        plot_data,
        x = scales::rescale(
          .data$x,
          to = radial_scale,
          from = c(0, diff(radial_scale))
        )
      )

    # handle breaks
    categorical <- !is.null(break_opts$breaks)
    plot_data$z <- cut_plot_breaks(
      plot_data$z,
      break_opts
    )

    # make plot
    thePlot <-
      plot_data |>
      dplyr::arrange(!is.na(.data$z), .data$z) |>
      ggplot2::ggplot(ggplot2::aes(x = .data$wd, y = .data$x)) +
      ggplot2::geom_point(
        ggplot2::aes(colour = .data$z, fill = .data$z),
        shape = 21,
        key_glyph = "rect",
        show.legend = TRUE
      ) +
      ggplot2::ggproto(
        NULL,
        ggplot2::coord_radial(r.axis.inside = angle.scale, rlim = rlim),
        inner_radius = c(0, 1) * 0.475
      ) +
      scale_x_compass(points = compass.points) +
      ggplot2::scale_y_continuous(
        limits = range(pretty(plot_data$x, 20)),
        expand = ggplot2::expansion()
      ) +
      {
        if (categorical) {
          list(
            ggplot2::scale_color_manual(
              values = resolve_colour_opts(cols, nlevels(plot_data$z)),
              aesthetics = c("fill", "colour"),
              na.value = col.na,
              drop = FALSE
            ),
            ggplot2::guides(
              fill = guide_openair(
                key.position,
                reverse = TRUE,
                ncol = key.columns,
                nrow = key.rows
              ),
              color = ggplot2::guide_none()
            )
          )
        } else {
          list(
            ggplot2::scale_color_gradientn(
              colours = resolve_colour_opts(cols, 100),
              aesthetics = c("fill", "colour"),
              oob = scales::oob_squish,
              na.value = col.na,
              limits = limits,
              trans = get_scale_transform(trans)
            ),
            ggplot2::guides(
              fill = guide_openair(key.position, type = "colourbar"),
              color = ggplot2::guide_none()
            )
          )
        }
      } +
      theme_openair(
        theme = theme,
        coord = "radial",
        key.position,
        extra.args = extra.args,
        panel.ontop = TRUE
      ) +
      annotate_compass_points(
        points = compass.points,
        size = if (extra.args$annotate) {
          if (is.null(extra.args$fontsize)) 3 else extra.args$fontsize / 3
        } else {
          0
        },
        theme = theme
      ) +
      labs_openair(
        extra.args,
        auto.text,
        caption = sub,
        fill = key.title
      ) +
      theme_legend_key(key.position) +
      get_facet(
        type,
        extra.args = extra.args,
        auto.text = auto.text,
        wd.res = extra.args$wd.res %||% 8
      )

    if (plot) {
      plot(thePlot)
    }

    # the original range of `x`, useful for re-plotting variables that can be
    # negative, such as temperature
    attr(plot_data, "radial_scale") <- radial_scale

    output <- list(
      plot = thePlot,
      data = dplyr::tibble(plot_data),
      call = match.call()
    )
    class(output) <- "openair"
    invisible(output)
  }


# Constants ---------------------------------------------------------------

# Statistics calculated pair-wise between two pollutants, using kernel weighting
polar_pair_stats <- c(
  "r",
  "slope",
  "intercept",
  "robust_slope",
  "robust_intercept",
  "quantile_slope",
  "quantile_intercept",
  "Pearson",
  "Spearman",
  "york_slope"
)


# Input checks ------------------------------------------------------------

# Check `percentile` for `statistic = "percentile"` or `"cpf"`
check_polar_percentile <- function(
  statistic,
  percentile,
  call = rlang::caller_env()
) {
  if (!statistic %in% c("percentile", "cpf")) {
    return(invisible())
  }

  max_len <- if (statistic == "cpf") 3L else 1L
  if (
    !is.numeric(percentile) ||
      anyNA(percentile) ||
      !length(percentile) %in% seq_len(max_len)
  ) {
    what <- if (max_len == 1L) "a single number" else "one to three numbers"
    cli::cli_abort(
      c(
        "{.arg percentile} must be {what} when \\
        {.code statistic = \"{statistic}\"}.",
        "i" = if (statistic == "cpf") {
          "Use one value for a threshold, two for an interval, or three for \\
          an interval with a trim value."
        }
      ),
      call = call
    )
  }

  # a negative trim value means the interval is in absolute concentrations
  absolute <- length(percentile) == 3L && percentile[3] < 0
  if (absolute) {
    return(invisible())
  }

  probs <- percentile[seq_len(min(2L, length(percentile)))]

  if (any(probs < 0 | probs > 100)) {
    cli::cli_abort(
      "{.arg percentile} must be between 0 and 100, not {probs}.",
      call = call
    )
  }

  if (length(probs) == 2L && probs[1] >= probs[2]) {
    cli::cli_abort(
      "The {.arg percentile} interval must be increasing, not \\
      {.code c({probs[1]}, {probs[2]})}.",
      call = call
    )
  }

  if (all(probs > 0 & probs < 1)) {
    cli::cli_warn(
      c(
        "{.arg percentile} is on a 0-100 scale, so {probs} means the \\
        {probs}th percentile.",
        "i" = "Did you mean {.code percentile = {probs * 100}}?"
      ),
      call = call
    )
  }

  invisible()
}

# Check the prepared (complete-case) data can be used to fit a surface
check_polar_data <- function(
  mydata,
  pollutant,
  x,
  wd,
  call = rlang::caller_env()
) {
  if (nrow(mydata) == 0L) {
    cli::cli_abort(
      c(
        "There are no rows where {.field {unique(c(pollutant, x, wd))}} are \\
        all present, so there is nothing to plot.",
        "i" = if (length(pollutant) > 1L) {
          "Rows missing any one pollutant are removed; try plotting the \\
          pollutants separately."
        }
      ),
      call = call
    )
  }

  if (length(unique(mydata[[x]])) < 2L) {
    cli::cli_abort(
      c(
        "{.field {x}} has only one value ({mydata[[x]][1]}), so a surface \\
        can't be fitted.",
        "i" = "The radial variable {.arg x} needs a range of values."
      ),
      call = call
    )
  }

  # check_prep() sets north to 360, so ignore that when checking the range
  wd_vals <- mydata[[wd]][mydata[[wd]] != 360]
  if (
    length(wd_vals) > 0L &&
      max(wd_vals) <= 2 * pi + 1e-6 &&
      any(wd_vals %% 1 != 0)
  ) {
    cli::cli_warn(
      c(
        "All values of {.field {wd}} are between 0 and {.code 2 * pi}; is it \\
        in radians?",
        "i" = "Wind direction should be in degrees (0 to 360)."
      ),
      call = call
    )
  }

  invisible()
}


# Labels ------------------------------------------------------------------

# Default legend title: the statistic, then what it is of (e.g., "mean" and
# "nox"), separated by `sep`
polar_key_title <- function(
  statistic,
  pollutant,
  percentile,
  tau,
  normalise,
  sep
) {
  what <- switch(
    statistic,
    nwr = "NWR",
    weighted_mean = "weighted mean",
    percentile = paste(ordinal(percentile), "percentile"),
    cpf = "CPF probability",
    r = ,
    Pearson = "Pearson correlation",
    Spearman = "Spearman correlation",
    robust_slope = "robust slope",
    robust_intercept = "robust intercept",
    york_slope = "York regression slope",
    quantile_slope = paste0("quantile slope (tau: ", tau, ")"),
    quantile_intercept = paste0("quantile intercept (tau: ", tau, ")"),
    statistic
  )

  # regression terms follow the caption's formula, y = m.x + c
  of <- if (statistic %in% c("r", "Pearson", "Spearman")) {
    paste0("corr(", pollutant[1], ", ", pollutant[2], ")")
  } else if (grepl("slope", statistic)) {
    "m"
  } else if (grepl("intercept", statistic)) {
    "c"
  } else if (normalise) {
    "normalised level"
  } else {
    paste(pollutant, collapse = ", ")
  }

  paste(what, of, sep = sep)
}

# Plot caption: what the radial axis shows (if `annotate`), then any CPF
# threshold or regression formula (if `formula.label`), one per line. NULL if
# there is nothing to show.
polar_caption <- function(
  statistic,
  pollutant,
  x,
  percentile,
  Pval,
  formula.label,
  annotate
) {
  detail <- if (!formula.label) {
    NULL
  } else if (statistic == "cpf" && length(Pval) == 2L) {
    paste0(
      "CPF (",
      format(Pval[1], digits = 2),
      " to ",
      format(Pval[2], digits = 2),
      ")"
    )
  } else if (statistic == "cpf") {
    paste0(
      "CPF at the ",
      ordinal(percentile),
      " percentile (=",
      format(Pval, digits = 2),
      ")"
    )
  } else if (grepl("slope|intercept", statistic)) {
    paste0("Formula: ", pollutant[1], " = m.", pollutant[2], " + c")
  }

  lines <- c(if (annotate) paste0("Radial axis shows ", x), detail)
  if (length(lines) == 0L) NULL else paste(lines, collapse = "\n")
}


# Surface fitting ---------------------------------------------------------

# Grids used to fit the polarPlot() surface:
# - `bins`: the x/wd bin centres where `statistic` is calculated (x varying
#   fastest), with their Cartesian coordinates `u` and `v`
# - `predict`: the coarse u/v grid the GAM surface is predicted on, which is
#   then interpolated to a finer grid
# - `wd.int` and `x_breaks`: how observations are assigned to bins
polar_grid <- function(x_range, wd.int, ws_bins, upper) {
  bins <-
    tidyr::expand_grid(
      wd = seq(wd.int, 360, by = wd.int),
      x = seq(x_range[1], x_range[2], length.out = ws_bins)
    ) |>
    dplyr::transmute(
      x = .data$x,
      wd = .data$wd,
      u = .data$x * sin(pi * .data$wd / 180),
      v = .data$x * cos(pi * .data$wd / 180)
    )

  list(
    bins = bins,
    predict = expand.grid(
      u = seq(-upper, upper, length.out = 51),
      v = seq(-upper, upper, length.out = 51)
    ),
    wd.int = wd.int,
    x_breaks = seq(x_range[1], x_range[2], length.out = ws_bins + 1)
  )
}

# Concentration threshold(s) for CPF from `percentile` (see its docs): one
# value, or an interval c(lower, upper). With three values, the third is a
# trim: only values >= trim x the mean are used, or if negative, the first two
# values are absolute concentrations rather than percentiles.
polar_cpf_threshold <- function(values, percentile) {
  if (length(percentile) == 3L) {
    if (percentile[3] < 0) {
      return(percentile[1:2])
    }
    values <- values[which(values >= mean(values, na.rm = TRUE) * percentile[3])]
  }

  probs <- percentile[seq_len(min(2L, length(percentile)))] / 100
  stats::quantile(values, probs = probs, na.rm = TRUE)
}

# Calculate `statistic` at each bin of `grid$bins` for one panel of data.
# Returns `grid$bins` with `n`, the number of observations in each bin (NA if
# none), and `z`, the statistic (NA for bins with fewer than `min.bin`
# observations). Simple statistics are calculated within each bin; NWR and
# pair-wise statistics use Gaussian kernel weighting of all the data.
polar_bin <- function(
  mydata,
  grid,
  wd_col,
  x_col,
  pollutant,
  statistic,
  min.bin,
  Pval,
  percentile,
  tau,
  ws_spread,
  wd_spread,
  x_error,
  y_error
) {
  simple_stat <- !statistic %in% c(polar_pair_stats, "nwr")

  stat_fn <- if (simple_stat) {
    switch(
      statistic,
      frequency = \(x) length(stats::na.omit(x)),
      mean = \(x) mean(x, na.rm = TRUE),
      median = \(x) stats::median(x, na.rm = TRUE),
      max = \(x) max(x, na.rm = TRUE),
      stdev = \(x) stats::sd(x, na.rm = TRUE),
      # proportion above a threshold, or within an interval
      cpf = if (length(Pval) == 1L) {
        \(x) length(which(x > Pval)) / length(x)
      } else {
        \(x) length(which(x > Pval[1] & x <= Pval[2])) / length(x)
      },
      weighted_mean = \(x) mean(x) * length(x) / nrow(mydata),
      percentile = \(x) {
        unname(stats::quantile(x, probs = percentile / 100, na.rm = TRUE))
      }
    )
  }

  # Count (and for simple statistics, summarise) the data in each bin. Every
  # bin is kept (NA if empty), in the same order as `grid$bins`
  binned <-
    dplyr::tibble(
      wd_bin = cut(
        grid$wd.int * ceiling(mydata[[wd_col]] / grid$wd.int - 0.5),
        breaks = seq(0, 360, grid$wd.int),
        include.lowest = TRUE
      ),
      x_bin = cut(
        mydata[[x_col]],
        breaks = grid$x_breaks,
        include.lowest = TRUE
      ),
      value = mydata[[pollutant[1]]]
    ) |>
    dplyr::summarise(
      n = dplyr::n(),
      value = if (simple_stat) stat_fn(.data$value) else NA_real_,
      .by = c("wd_bin", "x_bin")
    ) |>
    tidyr::complete(.data$wd_bin, .data$x_bin) |>
    dplyr::arrange(.data$wd_bin, .data$x_bin)

  z <- if (simple_stat) {
    binned$value
  } else if (statistic == "nwr") {
    # Non-parametric Wind Regression: for each bin centre g and observation d,
    # compute the Gaussian kernel weight K[g, d] via outer(), then take the
    # weighted mean as a matrix-vector product. Bin centres are done in chunks
    # so that K (chunk x n_data) stays a manageable size with lots of data.
    chunks <- split(
      seq_len(nrow(grid$bins)),
      ceiling(seq_len(nrow(grid$bins)) / 100)
    )
    purrr::map(chunks, \(i) {
      ws_diff <- outer(grid$bins$x[i], mydata[[x_col]], `-`)
      wd_diff <- angle_diff(outer(grid$bins$wd[i], mydata[[wd_col]], `-`))
      K <- gauss_dens(ws_diff, wd_diff, 0, 0, ws_spread, wd_spread)
      drop(K %*% mydata[[pollutant]]) / rowSums(K)
    }) |>
      purrr::list_c()
  } else {
    # kernel-weighted pair-wise statistics (correlation, regression, etc.)
    stat <- purrr::map2_dbl(
      grid$bins$x,
      grid$bins$wd,
      \(ws1, wd1) {
        calculate_weighted_statistics(
          ws1 = ws1,
          wd1 = wd1,
          mydata = mydata,
          statistic = statistic,
          x = x_col,
          y = wd_col,
          pol_1 = pollutant[1],
          pol_2 = pollutant[2],
          ws_spread = ws_spread,
          wd_spread = wd_spread,
          tau = tau,
          x_error = x_error,
          y_error = y_error
        )
      }
    )
    replace(stat, stat == Inf, NA)
  }

  dplyr::mutate(
    grid$bins,
    n = binned$n,
    z = replace(z, which(binned$n < min.bin), NA)
  )
}

# Fit a GAM surface to the binned values from polar_bin() and predict it on a
# fine u/v grid of `n_out` x `n_out` points. With `uncertainty = TRUE`, the
# prediction and its lower and upper 95% confidence intervals are stacked, with
# an `uncertainty` column. Returns NULL if the surface can't be fitted.
polar_fit <- function(
  bins,
  grid,
  weights,
  min.bin,
  force.positive,
  uncertainty,
  exclude.missing,
  k,
  n_out
) {
  u <- bins$u
  v <- bins$v
  z <- bins$z

  # down-weight bins with 1, 2 or 3 observations by `weights`
  W <- rep(1, nrow(bins))
  few <- which(bins$n <= 3)
  W[few] <- weights[bins$n[few]]

  # counts of the bins still used after min.bin
  kept_n <- replace(bins$n, which(bins$n < min.bin), NA)

  # GAM power transform: sqrt for positive-only data, identity otherwise
  power <- if (force.positive) 0.5 else 1

  if (!uncertainty) {
    Mgam <- try(mgcv::gam(z^power ~ s(u, v, k = k), weights = W), silent = TRUE)
    if (inherits(Mgam, "try-error")) {
      return(NULL)
    }

    pred <- as.vector(mgcv::predict.gam(Mgam, grid$predict))^(1 / power)
    results <- interp_grid(grid$predict, z = pred, n = n_out)
  } else {
    # standard errors from a fit weighted by the bin counts
    Mgam <- try(
      mgcv::gam(z^power ~ s(u, v, k = k), weights = kept_n),
      silent = TRUE
    )
    if (inherits(Mgam, "try-error")) {
      return(NULL)
    }
    pred_se <- mgcv::predict.gam(Mgam, grid$predict, se.fit = TRUE)
    uncer <- 2 * as.vector(pred_se[[2]]) # approx 95% CI half-width

    # unweighted central prediction
    Mgam <- mgcv::gam(z^power ~ s(u, v, k = k))
    pred <- as.vector(mgcv::predict.gam(Mgam, grid$predict))

    results <- dplyr::bind_rows(
      interp_grid(grid$predict, z = pred^(1 / power), n = n_out) |>
        dplyr::mutate(uncertainty = "prediction"),
      interp_grid(grid$predict, z = (pred - uncer)^(1 / power), n = n_out) |>
        dplyr::mutate(uncertainty = "lower uncertainty"),
      interp_grid(grid$predict, z = (pred + uncer)^(1 / power), n = n_out) |>
        dplyr::mutate(uncertainty = "upper uncertainty")
    )
  }

  # TRUE for each point in `results` that is too far from any bin with data,
  # given bin counts `len` (NA for bins without data)
  too_far <- function(len) {
    has_data <- !is.na(len)
    mgcv::exclude.too.far(
      results$u,
      results$v,
      u[has_data],
      v[has_data],
      dist = 0.05
    )
  }

  # When min.bin removes bins, flag the points that are near *any* data, so
  # the removed areas can be shown in `col.na`
  if (min.bin > 1) {
    results$near_data <- if (exclude.missing) !too_far(bins$n) else TRUE
  }

  # Remove predictions that are too far from the (remaining) data
  if (exclude.missing) {
    results$z[too_far(kept_n)] <- NA
  }

  results
}

# The unsmoothed binned values from polar_bin(), used when a surface can't be
# fitted
polar_unfitted <- function(bins, min.bin) {
  results <- data.frame(u = bins$u, v = bins$v, z = bins$z)
  if (min.bin > 1) {
    results$near_data <- !is.na(bins$n)
  }
  results
}

# " for panel X" for messages, or "" when there is no conditioning
panel_text <- function(panel) {
  if (is.null(panel)) "" else paste0(" for panel \"", panel, "\"")
}

# Bullet points explaining why a surface couldn't be fitted
polar_fit_hints <- function(
  binned,
  x_col,
  n_obs,
  k,
  min.bin,
  statistic
) {
  n_bins <- sum(!is.na(binned))
  fmt <- function(x) cli::format_inline(x, .envir = parent.frame())

  if (statistic %in% polar_pair_stats) {
    return(c(
      "i" = fmt(
        "{n_bins} grid point{?s} had enough nearby data (100 weighted \\
        observations are needed at each point)."
      ),
      "i" = fmt(
        "Try using more data, or increasing {.arg ws_spread} or \\
        {.arg wd_spread} to use more data at each point."
      )
    ))
  }

  c(
    "i" = fmt(
      "Only {n_bins} {.field {x_col}}/wind direction \\
      {cli::qty(n_bins)}bin{?s} {?has/have} data ({n_obs} observation{?s})."
    ),
    "i" = if (min.bin > 1) {
      fmt("{.arg min.bin} = {min.bin} removes bins with fewer observations.")
    },
    "i" = fmt(
      "Try reducing {.arg k} (currently {k}), using more data, or \\
      {.code statistic = \"nwr\"}."
    )
  )
}

# Bilinear interpolation from a coarse GAM prediction grid to a fine output grid
interp_grid <- function(input.data, x = "u", y = "v", z, n = 201) {
  # current number of points
  int <- length(unique(input.data[[x]]))

  obj <- list(
    x = seq(min(input.data[[x]]), max(input.data[[x]]), length.out = int),
    y = seq(min(input.data[[y]]), max(input.data[[y]]), length.out = int),
    z = matrix(z, nrow = int)
  )

  loc <- expand.grid(
    x = seq(min(input.data[[x]]), max(input.data[[x]]), length.out = n),
    y = seq(min(input.data[[y]]), max(input.data[[y]]), length.out = n)
  )

  res.interp <- interp_surface(obj, loc)

  out <- expand.grid(
    u = seq(min(input.data[[x]]), max(input.data[[x]]), length.out = n),
    v = seq(min(input.data[[y]]), max(input.data[[y]]), length.out = n)
  )

  data.frame(out, z = res.interp)
}

# Bi-linear interpolation on a regular grid.
# Allows surface predictions at a low resolution to be interpolated rather than
# using a high-k GAM directly.
interp_surface <- function(obj, loc) {
  # obj is a surface or image object like the list for contour, persp or image.
  # loc a matrix of 2-d locations -- new points to evaluate the surface.
  x <- obj$x
  y <- obj$y
  z <- obj$z
  nx <- length(x)
  ny <- length(y)
  # this clever idea for finding the intermediate coordinates at the new points
  # is from J-O Irisson
  lx <- stats::approx(x, 1:nx, loc[, 1])$y
  ly <- stats::approx(y, 1:ny, loc[, 2])$y
  lx1 <- floor(lx)
  ly1 <- floor(ly)
  # x and y distances between each new point and the closest grid point in the lower left hand corner.
  ex <- lx - lx1
  ey <- ly - ly1
  # fix up weights to handle the case when loc are equal to
  # last grid point.  These have been set to NA above.
  ex[lx1 == nx] <- 1
  ey[ly1 == ny] <- 1
  lx1[lx1 == nx] <- nx - 1
  ly1[ly1 == ny] <- ny - 1
  # bilinear interpolation finds simple weights based on the
  # the four corners of the grid box containing the new points.
  return(
    z[cbind(lx1, ly1)] *
      (1 - ex) *
      (1 - ey) +
      z[cbind(lx1 + 1, ly1)] * ex * (1 - ey) +
      z[cbind(lx1, ly1 + 1)] * (1 - ex) * ey +
      z[cbind(lx1 + 1, ly1 + 1)] * ex * ey
  )
}


# Kernel-weighted pair-wise statistics ------------------------------------

# Difference between two wind directions, `a - b`, wrapped to [-180, 180) so
# that, e.g., 355 and 5 degrees are 10 degrees apart either way round
angle_diff <- function(d) {
  (d + 180) %% 360 - 180
}

# Gaussian bivariate density function
gauss_dens <- function(x, y, mx, my, sx, sy) {
  (1 / (2 * pi * sx * sy)) *
    exp((-1 / 2) * ((x - mx)^2 / sx^2 + (y - my)^2 / sy^2))
}

# Kernel-weighted pair-wise statistic at one grid point (ws1, wd1). Computes
# Gaussian kernel weights centred on the point, drops low-weight rows, then
# calls the sub-function for `statistic`. Returns a single number (NA if there
# are too few data).
calculate_weighted_statistics <- function(
  ws1,
  wd1,
  mydata,
  statistic,
  x = "ws",
  y = "wd",
  pol_1,
  pol_2,
  ws_spread,
  wd_spread,
  tau,
  x_error,
  y_error
) {
  weight <- NULL

  # Gaussian kernel weights centred on this ws/wd point
  ws_cent <- mydata[[x]] - ws1
  wd_cent <- angle_diff(mydata[[y]] - wd1)

  weight <- gauss_dens(ws_cent, wd_cent, 0, 0, ws_spread, wd_spread)
  weight <- weight / max(weight)

  mydata$weight <- weight

  # Select columns and filter low-weight rows
  vars <- c(pol_1, pol_2, "weight")
  if (!all(is.na(c(x_error, y_error)))) {
    vars <- c(vars, x_error, y_error)
  }
  thedata <- mydata[vars]
  thedata <- thedata[which(thedata$weight > 0.001), ]

  # Insufficient data - return NA
  if (nrow(thedata) < 100) {
    return(NA)
  }

  # Dispatch to the appropriate statistical sub-function
  if (statistic %in% c("r", "Pearson", "Spearman")) {
    stat_weighted <- calc_corr_stat(thedata, pol_1, pol_2, statistic)
  } else if (statistic %in% c("slope", "intercept")) {
    stat_weighted <- calc_lm_stat(thedata, pol_1, pol_2, statistic)
  } else if (statistic == "york_slope") {
    stat_weighted <- calc_york_stat(thedata, pol_1, pol_2, x_error, y_error)
  } else if (grepl("robust", statistic, ignore.case = TRUE)) {
    stat_weighted <- calc_robust_stat(thedata, pol_1, pol_2, statistic)
  } else if (grepl("quantile", statistic, ignore.case = TRUE)) {
    stat_weighted <- calc_quantile_stat(thedata, pol_1, pol_2, statistic, tau)
  } else {
    stat_weighted <- NA
  }

  stat_weighted
}

# Weighted Pearson or Spearman correlation
calc_corr_stat <- function(thedata, pol_1, pol_2, statistic) {
  if (statistic == "r") {
    statistic <- "Pearson"
  }
  cont_corr(
    thedata[[pol_1]],
    thedata[[pol_2]],
    w = thedata$weight,
    method = statistic
  )
}

# Weighted OLS slope or intercept
calc_lm_stat <- function(thedata, pol_1, pol_2, statistic) {
  thedata <- data.frame(thedata)
  fit <- stats::lm(
    thedata[, pol_1] ~ thedata[, pol_2],
    weights = thedata[, "weight"]
  )
  if (statistic == "slope") fit$coefficients[2] else fit$coefficients[1]
}

# York regression slope (errors-in-variables)
calc_york_stat <- function(thedata, pol_1, pol_2, x_error, y_error) {
  thedata <- as.data.frame(thedata)
  result <- try(
    york_fit(
      thedata,
      X = names(thedata)[2],
      Y = names(thedata)[1],
      Xstd = x_error,
      Ystd = y_error,
      weight = thedata$weight
    ),
    TRUE
  )
  if (!inherits(result, "try-error")) result$Slope else NA
}

# Weighted robust (M-estimator) regression slope or intercept
calc_robust_stat <- function(thedata, pol_1, pol_2, statistic) {
  thedata <- data.frame(thedata)
  rlang::check_installed("MASS")
  fit <- suppressWarnings(
    try(
      MASS::rlm(
        thedata[, pol_1] ~ thedata[, pol_2],
        weights = thedata[, "weight"],
        method = "M"
      ),
      TRUE
    )
  )
  if (inherits(fit, "try-error")) {
    return(NA)
  }
  if (statistic == "robust_slope") fit$coefficients[2] else fit$coefficients[1]
}

# Weighted quantile regression slope or intercept
calc_quantile_stat <- function(thedata, pol_1, pol_2, statistic, tau) {
  rlang::check_installed("quantreg")
  thedata <- data.frame(thedata)
  fit <- suppressWarnings(
    try(
      quantreg::rq(
        thedata[[pol_1]] ~ thedata[[pol_2]],
        tau = tau,
        weights = thedata[["weight"]],
        method = "br"
      ),
      TRUE
    )
  )
  if (inherits(fit, "try-error")) {
    return(NA)
  }
  if (statistic == "quantile_slope") {
    fit$coefficients[2]
  } else {
    fit$coefficients[1]
  }
}


# Weighted correlation and regression -------------------------------------

# Weighted Pearson and Spearman correlations, based on wCorr package
cont_corr <- function(x, y, w, method = c("Pearson", "Spearman")) {
  if (!is.numeric(x)) {
    x <- as.numeric(x)
  }
  if (!is.numeric(y)) {
    y <- as.numeric(y)
  }
  if (!is.numeric(w)) {
    w <- as.numeric(w)
  }
  pm <- pmatch(tolower(method[[1]]), tolower(c("Pearson", "Spearman")))
  if (pm == 2) {
    x <- wrank(x, w)
    y <- wrank(y, w)
  }
  xb <- sum(w * x) / sum(w)
  yb <- sum(w * y) / sum(w)
  numerator <- sum(w * (x - xb) * (y - yb))
  denom <- sqrt(sum(w * (x - xb)^2) * sum(w * (y - yb)^2))
  numerator / denom
}

wrank <- function(x, w = rep(1, length(x))) {
  # sort by x so we can just traverse once
  ord <- order(x)
  rord <- (seq_along(x))[order(ord)] # reverse order
  xp <- x[ord] # x, permuted
  wp <- w[ord] # weights, permuted
  rnk <- rep(NA, length(x)) # blank ranks vector
  # setup first itteration
  t1 <- 0 # total weight of lower ranked elements
  i <- 1 # index
  t2 <- 0 # total weight of tied elements (including self)
  n <- 0 # number of tied elements
  while (i < length(x)) {
    t2 <- t2 + wp[i] # tied weight increases by this unit
    n <- n + 1 # one additional tied unit
    if (xp[i + 1] != xp[i]) {
      # the next one is not a tie
      # find the rank of all tied elements
      rnki <- t1 + (n + 1) / (2 * n) * t2
      # push that rank to all tied units
      for (ii in 1:n) {
        rnk[i - ii + 1] <- rnki
      }
      # reset for next itteration
      t1 <- t1 + t2 # new total weight for lower values
      t2 <- 0 # new tied weight starts at 0
      n <- 0 # no tied units
    }
    i <- i + 1
  }
  # final row
  n <- n + 1 # add final tie
  t2 <- t2 + wp[i] # add final weight to tied weight
  rnki <- t1 + (n + 1) / (2 * n) * t2 # final rank
  # push that rank to all final tied units
  for (ii in 1:n) {
    rnk[i - ii + 1] <- rnki
  }
  # order by incoming index, so put in the original order
  rnk[rord]
}

york_fit <- function(
  input_data,
  X = "X",
  Y = "Y",
  Xstd = "Xstd",
  Ystd = "Ystd",
  weight = NA,
  Ri = 0,
  eps = 1e-7
) {
  # weight can be supplied to apply to errors

  tol <- 1e-7 # need to refine

  # b0 initial guess at slope for OLR
  form <- stats::formula(paste(Y, "~", X))
  mod <- stats::lm(form, data = input_data)
  b0 <- mod$coefficients[2]

  X <- input_data[[X]]
  Y <- input_data[[Y]]

  Xstd <- input_data[[Xstd]]
  Ystd <- input_data[[Ystd]]

  # don't try regression if < 3 points
  if (sum(!is.na(X)) < 3 || sum(!is.na(Y)) < 3) {
    return()
  }

  # used in polar plots - Gaussian kernel weighting
  if (!all(is.na(weight))) {
    Xstd <- Xstd / weight
    Ystd <- Ystd / weight
  }

  Xw <- 1 / (Xstd^2) # X weights
  Yw <- 1 / (Ystd^2) # Y weights

  # ITERATIVE CALCULATION OF SLOPE AND INTERCEPT #

  b <- b0
  b.diff <- tol + 1

  n <- 0 # counter for debugging

  while (b.diff > tol && n < 100) {
    n <- n + 1 # counter to keep a check on convergence

    b.old <- b
    alpha.i <- sqrt(Xw * Yw)
    Wi <- (Xw * Yw) / ((b^2) * Yw + Xw - 2 * b * Ri * alpha.i)
    WiX <- Wi * X
    WiY <- Wi * Y
    sumWiX <- sum(WiX, na.rm = TRUE)
    sumWiY <- sum(WiY, na.rm = TRUE)
    sumWi <- sum(Wi, na.rm = TRUE)
    Xbar <- sumWiX / sumWi
    Ybar <- sumWiY / sumWi
    Ui <- X - Xbar
    Vi <- Y - Ybar

    Bi <- Wi * ((Ui / Yw) + (b * Vi / Xw) - (b * Ui + Vi) * Ri / alpha.i)
    wTOPint <- Bi * Wi * Vi
    wBOTint <- Bi * Wi * Ui
    sumTOP <- sum(wTOPint, na.rm = TRUE)
    sumBOT <- sum(wBOTint, na.rm = TRUE)
    b <- sumTOP / sumBOT

    # zero or problematic data
    if (anyNA(b, b.old)) {
      return(dplyr::tibble(
        Intercept = NA,
        Slope = NA,
        Int_error = NA,
        Slope_error = NA,
        OLS_slope = NA
      ))
    }

    b.diff <- abs(b - b.old)
  }

  a <- Ybar - b * Xbar
  wYorkFitCoefs <- c(a, b)

  # ERROR CALCULATION #

  Xadj <- Xbar + Bi
  WiXadj <- Wi * Xadj
  sumWiXadj <- sum(WiXadj, na.rm = TRUE)
  Xadjbar <- sumWiXadj / sumWi
  Uadj <- Xadj - Xadjbar
  wErrorTerm <- Wi * Uadj * Uadj
  errorSum <- sum(wErrorTerm, na.rm = TRUE)
  b.err <- sqrt(1 / errorSum)
  a.err <- sqrt((1 / sumWi) + (Xadjbar^2) * (b.err^2))
  wYorkFitErrors <- c(a.err, b.err)

  # GOODNESS OF FIT CALCULATION #
  lgth <- length(X)
  wSint <- Wi * (Y - b * X - a)^2
  sumSint <- sum(wSint, na.rm = TRUE)
  wYorkGOF <- c(sumSint / (lgth - 2), sqrt(2 / (lgth - 2))) # GOF (should equal 1 if assumptions are valid), #standard error in GOF

  ans <- dplyr::tibble(
    Intercept = a,
    Slope = b,
    Int_error = a.err,
    Slope_error = b.err,
    OLS_slope = b0
  )

  return(ans)
}
