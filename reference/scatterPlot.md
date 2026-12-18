# Flexible scatter plots

Scatter plots with conditioning and three main approaches: conventional
scatterPlot, hexagonal binning and kernel density estimates. The former
also has options for fitting smooth fits and linear models with
uncertainties shown.

## Usage

``` r
scatterPlot(
  mydata,
  x = "nox",
  y = "no2",
  z = NA,
  method = "scatter",
  group = NULL,
  avg.time = "default",
  data.thresh = 0,
  statistic = "mean",
  percentile = NA,
  type = NULL,
  smooth = FALSE,
  spline = FALSE,
  linear = FALSE,
  ci = TRUE,
  mod.line = FALSE,
  cols = "hue",
  theme = "default",
  plot.type = "p",
  key.title = group,
  key.columns = NULL,
  key.rows = NULL,
  key.position = "right",
  log.x = FALSE,
  log.y = FALSE,
  x.inc = NULL,
  y.inc = NULL,
  limits = NULL,
  breaks = NULL,
  trans = FALSE,
  windflow = NULL,
  ref.x = NULL,
  ref.y = NULL,
  k = NA,
  dist = 0.02,
  auto.text = TRUE,
  plot = TRUE,
  key = NULL,
  ...
)
```

## Arguments

- mydata:

  A data frame containing at least two numeric variables to plot.

- x:

  Name of the x-variable to plot. Note that x can be a date field or a
  factor. For example, `x` can be one of the `openair` built in types
  such as `"year"` or `"season"`.

- y:

  Name of the numeric y-variable to plot.

- z:

  Name of the numeric z-variable to plot for `method = "scatter"` or
  `method = "level"`. Note that for `method = "scatter"` points will be
  coloured according to a continuous colour scale, whereas for
  `method = "level"` the surface is coloured. Use `breaks` to bin this
  colour scale (and those of `method = "hexbin"` and `"density"`) into
  categories, e.g., air quality bands. `breaks` aren't used when
  colouring by `group`.

- method:

  Methods include `"scatter"` (conventional scatter plot), `"hexbin"`
  (hexagonal binning using the `hexbin` package). `"level"` for a binned
  or smooth surface plot and `"density"` (2D kernel density estimates).

- group:

  The grouping variable to use, if any. Setting this to a variable in
  the data frame has the effect of plotting several series in the same
  panel using different symbols/colours etc. If set to a variable that
  is a character or factor, those categories or factor levels will be
  used directly. If set to a numeric variable, it will split that
  variable in to quantiles. If `NULL` (the default), the data are not
  grouped.

- avg.time:

  This defines the time period to average to. Can be `"sec"`, `"min"`,
  `"hour"`, `"day"`, `"DSTday"`, `"week"`, `"month"`, `"quarter"` or
  `"year"`. For much increased flexibility a number can precede these
  options followed by a space. For example, an average of 2 months would
  be `avg.time = "2 month"`. In addition, `avg.time` can equal
  `"season"`, in which case 3-month seasonal values are calculated with
  spring defined as March, April, May and so on.

  **Period boundary behaviour:** how bin boundaries are determined
  depends on the type of period:

  - *Single-unit periods* (`"hour"`, `"day"`, `"week"`, etc.) are
    floored to the start of the enclosing unit in the data's timezone
    (e.g. `"day"` floors to midnight). `"DSTday"` is treated as `"day"`.

  - *Multi-unit fixed-length periods* (`"3 day"`, `"6 hour"`,
    `"2 week"`, etc.) use epoch-aligned arithmetic: bin boundaries are
    fixed multiples of the period length counted from 1970-01-01, so the
    same calendar dates always fall in the same bin regardless of where
    the data starts, and bins run continuously across month boundaries
    without resetting at the start of each month. For example, with
    `avg.time = "3 day"` a bin that begins on 29 January will end on 31
    January, and the next bin begins on 1 February — the month boundary
    does not start a new bin.

  - *Calendar periods* (`"month"`, `"quarter"`, `"year"`) are floored to
    the start of the enclosing calendar unit, so they correctly respect
    variable month and year lengths.

  Note that `avg.time` can be *less* than the time interval of the
  original series, in which case the series is expanded to the new time
  interval. This is useful, for example, for calculating a 15-minute
  time series from an hourly one where an hourly value is repeated for
  each new 15-minute period. Note that when expanding data in this way
  it is necessary to ensure that the time interval of the original
  series is an exact multiple of `avg.time` e.g. hour to 10 minutes, day
  to hour. Also, the input time series must have consistent time gaps
  between successive intervals so that
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  can work out how much 'padding' to apply. To pad-out data in this way
  choose `fill = TRUE`.

- data.thresh:

  The data capture threshold to use (%). A value of zero means that all
  available data will be used in a particular period regardless if of
  the number of values available. Conversely, a value of 100 will mean
  that all data will need to be present for the average to be
  calculated, else it is recorded as `NA`. See also `interval`,
  `start.date` and `end.date` to see whether it is advisable to set
  these other options.

- statistic:

  The statistic to apply when aggregating the data; default is the mean.
  Can be one of `"mean"`, `"max"`, `"min"`, `"median"`, `"frequency"`,
  `"sum"`, `"sd"`, `"percentile"`. Note that `"sd"` is the standard
  deviation, `"frequency"` is the number (frequency) of valid records in
  the period and `"data.cap"` is the proportion (0-1) of valid records
  in the period. `"percentile"` is the percentile level (%) between
  0-100, which can be set using the `"percentile"` option — see below.
  Not used if `avg.time = "default"`.

  Wind direction (`wd`) is vector-averaged for `"mean"` and `"median"`,
  i.e., calculated from the averaged wind components. It is returned as
  `NA` for `"sd"`, `"percentile"` and `"sum"`, which have no meaningful
  equivalent for a circular variable. For other statistics `wd` is
  treated like any other variable.

- percentile:

  The percentile level used when `statistic = "percentile"`. The default
  is 95%.

- type:

  Character string(s) defining how data should be split/conditioned
  before plotting. `NULL` (the default) produces a single panel using
  the entire dataset. Any other options will split the plot into
  different panels - a roughly square grid of panels if one `type` is
  given, or a 2D matrix of panels if two `types` are given. `type` is
  always passed to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md),
  and can therefore be any of:

  - A built-in type defined in
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    (e.g., `"season"`, `"year"`, `"weekday"`, etc.). For example,
    `type = "season"` will split the plot into four panels, one for each
    season.

  - The name of a numeric column in `mydata`, which will be split into
    `n.levels` quantiles (defaulting to 4).

  - The name of a character or factor column in `mydata`, which will be
    used as-is. Commonly this could be a variable like `"site"` to
    ensure data from different monitoring sites are handled and
    presented separately. It could equally be any arbitrary column
    created by the user (e.g., whether a nearby possible pollutant
    source is active or not).

  Most `openair` plotting functions can take two `type` arguments. If
  two are given, the first is used for the columns and the second for
  the rows.

- smooth:

  A smooth line is fitted to the data if `TRUE`; optionally with 95
  percent confidence intervals shown. For `method = "level"` a smooth
  surface will be fitted to binned data.

- spline:

  A smooth spline is fitted to the data if `TRUE`. This is particularly
  useful when there are fewer data points or when a connection line
  between a sequence of points is required.

- linear:

  A linear model is fitted to the data if `TRUE`; optionally with 95
  percent confidence intervals shown. The equation of the line and R2
  value is also shown. The fitted coefficients are returned in the `fit`
  component of the output.

- ci:

  Should the confidence intervals for the smooth/linear fit be shown?

- mod.line:

  If `TRUE` three lines are added to the scatter plot to help inform
  model evaluation. The 1:1 line is solid and the 1:0.5 and 1:2 lines
  are dashed. Together these lines help show how close a group of points
  are to a 1:1 relationship and also show the points that are within a
  factor of two (FAC2).

- cols:

  Colours to use for plotting. Can be a pre-set palette (e.g.,
  `"turbo"`, `"viridis"`, `"tol"`, `"Dark2"`, etc.) or a user-defined
  vector of R colours (e.g., `c("yellow", "green", "blue", "black")` -
  see [`colours()`](https://rdrr.io/r/grDevices/colors.html) for a full
  list) or hex-codes (e.g., `c("#30123B", "#9CF649", "#7A0403")`).
  Alternatively, can be a list of arguments to control the colour
  palette more closely (e.g., `palette`, `direction`, `alpha`, etc.).
  See
  [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
  and
  [`colourOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md)
  for more details.

- theme:

  A string representing an overall plot theme, defaulting to
  `"default"`. This option makes sweeping changes to non-data plot
  features such as fonts, colours, line widths, and so on, and may also
  change default arguments like `cols` if not set by the user. Can also
  take a
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
  object, which will be used to modify the `"default"` theme. Pre-set
  options include:

  - `"default"`, a lattice-inspired theme resembling the traditional
    `openair` look, with structured panels and visible gridlines.

  - `"dark"`, a dark-background variant of the default theme, designed
    for presentations and low-light viewing, using high-contrast text
    and colour palettes optimised for visibility against dark panels.

  - `"modern"`, a minimalist, contemporary theme inspired by tools such
    as Plotly and Observable Plot, with reduced visual clutter,
    horizontal emphasis in gridlines, a clean legend style, and
    typography suited to dashboards and reports.

  - `"soft"`, a low-contrast, 'editorial' theme with warm background
    tones, subtle gridlines, and gently desaturated colours, designed
    for reports and publication-style figures, particularly where a
    calmer appearance improves readability.

  - `"print"`, a greyscale theme optimised for black-and-white
    reproduction, with stronger structural elements such as clearer
    gridlines and axis definitions to ensure good contrast and
    readability in printed or photocopied outputs. Diverging scales
    (e.g., in
    [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md))
    are the one exception, using red for positive values so the sign
    stays readable.

  Please note that if a global theme is set with
  [`ggplot2::theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html)
  to anything other than the default
  [`ggplot2::theme_grey()`](https://ggplot2.tidyverse.org/reference/ggtheme.html),
  the selected openair theme will not be fully applied; instead, only
  minimal adjustments (such as legend positioning) will be made.

- plot.type:

  Type of plot: `"p"` (points, default), `"l"` (lines) or `"b"` (both
  points and lines).

- key.title:

  Used to set the title of the legend. The legend title is passed to
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  if `auto.text = TRUE`.

- key.columns, key.rows:

  Number of columns or rows to be used in a categorical legend. With
  many categories a single column or row can make the key fit poorly in
  the plot. The user can thus choose to use several columns by setting
  `key.columns` to be less than the number of categories.

- key.position:

  Location where the legend is to be placed. Allowed arguments include
  `"top"`, `"right"`, `"bottom"`, `"left"` and `"none"`, the last of
  which removes the legend entirely.

- log.x, log.y:

  Should the x-axis/y-axis appear on a log scale? The default is
  `FALSE`. If `TRUE` a well-formatted log10 scale is used. This can be
  useful for checking linearity once logged.

- x.inc, y.inc:

  The x/y-interval to be used for binning data when `method = "level"`.

- limits:

  The limits of the colour scale, in the form `c(lower, upper)`. For
  example, `limits = c(0, 100)` will set the colour scale to be between
  `0` and `100`. Values greater than `100` will be coloured as if they
  were `100`, and those lower than `0` will be coloured as if they were
  `0`. `limits` can be wider than the range of the data, which can be
  useful for ensuring multiple plots share the same colour scale.

- breaks:

  `breaks` bins a continuous axis into discrete bins. It can either take
  a single number (e.g., `breaks = 5`) to split the scale into
  quantiles, a vector of numbers (e.g.,
  `breaks = c(0, 50, 100, 200, 500`) to define specific break-points, or
  a named list. See
  [`breakOpts()`](https://openair-project.github.io/openair/reference/breakOpts.md)
  for more details.

- trans:

  Should a transformation be applied to the colour scale? If the
  distribution of data is skewed, the default scale may be dominated by
  a few high values, so a log or square-root transform may mean the
  whole colour scale is better presented on the plot. Can be:

  - `FALSE`, which performs no transform.

  - `TRUE`, which uses an appropriate transform for the plot type
    (usually `"log10"`).

  - A `scales` 'transform' object (e.g.,
    [`scales::transform_log10()`](https://scales.r-lib.org/reference/transform_log.html)).

  - A character string corresponding to a `scales` transform function.
    Useful options include `"sqrt"`, `"log10"`, `"log2"`, `"log1p"`,
    `"pseudo_log"` and `"reverse"`.

- windflow:

  If `TRUE`, the vector-averaged wind speed and direction will be
  plotted using arrows. Alternatively, can be a list of arguments to
  control the appearance of the arrows (colour, linewidth, alpha value,
  etc.). See
  [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  for details.

- ref.x:

  Either a single value or values representing the x axis intercepts to
  draw lines, or a list such as that provided by
  [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  to customise the colour/width/type/etc. of each line. See
  [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  for more details.

- ref.y:

  Either a single value or values representing the y axis intercepts to
  draw lines, or a list such as that provided by
  [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  to customise the colour/width/type/etc. of each line. See
  [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  for more details.

- k:

  Smoothing parameter supplied to `gam` for fitting a smooth surface
  when `method = "level"`.

- dist:

  When plotting smooth surfaces (`method = "level"` and
  `smooth = TRUE`), `dist` controls how far from the original data the
  predictions should be made. See `exclude.too.far` from the `mgcv`
  package. Data are first transformed to a unit square. Values should be
  between 0 and 1.

- auto.text:

  Either `TRUE` (default) or `FALSE`. If `TRUE` titles and axis labels
  will automatically try and format pollutant names and units properly,
  e.g., by subscripting the "2" in "NO2". Passed to
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md).

- plot:

  When `openair` plots are created they are automatically printed to the
  active graphics device. `plot = FALSE` deactivates this behaviour.
  This may be useful when the plot *data* is of more interest, or the
  plot is required to appear later (e.g., later in a Quarto document, or
  to be saved to a file).

- key:

  **\[deprecated\]** Please use `key.position`. If `FALSE`, sets
  `key.position` to `"none"`.

- ...:

  Additional options are passed on to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  for `type` handling. Some additional arguments are also available,
  varying somewhat in different plotting functions:

  - `title`, `subtitle`, `caption`, `xlab` and `ylab` control the plot
    title, subtitle, caption, x-axis label and y-axis label. All of
    these are passed through to
    [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
    if `auto.text = TRUE`.

  - `xlim`, `ylim` and `limits` control the limits of the x-axis, y-axis
    and colorbar scales.

  - `ncol` and `nrow` set the number of columns and rows in a faceted
    plot.

  - `fontsize` overrides the overall font size of the plot by setting
    the `text` argument of
    [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html).
    It may also be applied proportionately to any `openair` annotations
    (e.g., N/E/S/W labels on polar coordinate plots).

  - Various graphical parameters are also supported: `linewidth`,
    `linetype`,` shape`, `size`, `border`, and `alpha`. Not all
    parameters apply to all plots. These can take a single value, or a
    vector of multiple values - e.g., `shape = c(1, 2)` - which will be
    recycled to the length of values needed.

  - For `method = "hexbin"`, `bins` controls the number of bins.

  - `date.breaks` and `date.format` control the breaks and format of
    date and date-time x-axes. See
    [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
    for details.

## Value

an
[openair](https://openair-project.github.io/openair/reference/openair-package.md)
object. When `linear = TRUE` and `method` is `"scatter"` or `"hexbin"`,
the object also contains `fit`, a data frame of linear model
coefficients with one row per panel (and `group`, if used). It has
columns for any `type` and `group` variables, followed by `intercept`,
`intercept.se`, `slope`, `slope.se`, `r.squared` and `n` (the number of
observations used in the fit). For
`output <- scatterPlot(mydata, linear = TRUE)` this can be extracted
using `output$fit`.

## Details

`scatterPlot()` is the basic function for plotting scatter plots in
flexible ways in `openair`. It is flexible enough to consider lots of
conditioning variables and takes care of fitting smooth or linear
relationships to the data.

There are four main ways of plotting the relationship between two
variables, which are set using the `method` option. The default
`"scatter"` will plot a conventional scatterPlot. In cases where there
are lots of data and over-plotting becomes a problem, then
`method = "hexbin"` or `method = "density"` can be useful. The former
requires the `hexbin` package to be installed.

There is also a `method = "level"` which will bin the `x` and `y` data
according to the intervals set for `x.inc` and `y.inc` and colour the
bins according to levels of a third variable, `z`. Sometimes however, a
far better understanding of the relationship between three variables
(`x`, `y` and `z`) is gained by fitting a smooth surface through the
data. See examples below.

A smooth fit is shown if `smooth = TRUE` which can help show the overall
form of the data e.g. whether the relationship appears to be linear or
not. Also, a linear fit can be shown using `linear = TRUE` as an option.

The user has fine control over the choice of colours and symbol type
used.

Another way of reducing the number of points used in the plots which can
sometimes be useful is to aggregate the data. For example, hourly data
can be aggregated to daily data. See
[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
for examples here.

## See also

[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
and
[`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
for details on selecting averaging times and other statistics in a
flexible way

## Author

David Carslaw

## Examples

``` r
# load openair data if not loaded already
dat2004 <- selectByDate(mydata, year = 2004)

# basic use, single pollutant

scatterPlot(dat2004, x = "nox", y = "no2")
#> Warning: Removed 20 rows containing missing values or values outside the scale range
#> (`geom_point()`).

if (FALSE) { # \dontrun{
# scatterPlot by year
scatterPlot(mydata, x = "nox", y = "no2", type = "year")
} # }

# scatterPlot by day of the week, removing key at bottom
scatterPlot(dat2004,
  x = "nox", y = "no2", type = "weekday", key =
    FALSE
)
#> Warning: The `key` argument of `scatterPlot()` is deprecated as of openair 3.0.0.
#> ℹ Please use the `key.position` argument instead.
#> ℹ Use `key.position = "none"` to remove the legend.
#> Warning: Removed 20 rows containing missing values or values outside the scale range
#> (`geom_point()`).


# example of the use of continuous where colour is used to show
# different levels of a third (numeric) variable
# plot daily averages and choose a filled plot symbol (shape = 16)
# select only 2004
if (FALSE) { # \dontrun{

scatterPlot(dat2004, x = "nox", y = "no2", z = "co", avg.time = "day", shape = 16)

# show linear fit, by year
scatterPlot(mydata,
  x = "nox", y = "no2", type = "year", smooth =
    FALSE, linear = TRUE
)

# do the same, but for daily means...
scatterPlot(mydata,
  x = "nox", y = "no2", type = "year", smooth =
    FALSE, linear = TRUE, avg.time = "day"
)

# log scales
scatterPlot(mydata,
  x = "nox", y = "no2", type = "year", smooth =
    FALSE, linear = TRUE, avg.time = "day", log.x = TRUE, log.y = TRUE
)

# also works with the x-axis in date format (alternative to timePlot)
scatterPlot(mydata,
  x = "date", y = "no2", avg.time = "month",
  key = FALSE
)

## multiple types and grouping variable and continuous colour scale
scatterPlot(mydata, x = "nox", y = "no2", z = "o3", type = c("season", "weekend"))

# use hexagonal binning
scatterPlot(mydata, x = "nox", y = "no2", method = "hexbin")

# scatterPlot by year
scatterPlot(mydata,
  x = "nox", y = "no2", type = "year", method =
    "hexbin"
)

## bin data and plot it - can see how for high NO2, O3 is also high
scatterPlot(mydata, x = "nox", y = "no2", z = "o3", method = "level", dist = 0.02)

## fit surface for clearer view of relationship
scatterPlot(mydata,
  x = "nox", y = "no2", z = "o3", method = "level",
  x.inc = 10, y.inc = 2, smooth = TRUE
)
} # }
```
