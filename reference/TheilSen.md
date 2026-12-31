# Tests for trends using Theil-Sen estimates

Theil-Sen slope estimates and tests for trend. The `TheilSen` function
is flexible in the sense that it can be applied to data in many ways
e.g. by day of the week, hour of day and wind direction. This
flexibility makes it much easier to draw inferences from data e.g. why
is there a strong downward trend in concentration from one wind sector
and not another, or why trends on one day of the week or a certain time
of day are unexpected.

## Usage

``` r
TheilSen(
  mydata,
  pollutant = "nox",
  deseason = FALSE,
  type = NULL,
  avg.time = "month",
  statistic = "mean",
  percentile = NULL,
  data.thresh = 0,
  alpha = 0.05,
  dec.place = 2,
  lab.frac = 0.99,
  lab.cex = 0.8,
  ref.x = NULL,
  ref.y = NULL,
  data.col = "cornflowerblue",
  trend = list(lty = c(1, 5), lwd = c(2, 1), col = c("red", "red")),
  text.col = "darkgreen",
  slope.text = NULL,
  cols = NULL,
  theme = "default",
  auto.text = TRUE,
  autocor = FALSE,
  slope.percent = FALSE,
  date.breaks = 7,
  date.format = NULL,
  plot = TRUE,
  progress = TRUE,
  ...
)
```

## Arguments

- mydata:

  A data frame containing the field `date` and at least one other
  parameter for which a trend test is required; typically (but not
  necessarily) a pollutant.

- pollutant:

  The parameter for which a trend test is required. Mandatory.

- deseason:

  Should the data be deseasonalised first? If `TRUE` the function `stl`
  is used (seasonal trend decomposition using loess). This requires
  monthly data (`avg.time = "month"`) and more than 2 years of it;
  otherwise, a warning is given and the data are not deseasonalised.
  Note that if `TRUE` missing data are first imputed using a linear
  regression by month because `stl` cannot handle missing data. In this
  case the plot shows where the missing data have been imputed as a grey
  filled circle.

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

- avg.time:

  Can be `"month"` (the default), `"season"` or `"year"`. Determines the
  time over which data should be averaged. Note that for `"year"`, six
  or more years are required. For `"season"` the data are split up into
  spring: March, April, May etc. Note that December is considered as
  belonging to winter of the following year.

- statistic:

  Statistic used for calculating the averaged (by default, monthly)
  values. Default is `"mean"`; any statistic accepted by
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  can be used (e.g., `"median"`, `"max"` or `"percentile"`).

- percentile:

  Single percentile value to use with `statistic = "percentile"`.
  Supplying `percentile` sets `statistic = "percentile"` automatically.

- data.thresh:

  The data capture threshold to use (%) when aggregating the data using
  `avg.time`. A value of zero means that all available data will be used
  in a particular period regardless if of the number of values
  available. Conversely, a value of 100 will mean that all data will
  need to be present for the average to be calculated, else it is
  recorded as `NA`.

- alpha:

  For the confidence interval calculations of the slope. The default is
  0.05. To show 99% confidence intervals for the value of the trend,
  choose alpha = 0.01 etc.

- dec.place:

  The number of decimal places to display the trend estimate at. The
  default is 2.

- lab.frac:

  Fraction along the y-axis that the trend information should be printed
  at, default 0.99.

- lab.cex:

  Size of text for trend information.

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

- data.col:

  Colour name for the data

- trend:

  list containing information on the line width, line type and line
  colour for the main trend line and confidence intervals respectively.

- text.col:

  Colour name for the slope/uncertainty numeric estimates

- slope.text:

  The text shown for the slope (default is "units/year").

- cols:

  Predefined colour scheme, currently only enabled for `"greyscale"`.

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

- auto.text:

  Either `TRUE` (default) or `FALSE`. If `TRUE` titles and axis labels
  will automatically try and format pollutant names and units properly,
  e.g., by subscripting the "2" in "NO2". Passed to
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md).

- autocor:

  Should autocorrelation be considered in the trend uncertainty
  estimates? The default is `FALSE`. Generally, accounting for
  autocorrelation increases the uncertainty of the trend estimate —
  sometimes by a large amount.

- slope.percent:

  Should the slope and the slope uncertainties be expressed as a
  percentage change per year? The default is `FALSE` and the slope is
  expressed as an average units/year change e.g. ppb. Percentage changes
  can often be confusing and should be clearly defined. Here the
  percentage change is expressed as 100 \* (C.end/C.start - 1) /
  (end.year - start.year). Where C.start is the concentration at the
  start date and C.end is the concentration at the end date.

  For `avg.time = "year"` (end.year - start.year) will be the total
  number of years - 1. For example, given a concentration in year 1 of
  100 units and a percentage reduction of 5%/yr, after 5 years there
  will be 75 units but the actual time span will be 6 years i.e. year 1
  is used as a reference year. Things are slightly different for monthly
  values e.g. `avg.time = "month"`, which will use the total number of
  months as a basis of the time span and is therefore able to deal with
  partial years. There can be slight differences in the %/yr trend
  estimate therefore, depending on whether monthly or annual values are
  considered.

- date.breaks:

  Either a number of major x-axis intervals to use, or a character
  string giving the distance between breaks like `"2 weeks"`, or
  `"10 years"`. Valid specifications are `"sec"`, `"min"`, `"hour"`,
  `"day"`, `"week"`, `"month"` or `"year"`, optionally followed by
  `"s"`. If `date.breaks` is given a character string, it is recommended
  to also set `date.format` as this will automatically default to
  `"%Y-%m-%d"`.

- date.format:

  This option controls the date format on the x-axis. A sensible format
  is chosen by default, but the user can set `date.format` to override
  this. For format types see
  [`strptime()`](https://rdrr.io/r/base/strptime.html). For example, to
  format the date like "Jan-2012" set `date.format = "%b-%Y"`.

- plot:

  When `openair` plots are created they are automatically printed to the
  active graphics device. `plot = FALSE` deactivates this behaviour.
  This may be useful when the plot *data* is of more interest, or the
  plot is required to appear later (e.g., later in a Quarto document, or
  to be saved to a file).

- progress:

  Show progress bars while the data are averaged and the trends are
  bootstrapped? Defaults to `TRUE`. Replaces the deprecated `silent`
  argument (`silent = TRUE` is equivalent to `progress = FALSE`).

- ...:

  Additional options are passed on to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  for `type` handling. Some additional arguments are also available,
  varying somewhat in different plotting functions:

  - `title`, `subtitle`, `caption`, `tag`, `xlab` and `ylab` control the
    plot title, subtitle, caption, tag, x-axis label and y-axis label,
    passed to
    [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html)
    via
    [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
    if `auto.text = TRUE`. Any of these can be set to `NULL` to remove a
    default label (e.g., `caption = NULL`). Labels, including legend
    titles, can also be overridden by adding
    [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html)
    to the returned plot.

  - `xlim`, `ylim` and `limits` control the limits of the x-axis, y-axis
    and colorbar scales.

  - `ncol` and `nrow` set the number of columns and rows in a faceted
    plot.

  - `scales` can be `"fixed"`, `"free_x"`, `"free_y"` or `"free"` to
    control whether axes are shared across facets when using `type`.
    Also supported are the legacy `x.relation` and `y.relation`, which
    can be either `"same"` or `"free"` and get remapped to `scales`
    automatically.

  - Similarly, `space`, `axes`, `axis.labels`, `switch` and
    `strip.position` can be used to customise the appearance of faceted
    plots. See
    [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
    and
    [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html)
    for the arguments these take.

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

  - `lineend`, `linejoin` and `linemitre` tweak the appearance of line
    plots; see
    [`ggplot2::geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
    for more information.

  - In polar coordinate plots, `annotate = FALSE` will remove the
    N/E/S/W labels and any other annotations.

## Value

an
[openair](https://openair-project.github.io/openair/reference/openair-package.md)
object. The `data` component of the `TheilSen` output includes two
subsets: `main.data`, the monthly data `res2` the trend statistics. For
`output <- TheilSen(mydata, "nox")`, these can be extracted as
`object$data$main.data` and `object$data$res2`, respectively. Note: In
the case of the intercept, it is assumed the y-axis crosses the x-axis
on 1/1/1970.

## Details

For data that are strongly seasonal, perhaps from a background site, or
a pollutant such as ozone, it will be important to deseasonalise the
data (using the option `deseason = TRUE`.Similarly, for data that
increase, then decrease, or show sharp changes it may be better to use
[`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md).

A minimum of 6 points are required for trend estimates to be made.

Note! that since version 0.5-11 openair uses Theil-Sen to derive the p
values also for the slope. This is to ensure there is consistency
between the calculated p value and other trend parameters i.e. slope
estimates and uncertainties. The p value and all uncertainties are
calculated through bootstrap simulations.

Note that the symbols shown next to each trend estimate relate to how
statistically significant the trend estimate is: p \$\<\$ 0.001 =
\*\*\*, p \$\<\$ 0.01 = \*\*, p \$\<\$ 0.05 = \* and p \$\<\$ 0.1 =
\$+\$.

Some of the code used in `TheilSen` is based on that from Rand Wilcox.
This mostly relates to the Theil-Sen slope estimates and uncertainties.
Further modifications have been made to take account of correlated data
based on Kunsch (1989). The basic function has been adapted to take
account of auto-correlated data using block bootstrap simulations if
`autocor = TRUE` (Kunsch, 1989). We follow the suggestion of Kunsch
(1989) of setting the block length to n(1/3) where n is the length of
the time series.

The slope estimate and confidence intervals in the slope are plotted and
numerical information presented.

## References

Helsel, D., Hirsch, R., 2002. Statistical methods in water resources. US
Geological Survey. Note that this is a very good resource for statistics
as applied to environmental data.

Hirsch, R. M., Slack, J. R., Smith, R. A., 1982. Techniques of trend
analysis for monthly water-quality data. Water Resources Research 18
(1), 107-121.

Kunsch, H. R., 1989. The jackknife and the bootstrap for general
stationary observations. Annals of Statistics 17 (3), 1217-1241.

Sen, P. K., 1968. Estimates of regression coefficient based on Kendall's
tau. Journal of the American Statistical Association 63(324).

Theil, H., 1950. A rank invariant method of linear and polynomial
regression analysis, i, ii, iii. Proceedings of the Koninklijke
Nederlandse Akademie Wetenschappen, Series A - Mathematical Sciences 53,
386-392, 521-525, 1397-1412.

See also several of the Air Quality Expert Group (AQEG) reports for the
use of similar tests applied to UK/European air quality data.

## See also

Other time series and trend functions:
[`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md),
[`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md),
[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md),
[`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md),
[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md),
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)

## Author

David Carslaw with some trend code from Rand Wilcox

## Examples

``` r
# trend plot for nox
TheilSen(mydata, pollutant = "nox")


# trend plot for ozone with p=0.01 i.e. uncertainty in slope shown at
# 99 % confidence interval

if (FALSE) { # \dontrun{
TheilSen(mydata, pollutant = "o3", ylab = "o3 (ppb)", alpha = 0.01)
} # }

# trend plot by each of 8 wind sectors
if (FALSE) { # \dontrun{
TheilSen(mydata, pollutant = "o3", type = "wd", ylab = "o3 (ppb)")
} # }

# and for a subset of data (from year 2000 onwards)
if (FALSE) { # \dontrun{
TheilSen(selectByDate(mydata, year = 2000:2005), pollutant = "o3", ylab = "o3 (ppb)")
} # }
```
