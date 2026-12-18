# Plot heat maps of atmospheric composition data

The `trendLevel()` function provides a way of rapidly showing a large
amount of data in a condensed form. In one plot, the variation in the
concentration of one pollutant can to shown as a function of between two
and four categorical properties. The default arguments plot hour of day
on the x-axis and month of year on the y-axis. However, `x`, `y` and
`type` and summarising statistics can all be modified to provide a range
of other similar plots, all being passed to
[`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
for discretisation. The average wind speed and direction in each bin can
also be plotted using the `windflow` argument.

## Usage

``` r
trendLevel(
  mydata,
  pollutant = "nox",
  x = "month",
  y = "hour",
  type = NULL,
  rotate.axis = c(90, 0),
  n.levels = c(10, 10, 4),
  windflow = NULL,
  limits = NULL,
  breaks = NULL,
  trans = FALSE,
  min.bin = 1,
  cols = "default",
  theme = "default",
  auto.text = TRUE,
  key.title = paste("use.stat.name", pollutant, sep = " "),
  key.columns = NULL,
  key.rows = NULL,
  key.position = "right",
  statistic = c("mean", "max", "min", "median", "frequency", "sum", "sd", "percentile"),
  percentile = 95,
  stat.args = NULL,
  stat.safe.mode = TRUE,
  drop.unused.types = TRUE,
  col.na = "white",
  plot = TRUE,
  key = NULL,
  ...
)
```

## Arguments

- mydata:

  The openair data frame to use to generate the `trendLevel()` plot.

- pollutant:

  The name of the data series in `mydata` to sample to produce the
  `trendLevel()` plot.

- x, y, type:

  The name of the data series to use as the `trendLevel()` x-axis,
  y-axis or conditioning variable, passed to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md).
  These are used before applying `statistic`. `trendLevel()` does not
  allow duplication in `x`, `y` and `type` options.

- rotate.axis:

  The rotation to be applied to `trendLevel` `x` and `y` axes. The
  default, `c(90, 0)`, rotates the x axis by 90 degrees but does not
  rotate the y axis. If only one value is supplied, this is applied to
  both axes; if more than two values are supplied, only the first two
  are used.

- n.levels:

  The number of levels to split `x`, `y` and `type` data into if
  numeric. The default, `c(10, 10, 4)`, cuts numeric `x` and `y` data
  into ten levels and numeric `type` data into four levels. This option
  is ignored for date conditioning and factors. If less than three
  values are supplied, three values are determined by recursion; if more
  than three values are supplied, only the first three are used.

- windflow:

  If `TRUE`, the vector-averaged wind speed and direction will be
  plotted using arrows. Alternatively, can be a list of arguments to
  control the appearance of the arrows (colour, linewidth, alpha value,
  etc.). See
  [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  for details.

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

- min.bin:

  The minimum number of records required in a bin to show a value. Bins
  with fewer than `min.bin` records are set to `NA`. The default is 1,
  i.e., all bins with no records are set to `NA`. Setting `min.bin` to a
  value greater than 1 can be useful to exclude bins with very few
  records that might produce unreliable statistic values.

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

- auto.text:

  Either `TRUE` (default) or `FALSE`. If `TRUE` titles and axis labels
  will automatically try and format pollutant names and units properly,
  e.g., by subscripting the "2" in "NO2". Passed to
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md).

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

- statistic:

  The statistic to apply when aggregating the data; default is the mean.
  Can be one of `"mean"`, `"max"`, `"min"`, `"median"`, `"frequency"`,
  `"sum"`, `"sd"`, `"percentile"`. Note that `"sd"` is the standard
  deviation and `"frequency"` is the number (frequency) of valid records
  in the period. `"percentile"` is the percentile level (%) between
  0-100, which can be set using the `"percentile"` option. Functions can
  also be sent directly via `statistic`; see 'Details' for more
  information.

- percentile:

  The percentile level used when `statistic = "percentile"`. The default
  is 95%.

- stat.args:

  Additional options to be used with `statistic` if this is a function.
  The extra options should be supplied as a list of named parameters;
  see 'Details' for more information.

- stat.safe.mode:

  An addition protection applied when using functions directly with
  `statistic` that most users can ignore. This option returns `NA`
  instead of running `statistic` on binned sub samples that are empty.
  Many common functions terminate with an error message when applied to
  an empty dataset. So, this option provides a mechanism to work with
  such functions. For a very few cases, e.g., for a function that
  counted missing entries, it might need to be set to `FALSE`; see
  'Details' for more information.

- drop.unused.types:

  Hide unused/empty `type` conditioning cases. Some conditioning options
  may generate empty cases for some data sets, e.g. a hour of the day
  when no measurements were taken. Empty `x` and `y` cases generate
  'holes' in individual plots. However, empty `type` cases would produce
  blank panels if plotted. Therefore, the default, `TRUE`, excludes
  these empty panels from the plot. The alternative `FALSE` plots all
  `type` panels.

- col.na:

  Colour to be used to show missing data.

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
object.

## Details

`trendLevel()` allows the use of third party summarising functions via
the `statistic` option. Any additional function arguments not included
within a function called using `statistic` should be supplied as a list
of named parameters and sent using `stat.args`. For example, the encoded
option `statistic = "mean"` is equivalent to
`statistic = mean, stat.args = list(na.rm = TRUE)` or the R command
`mean(x, na.rm = TRUE)`. Many R functions and user's own code could be
applied in a similar fashion, subject to the following restrictions: the
first argument sent to the function must be the data series to be
analysed; the name 'x' cannot be used for any of the extra options
supplied in `stat.args`; and the function should return the required
answer as a numeric or `NA`. Note: If the supplied function returns more
than one answer, currently only the first of these is retained and used
by `trendLevel()`. All other returned information will be ignored
without warning. If the function terminates with an error when it is
sent an empty data series, the option `stat.safe.mode` should not be set
to `FALSE` or `trendLevel()` may fail. Note: The `stat.safe.mode = TRUE`
option returns an NA without warning for empty data series.

## See also

Other time series and trend functions:
[`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md),
[`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md),
[`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md),
[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md),
[`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md),
[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)

## Author

Karl Ropkins

David Carslaw

Jack Davison

## Examples

``` r
# basic use
# default statistic = "mean"
trendLevel(mydata, pollutant = "nox")


# applying same as 'own' statistic
my.mean <- function(x) mean(x, na.rm = TRUE)
trendLevel(mydata, pollutant = "nox", statistic = my.mean)


# alternative for 'third party' statistic
# trendLevel(mydata, pollutant = "nox", statistic = mean,
#           stat.args = list(na.rm = TRUE))

if (FALSE) { # \dontrun{
# example with categorical scale
trendLevel(mydata,
  pollutant = "no2",
  border = "white", statistic = "max",
  breaks = breakOpts(
    c(0, 50, 100, 500),
    labels = c("low", "medium", "high")
  ),
  cols = c("forestgreen", "yellow", "red")
)
} # }
```
