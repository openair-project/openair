# Plot wind speed and direction frequencies and other statistics

`polarFreq()` divides wind speed and direction into "bins" and colours
each bin by how often it occurs or, with a `pollutant`, by a statistic
of its concentrations.

## Usage

``` r
polarFreq(
  mydata,
  pollutant = NULL,
  ws = "ws",
  wd = "wd",
  statistic = "frequency",
  ws.int = 1,
  wd.nint = 36,
  grid.line = 5,
  limits = NULL,
  breaks = NULL,
  trans = "sqrt",
  cols = "default",
  theme = "default",
  type = NULL,
  min.bin = 1,
  percentile = NULL,
  ws.upper = NULL,
  angle.scale = 45,
  compass.points = 4,
  offset = 10,
  border.col = "transparent",
  key.title = paste(statistic, pollutant, sep = " "),
  key.columns = NULL,
  key.rows = NULL,
  key.position = "right",
  auto.text = TRUE,
  plot = TRUE,
  key = NULL,
  ...
)
```

## Arguments

- mydata:

  A data frame minimally containing a wind speed and a wind direction. A
  `date` column is also needed if `type` is a date-based type, e.g.,
  `"year"`.

- pollutant:

  The name of a column to summarise in each bin, e.g.,
  `pollutant = "nox"`. Needed for any `statistic` other than
  `"frequency"`.

- ws:

  The name of the column in `mydata` representing the wind speed.
  Defaults to `"ws"`.

- wd:

  The name of the column in `mydata` representing the decimal wind
  direction, 0 to 360 where 0/360 are North and 180 is South. Defaults
  to `"wd"`.

- statistic:

  The statistic to calculate for each wind speed/direction bin. One of:

  - `"frequency"` (the default): the number of measurements in each bin.

  - `"mean"`, `"median"`, `"max"` (maximum) or `"stdev"` (standard
    deviation; `"sd"` also works): the statistic of `pollutant` in each
    bin.

  - `"percentile"`: a percentile of `pollutant` in each bin; see
    `percentile`.

  - `"weighted.mean"`: each bin's contribution to the total
    concentration of `pollutant`, as a percentage. This is its mean
    concentration weighted by how often it occurs.

  If a `pollutant` is given with `statistic = "frequency"`, `"mean"` is
  used with a warning.

- ws.int:

  The wind speed interval of each bin. In some cases, e.g., a low met
  mast, an interval of 0.5 may be more appropriate.

- wd.nint:

  The number of wind direction intervals. The default, `36`, gives
  intervals of 10 degrees.

- grid.line:

  The spacing of the wind speed grid lines.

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

- min.bin:

  The minimum number of points allowed in a wind speed/wind direction
  bin. The default is 1. A value of two requires at least 2 valid
  records in each bin an so on; bins with less than 2 valid records are
  set to NA. Care should be taken when using a value \> 1 because of the
  risk of removing real data points. It is recommended to consider your
  data with care. Also, the `polarFreq` function can be of use in such
  circumstances.

- percentile:

  The percentile level (0 to 100) used when `statistic = "percentile"`.
  If not given, `50` is used with a warning. Bins with few measurements
  won't give reliable high or low percentiles, so consider also setting
  `min.bin`.

- ws.upper:

  The upper wind speed to show. This is useful for ensuring a consistent
  scale between different plots. For example, to always show wind speeds
  between 0 and 10, set `ws.upper = 10`. If `NULL` (the default), all
  the data are shown.

- angle.scale:

  In radial plots (e.g.,
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)),
  the radial scale is drawn directly on the plot itself. While suitable
  defaults have been chosen, sometimes the placement of the scale may
  interfere with an interesting feature. `angle.scale` can take any
  value between `0` and `360` to place the scale at a different angle,
  or `FALSE` to move it to the side of the plots.

- compass.points:

  In radial plots (e.g.,
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)),
  the number of compass directions to label and draw gridlines for. The
  default, `4`, shows N/E/S/W. `8` adds the intercardinal directions
  (NE/SE/SW/NW) and `16` further adds the secondary intercardinal
  directions (NNE/ENE/ESE/etc.). `0` displays no gridlines.

- offset:

  `offset` controls the size of the 'hole' in the middle and is
  expressed on a scale of `0` to `100`, where `0` is no hole and `100`
  is a hole that takes up the entire plotting area.

- border.col:

  The colour of the boundary of each wind speed/direction bin. The
  default is transparent. Another useful choice sometimes is `"white"`.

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
object

## Details

By default, `polarFreq()` shows how often each wind speed and direction
occurs. In this respect it is similar to
[`windRose()`](https://openair-project.github.io/openair/reference/windRose.md),
but with wind direction intervals set by `wd.nint` (10 degrees by
default) and wind speed intervals set by `ws.int`.

With a `pollutant`, each bin can instead show a statistic of its
concentrations (see `statistic`). Plotting mean concentrations is useful
for source identification, and is like
[`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
without smoothing, which may be preferable for some data.
`statistic = "weighted.mean"` is useful for understanding the relative
importance of different sources. For example, high mean concentrations
may be seen at high wind speeds, but if those wind speeds are rare,
their contribution to overall concentrations may be very low.

## See also

Other polar directional analysis functions:
[`percentileRose()`](https://openair-project.github.io/openair/reference/percentileRose.md),
[`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md),
[`polarCluster()`](https://openair-project.github.io/openair/reference/polarCluster.md),
[`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md),
[`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md),
[`pollutionRose()`](https://openair-project.github.io/openair/reference/pollutionRose.md),
[`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)

## Author

David Carslaw

## Examples

``` r
# basic wind frequency plot
polarFreq(mydata)


# wind frequencies by year
polarFreq(mydata, type = "year")


# mean SO2 by year, showing only bins with at least 2 points
polarFreq(
  mydata,
  pollutant = "so2",
  type = "year",
  statistic = "mean",
  min.bin = 2
)


# contribution of each bin to the total SO2 by year
polarFreq(
  mydata,
  pollutant = "so2",
  type = "year",
  statistic = "weighted.mean",
  min.bin = 2
)


# user-defined breaks, useful for highlighting bins with a certain number of
# measurements
polarFreq(mydata, breaks = c(0, 10, 50, 100, 250, 500, 700))


# contribution by wind direction only (one wide wind speed interval), with
# a larger `offset`
polarFreq(
  mydata,
  pollutant = "pm25",
  statistic = "weighted.mean",
  offset = 50,
  ws.int = 25,
  trans = FALSE
)
```
