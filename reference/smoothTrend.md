# Calculate nonparametric smooth trends

Use non-parametric methods to calculate time series trends

## Usage

``` r
smoothTrend(
  mydata,
  pollutant = "nox",
  avg.time = "month",
  data.thresh = 0,
  statistic = "mean",
  percentile = NA,
  k = NULL,
  deseason = FALSE,
  simulate = FALSE,
  n = 200,
  autocor = FALSE,
  type = NULL,
  group = NULL,
  cols = "brewer1",
  theme = "default",
  ref.x = NULL,
  ref.y = NULL,
  key.title = NULL,
  key.columns = NULL,
  key.rows = NULL,
  key.position = "bottom",
  name.pol = NULL,
  date.breaks = 7,
  date.format = NULL,
  auto.text = TRUE,
  ci = TRUE,
  progress = TRUE,
  plot = TRUE,
  key = NULL,
  ...
)
```

## Arguments

- mydata:

  A data frame of time series. Must include a `date` field and at least
  one variable to plot.

- pollutant:

  Name of variable to plot. Two or more pollutants can be plotted, in
  which case a form like `pollutant = c("nox", "co")` should be used.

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

  Statistic used for calculating the averaged (by default, monthly)
  values. Default is `"mean"`; any statistic accepted by
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  can be used (e.g., `"median"`, `"max"` or `"percentile"`).

- percentile:

  Percentile value(s) to use with `statistic = "percentile"`. Supplying
  `percentile` sets `statistic = "percentile"` automatically. Can be a
  vector of numbers e.g. `percentile = c(5, 50, 95)` will plot the 5th,
  50th and 95th percentile values together on the same plot (only with a
  single `pollutant`).

- k:

  The basis dimension of the smooth fitted by
  [`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html), which sets the
  maximum flexibility ("wiggliness") of the trend. By default `k` is
  chosen by `mgcv` (10), and the amount of smoothing within that limit
  is optimised automatically. Setting a lower `k` forces a smoother
  trend. `k` must be smaller than the number of averaged values in each
  panel. If a GAM cannot be fitted (e.g., too few data for `k`), a loess
  smooth is used instead, with a warning.

- deseason:

  Should the data be deseasonalised first? If `TRUE` the function `stl`
  is used (seasonal trend decomposition using loess). This requires
  monthly data (`avg.time = "month"`) and more than 2 years of it; with
  less, a warning is given and the data are not deseasonalised. Note
  that if `TRUE` missing data are first imputed using a linear
  regression by month because `stl` cannot handle missing data. In this
  case the plot shows where the missing data have been imputed as a grey
  filled circle.

- simulate:

  Should bootstrap simulations (residual resampling) be used to estimate
  the confidence intervals of the trend? The default is `FALSE`, which
  uses the standard errors of the GAM.

- n:

  Number of bootstrap simulations if `simulate = TRUE`.

- autocor:

  Should autocorrelation be considered in the trend uncertainty
  estimates? The default is `FALSE`. Only used when `simulate = TRUE`,
  when a block bootstrap is used. Generally, accounting for
  autocorrelation increases the uncertainty of the trend estimate
  sometimes by a large amount.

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

- group:

  The grouping variable to use, if any. Setting this to a variable in
  the data frame fits and plots a separate trend for each group in the
  same panel, in different colours. If set to a variable that is a
  character or factor, those categories or factor levels will be used
  directly. If set to a numeric variable, it will split that variable in
  to quantiles. `group` can only be used with a single `pollutant` and
  `percentile`.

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

  - `"print"`, a strictly greyscale theme optimised for black-and-white
    reproduction, with stronger structural elements such as clearer
    gridlines and axis definitions to ensure good contrast and
    readability in printed or photocopied outputs.

  Please note that if a global theme is set with
  [`ggplot2::theme_set()`](https://ggplot2.tidyverse.org/reference/get_theme.html)
  to anything other than the default
  [`ggplot2::theme_grey()`](https://ggplot2.tidyverse.org/reference/ggtheme.html),
  the selected openair theme will not be fully applied; instead, only
  minimal adjustments (such as legend positioning) will be made.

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

- name.pol:

  This option can be used to give alternative names for the variables
  plotted. Instead of taking the column headings as names, the user can
  supply replacements. For example, if a column had the name "nox" and
  the user wanted a different description, then setting
  `name.pol = "nox before change"` can be used. If more than one
  pollutant is plotted then use `c` e.g.
  `name.pol = c("nox here", "o3 there")`.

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

- auto.text:

  Either `TRUE` (default) or `FALSE`. If `TRUE` titles and axis labels
  will automatically try and format pollutant names and units properly,
  e.g., by subscripting the "2" in "NO2". Passed to
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md).

- ci:

  Should confidence intervals be plotted? The default is `TRUE`.

- progress:

  Show a progress bar when many groups make up `type`? Defaults to
  `TRUE`.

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
object. Its `data` is a list of two data frames: `data`, the averaged
(and, if `deseason = TRUE`, deseasonalised) values that are plotted,
with an `imputed` column flagging gap-filled values; and `fit`, the
fitted trend (`pred`) and its confidence interval (`lower`, `upper`),
with a `method` column recording whether a `"gam"` or `"loess"` smooth
was used (or `"none"` if neither could be fitted). With `group`, both
also include a column named after the `group` variable.

## Details

The `smoothTrend()` function provides a flexible way of estimating the
trend in the concentration of a pollutant or other variable. The data
are first averaged (by default, monthly means; see `avg.time` and
`statistic`) from an hourly (or higher resolution) or daily time series.
There is the option to deseasonalise monthly data if there is evidence
of a seasonal cycle.

`smoothTrend()` uses a Generalized Additive Model (GAM) fitted with
[`mgcv::gam()`](https://rdrr.io/pkg/mgcv/man/gam.html) to find the most
appropriate level of smoothing. The function is particularly suited to
situations where trends are not monotonic (see discussion with
[`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md)
for more details on this). The `smoothTrend()` function is particularly
useful as an exploratory technique e.g. to check how linear or
non-linear trends are.

95% confidence intervals are shown by shading (see `ci`). Bootstrap
estimates of the confidence intervals are also available through the
`simulate` option. Residual resampling is used.

Trends can be considered in a very wide range of ways, controlled by
setting `type` - see examples below.

## See also

Other time series and trend functions:
[`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md),
[`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md),
[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md),
[`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md),
[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md),
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)

## Author

David Carslaw

## Examples

``` r
# trend plot for nox
smoothTrend(mydata, pollutant = "nox")


# trend plot by each of 8 wind sectors
if (FALSE) { # \dontrun{
smoothTrend(mydata, pollutant = "o3", type = "wd", ylab = "o3 (ppb)")

# separate trends for weekdays and weekends in the same panel
smoothTrend(mydata, pollutant = "nox", group = "weekend")

# several pollutants, no plotting symbol
smoothTrend(mydata, pollutant = c("no2", "o3", "pm10", "pm25"), shape = NA)

# percentiles
smoothTrend(mydata,
  pollutant = "o3", statistic = "percentile",
  percentile = 95
)

# several percentiles with control over lines used
smoothTrend(mydata,
  pollutant = "o3", statistic = "percentile",
  percentile = c(5, 50, 95), linewidth = c(1, 2, 1), linetype = c(5, 1, 5)
)
} # }
```
