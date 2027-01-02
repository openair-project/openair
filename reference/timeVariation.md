# Temporal variation plots with flexible panel control

Plots temporal variation for different variables, typically pollutant
concentrations, across user-defined time scales. Multiple panels can be
shown, such as hour of the day, day of the week, week of the year, month
of the year, annual mean, or any other time-based grouping the user
specifies. By default, this function plots the diurnal, day of the week
and monthly variation for different variables, typically pollutant
concentrations. Four separate plots are produced. This is a convenient
alternative to using
[`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
and assembling the plots manually.

## Usage

``` r
timeVariation(
  mydata,
  pollutant = "nox",
  panels = c("hour.weekday", "hour", "month", "weekday"),
  local.tz = NULL,
  normalise = FALSE,
  xlab = NULL,
  name.pol = NULL,
  type = NULL,
  group = NULL,
  difference = FALSE,
  statistic = "mean",
  conf.int = NULL,
  B = 100,
  ci = TRUE,
  cols = "hue",
  theme = "default",
  ref.y = NULL,
  key = NULL,
  key.columns = NULL,
  key.rows = NULL,
  key.position = "top",
  key.title = NULL,
  panel.gap = 1.5,
  auto.text = TRUE,
  alpha = 0.4,
  windflow = NULL,
  plot = TRUE,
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

- panels:

  A vector of character values which can be passed to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md);
  used to define each panel in the plot. The first panel will take up
  the entire first row, and any remaining panels will make up the bottom
  row. If a single panel is given, it will take up the entire plotting
  area. Combining two `type` strings delimited with a full stop (e.g.,
  `"hour.weekday"`) will use the first as the x-axis variable the second
  as a facet.

- local.tz:

  Used for identifying whether a date has daylight savings time (DST)
  applied or not. Examples include `local.tz = "Europe/London"`,
  `local.tz = "America/New_York"`, i.e., time zones that assume DST.
  <https://en.wikipedia.org/wiki/List_of_zoneinfo_time_zones> shows time
  zones that should be valid for most systems. It is important that the
  original data are in GMT (UTC) or a fixed offset from GMT.

- normalise:

  Should variables be normalised? The default is `FALSE`. If `TRUE` then
  the variable(s) are divided by their mean values. This helps to
  compare the shape of the diurnal trends for variables on very
  different scales.

- xlab:

  x-axis label; one for each `panel`. Defaults to the x-axis variable
  defined in `panels`. Must be the same length as `panels`.

- name.pol:

  This option can be used to give alternative names for the variables
  plotted. Instead of taking the column headings as names, the user can
  supply replacements. For example, if a column had the name "nox" and
  the user wanted a different description, then setting
  `name.pol = "nox before change"` can be used. If more than one
  pollutant is plotted then use `c` e.g.
  `name.pol = c("nox here", "o3 there")`.

- type:

  `type` determines how the data are split i.e. conditioned, and then
  plotted. `NULL` (the default) will produce a single plot using the
  entire data. Type can be one of the built-in types as detailed in
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md),
  e.g., `"season"`, `"year"`, `"weekday"` and so on. For example,
  `type = "season"` will produce four plots — one for each season.

  It is also possible to choose `type` as another variable in the data
  frame. If that variable is numeric, then the data will be split into
  four quantiles (if possible) and labelled accordingly. If type is an
  existing character or factor variable, then those categories/levels
  will be used directly. This offers great flexibility for understanding
  the variation of different variables and how they depend on one
  another.

  Only one `type` is allowed in `timeVariation()`, and it is applied to
  each `panel`. For additional splits, use the `"x.type"` syntax in the
  `panels` argument (e.g, `panels = c("hour.weekday")`).

- group:

  This sets the grouping variable to be used. For example, if a data
  frame had a column `site` setting `group = "site"` will plot all sites
  together in each panel. Passed to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md).
  If `NULL` (the default), each `pollutant` is shown in a different
  colour.

- difference:

  If two pollutants are chosen then setting `difference = TRUE` will
  also plot the difference in means between the two variables as
  `pollutant[2] - pollutant[1]`. Bootstrap 95% confidence intervals of
  the difference in means are also calculated. A horizontal dashed line
  is shown at y = 0. The difference can also be calculated if there is a
  column that identifies two groups, e.g., having used
  [`splitByDate()`](https://openair-project.github.io/openair/reference/splitByDate.md).
  In this case it is possible to call the function with the option
  `group = "split.by"` and `difference = TRUE`.

- statistic:

  Can be `"mean"` (default) or `"median"`. If the statistic is `"mean"`
  then the mean line and the 95% confidence interval in the mean are
  plotted by default. If the statistic is `"median"` then the median
  line is plotted together with the 5/95 and 25/75th quantiles are
  plotted. Users can control the confidence intervals with `conf.int`.

- conf.int:

  The confidence intervals to be plotted. If `statistic = "mean"` then
  the confidence intervals in the mean are plotted. If
  `statistic = "median"` then the `conf.int` and `1 - conf.int`
  *quantiles* are plotted. Any number of `conf.int`s can be provided.

- B:

  Number of bootstrap replicates to use. Can be useful to reduce this
  value when there are a large number of observations available to
  increase the speed of the calculations without affecting the 95%
  confidence interval calculations by much.

- ci:

  Should confidence intervals be shown? The default is `TRUE`. Setting
  this to `FALSE` can be useful if multiple pollutants are chosen where
  over-lapping confidence intervals can over complicate plots.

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

- ref.y:

  Either a single value or values representing the y axis intercepts to
  draw lines, or a list such as that provided by
  [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  to customise the colour/width/type/etc. of each line. See
  [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  for more details.

- key:

  By default `timeVariation()` produces four plots on one page. While it
  is useful to see these plots together, it is sometimes necessary just
  to use one for a report. If `key` is `TRUE`, a key is added to all
  plots allowing the extraction of a single plot *with* key. If `key` is
  `FALSE`, no key is shown for any plot.

- key.columns, key.rows:

  Number of columns or rows to be used in a categorical legend. With
  many categories a single column or row can make the key fit poorly in
  the plot. The user can thus choose to use several columns by setting
  `key.columns` to be less than the number of categories.

- key.position:

  Location where the legend is to be placed. Allowed arguments include
  `"top"`, `"right"`, `"bottom"`, `"left"` and `"none"`, the last of
  which removes the legend entirely.

- key.title:

  Used to set the title of the legend. The legend title is passed to
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  if `auto.text = TRUE`.

- panel.gap:

  The gap between panels in any split panel (e.g., the default
  `"hour.weekday"` panel).

- auto.text:

  Either `TRUE` (default) or `FALSE`. If `TRUE` titles and axis labels
  will automatically try and format pollutant names and units properly,
  e.g., by subscripting the "2" in "NO2". Passed to
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md).

- alpha:

  The alpha transparency used for plotting confidence intervals. `0` is
  fully transparent and 1 is opaque. The default is `0.4`.

- windflow:

  If `TRUE`, the vector-averaged wind speed and direction will be
  plotted using arrows. Alternatively, can be a list of arguments to
  control the appearance of the arrows (colour, linewidth, alpha value,
  etc.). See
  [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  for details.

- plot:

  When `openair` plots are created they are automatically printed to the
  active graphics device. `plot = FALSE` deactivates this behaviour.
  This may be useful when the plot *data* is of more interest, or the
  plot is required to appear later (e.g., later in a Quarto document, or
  to be saved to a file).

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
object. The components of `timeVariation()` are named after `panels`.
`main.plot` is a
[patchwork](https://patchwork.data-imaginist.com/reference/patchwork-package.html)
assembly.

## Details

The variation of pollutant concentrations by time can reveal many
interesting features that relate to source types and meteorology. For
traffic sources, there are often important differences in the way
vehicles vary by type - e.g., fewer heavy vehicles at weekends.

Users can supply their own `ylim`, e.g. `ylim = c(0, 200)`, which will
be used for all plots. Alternatively, `ylim` can be a list equal to the
length of `panels` to control y-limits for each individual panel, e.g.
`ylim = list(c(-100,500), c(200, 300), c(-400,400), c(50,70))`.

Note also that the `timeVariation()` function works well on a subset of
data and in conjunction with other plots. For example, a
[`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
may highlight an interesting feature for a particular wind
speed/direction range. By filtering for those conditions
`timeVariation()` can help determine whether the temporal variation of
that feature differs from other features — and help with source
identification.

## See also

Other time series and trend functions:
[`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md),
[`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md),
[`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md),
[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md),
[`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md),
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)

## Author

David Carslaw

Jack Davison

## Examples
