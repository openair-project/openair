# Plot time series values in a conventional calendar format

This function will plot data by month laid out in a conventional
calendar format. The main purpose is to help rapidly visualise
potentially complex data in a familiar way. Users can also choose to
show daily mean wind vectors if wind speed and direction are available.

## Usage

``` r
calendarPlot(
  mydata,
  pollutant = "nox",
  year = NULL,
  month = NULL,
  type = "month",
  statistic = "mean",
  data.thresh = 0,
  percentile = 95,
  annotate = "date",
  windflow = NULL,
  cols = "heat",
  theme = "default",
  limits = NULL,
  breaks = NULL,
  trans = FALSE,
  lim = NULL,
  col.lim = c("grey30", "black"),
  col.na = "white",
  font.lim = c(1, 2),
  cex.lim = c(0.6, 0.9),
  cex.date = 0.6,
  digits = 0,
  w.shift = 0,
  w.abbr.len = 1,
  remove.empty = TRUE,
  show.year = TRUE,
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

  A data frame of time series. Must include a `date` field and at least
  one variable to plot.

- pollutant:

  Mandatory. A pollutant name corresponding to a variable in a data
  frame should be supplied e.g. `pollutant = "nox"`.

- year:

  Year to plot e.g. `year = 2003`. If not supplied and `mydata` contains
  more than one year, the earliest year of the data will be
  automatically selected. Manually setting `year` to `NULL` will use all
  available years.

- month:

  If only certain months are required. To only plot certain months use
  the `month` option where month is a numeric 1:12 e.g.
  `month = c(1, 12)` to only plot January and December.

- type:

  `type` determines how the data are split, i.e., conditioned, and then
  plotted. Usually only one type can be used with this function, as one
  faceting 'direction' is reserved by the month of the year. If a single
  `type` is given, its levels will form the columns of the resulting
  grid, with the months as rows. Alternatively, `c("month", type)` can
  be specified to swap these, so the months form the columns and `type`
  the rows.

  If only one month is plotted (e.g., selected using `month` and
  `year`), the month is shown as the plot title rather than a facet. A
  single `type` is then wrapped (with `"wd"` laid out like a compass),
  and two types can be given, such as `c("site", "weekend")`, the first
  forming the columns and the second the rows.

  `type = "year"` is a special case for `calendarPlot()` and will
  automatically prevent a single year from being selected (unless
  specified using the `year` argument) and set `show.year` to `FALSE`.

- statistic:

  Statistic passed to
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).
  Note that if `statistic %in% c("max", "min")` and `windflow` is used,
  the hour corresponding to the maximum/minimum concentration of
  `pollutant` is used to provide the associated `ws` and `wd`, and not
  the maximum/minimum daily `ws` or `wd`.

- data.thresh:

  The data capture threshold to use (%). A value of zero means that all
  available data will be used in a particular period regardless if of
  the number of values available. Conversely, a value of 100 will mean
  that all data will need to be present for the average to be
  calculated, else it is recorded as `NA`. See also `interval`,
  `start.date` and `end.date` to see whether it is advisable to set
  these other options.

- percentile:

  The percentile level (0-100) used when `statistic = "percentile"`.
  Defaults to `95`.

- annotate:

  This option controls what appears on each day of the calendar. Can be:

  - `"date"` — shows day of the month

  - `"value"` — shows the daily value of `statistic`

  - `"none"` — shows no label

  Labels can't be shown alongside wind vectors, so `annotate` is ignored
  (with a warning, if set) when `windflow` is used.

- windflow:

  If `TRUE`, the vector-averaged wind speed and direction will be
  plotted using arrows. Alternatively, can be a list of arguments to
  control the appearance of the arrows (colour, linewidth, alpha value,
  etc.). See
  [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  for details.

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

- lim:

  A threshold value to help differentiate values above and below `lim`.
  It is used when `annotate = "value"`. See `col.lim`, `font.lim` and
  `cex.lim` for control over the labels used.

- col.lim:

  For the annotation of concentration labels on each day. The first sets
  the colour of the text below `lim` and the second sets the colour of
  the text above `lim`.

- col.na:

  Colour to be used to show missing data.

- font.lim:

  For the annotation of concentration labels on each day. The first sets
  the font of the text below `lim` and the second sets the font of the
  text above `lim`. Note that font = 1 is normal text and font = 2 is
  bold text.

- cex.lim:

  For the annotation of concentration labels on each day. The first sets
  the size of the text below `lim` and the second sets the size of the
  text above `lim`.

- cex.date:

  The base size of the annotation text for the date.

- digits:

  The number of digits used to display concentration values when
  `annotate = "value"`.

- w.shift:

  Controls the order of the days of the week. By default the plot shows
  Saturday first (`w.shift = 0`). To change this so that it starts on a
  Monday for example, set `w.shift = 2`, and so on.

- w.abbr.len:

  The default (`1`) abbreviates the days of the week to a single letter
  (e.g., in English, S/S/M/T/W/T/F). `w.abbr.len` defines the number of
  letters to abbreviate until. For example, `w.abbr.len = 3` will
  abbreviate "Monday" to "Mon".

- remove.empty:

  Should months with no data present be removed? Default is `TRUE`. If
  `FALSE`, every month from the first to the last year of the data is
  shown (or only those in `month`, if given), including months with no
  data at all. For example, `year = c(2001, 2003)` also shows every
  month of 2002.

- show.year:

  If only a single year is being plotted, should the calendar labels
  include the year label? `TRUE` creates labels like "January-2000",
  `FALSE` labels just as "January". If multiple years of data are
  detected, this option is forced to be `TRUE`.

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

`calendarPlot()` will plot data in a conventional calendar format, i.e.,
by month and day of the week. Daily statistics are calculated using
[`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md),
which by default will calculate the daily mean concentration.

If wind direction is available it is then possible to plot the wind
direction vector on each day. This is very useful for getting a feel for
the meteorological conditions that affect pollutant concentrations. Note
that if hourly or higher time resolution are supplied, then
`calendarPlot()` will calculate daily averages using
[`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md),
which ensures that wind directions are vector-averaged.

If wind speed is also available, then using the `windflow` option will
plot the wind vectors whose length is scaled to the wind speed. Thus
information on the daily mean wind speed and direction are available.

It is also possible to plot categorical scales. This is useful where,
for example, an air quality index defines concentrations as bands, e.g.,
"good", "poor". In these cases users must supply `labels` and
corresponding `breaks`.

Note that it is possible to pre-calculate concentrations in some way
before passing the data to `calendarPlot()`. For example
[`rollingMean()`](https://openair-project.github.io/openair/reference/rollingMean.md)
could be used to calculate rolling 8-hour mean concentrations. The data
can then be passed to `calendarPlot()` and `statistic = "max"` chosen,
which will plot maximum daily 8-hour mean concentrations.

## See also

Other time series and trend functions:
[`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md),
[`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md),
[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md),
[`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md),
[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md),
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)

## Author

David Carslaw

## Examples

``` r
# basic plot
calendarPlot(mydata, pollutant = "o3", year = 2003)


# show wind vectors
calendarPlot(mydata, pollutant = "o3", year = 2003, windflow = TRUE)

if (FALSE) { # \dontrun{
# show wind vectors scaled by wind speed and different colours
calendarPlot(
  mydata,
  pollutant = "o3",
  year = 2003,
  windflow = TRUE,
  cols = "heat"
)

# show only specific months with selectByDate
calendarPlot(
  selectByDate(mydata, month = c(3, 6, 10), year = 2003),
  pollutant = "o3",
  year = 2003,
  windflow = TRUE,
  cols = "heat"
)

# categorical scale example
calendarPlot(
  mydata,
  pollutant = "no2",
  breaks = breakOpts(
    c(0, 50, 100, 150, 1000),
    labels = c("Very low", "Low", "High", "Very High")
  ),
  cols = c("lightblue", "green", "yellow", "red"),
  statistic = "max"
)

# UK daily air quality index
pm10.breaks <- c(0, 17, 34, 50, 59, 67, 75, 84, 92, 100, 1000)
calendarPlot(
  mydata,
  "pm10",
  year = 1999,
  breaks = breakOpts(
    pm10.breaks,
    labels = c(1:10)
  ),
  cols = "daqi",
  statistic = "mean",
  key.title = "PM10 DAQI"
)
} # }
```
