# Changelog

## openair (development version)

### Breaking Changes

- “Don’t split the data” is now `NULL` rather than `"default"`:

  - `type` now defaults to `NULL`, as does `group` in
    [`distPlot()`](https://openair-project.github.io/openair/reference/distPlot.md),
    [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
    (and so
    [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md))
    and
    [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md).
    [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md)
    also accepts `proportion = NULL` to show unsplit bars in a single
    colour.
  - `"default"` (and `NA` for
    [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)’s
    `group`) is still accepted and works exactly as before, but `NULL`
    is preferred.
  - When the data aren’t split, returned data no longer include a
    placeholder `default` column (or, for
    [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md),
    [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
    and
    [`distPlot()`](https://openair-project.github.io/openair/reference/distPlot.md),
    a `type` column) labelling the whole dataset, e.g., in
    [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md),
    [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md)
    and the `data` of plotting functions.
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    with no `type` returns the data unchanged;
    `cutData(type = "default")` still adds the column.
  - Why? `NULL` is the conventional way to say “nothing” in R (e.g.,
    `ggplot2::facet_wrap(NULL)` and `dplyr`’s `.by = NULL`), whereas
    `"default"` looked like a setting and was easy to confuse with a
    column name. Internally, `"default"` was treated as a real
    conditioning variable, which is why the placeholder column appeared
    in outputs; handling “no split” as `NULL` removes it and simplifies
    the code.

- [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md)
  no longer guesses the format of character `start` and `end` dates. It
  accepts yyyy-mm-dd and dd/mm/yyyy, optionally with HH:MM or HH:MM:SS;
  use the new `format` argument for anything else (e.g.,
  `format = "%m/%d/%Y"`).

- [`splitByDate()`](https://openair-project.github.io/openair/reference/splitByDate.md)
  now generates `labels` from `dates` by default, e.g.,
  `"before 2003-01-01"`/`"after 2003-01-01"`, or `"<= 2003-01-01"`,
  `"2003-01-01 to 2004-01-01"`, `"> 2004-01-01"` for several dates. Use
  `labels = c("before", "after")` for the old behaviour.

- [`rollingQuantile()`](https://openair-project.github.io/openair/reference/rollingQuantile.md)
  now names its count column `n_<pollutant>` (e.g., `n_o3`) rather than
  `counts`, consistent with
  [`rollingMean()`](https://openair-project.github.io/openair/reference/rollingMean.md).

### New Features

- [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  now accepts a vector of strings, returning one label for each, e.g.,
  for the `labels` of a ggplot2 scale.

- [`conditionalEval()`](https://openair-project.github.io/openair/reference/conditionalEval.md)’s
  `col.var` now accepts
  [`colourOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md),
  like `cols` in other functions.

- [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)
  gains `breaks`, to bin its continuous colour scales into categories,
  e.g., air quality bands. This applies to `z` and to
  `method = "level"`, `"hexbin"` and `"density"`, and works like
  `breaks` in, e.g.,
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md).
  Its colour keys (and binned legends for `"level"`, `"hexbin"` and
  `"density"`) now also span the full height or width of the plot, like
  other openair functions, rather than being drawn at ggplot2’s small
  default size. The same applies to the wind speed bias key of
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  when comparing two sets of wind data (`ws2`/`wd2`).

- Colour scales are now shared across
  [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md),
  [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md),
  [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md),
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md),
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md),
  [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md),
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  and
  [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md),
  so behave consistently:

  - Continuous colour keys now use “pretty” breaks, which typically
    label more values (e.g., `polarPlot(mydata, "nox")` previously
    labelled only 100 and 200). Keys on a transformed scale (e.g.,
    `trans = TRUE`) use breaks suited to that transform;
    [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md)
    previously used linear breaks here, which bunched up on a log scale.
  - Missing grid cells in
    [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
    are now transparent when `breaks` are used, as they already were for
    continuous scales, rather than grey.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  is substantially faster, particularly for large datasets with many
  sites: around 18x for hourly data from 20 sites with `data.thresh`.
  The duplicate date check used by several functions is also much
  faster.

- Polar plots
  ([`windRose()`](https://openair-project.github.io/openair/reference/windRose.md),
  [`pollutionRose()`](https://openair-project.github.io/openair/reference/pollutionRose.md),
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md),
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md),
  [`percentileRose()`](https://openair-project.github.io/openair/reference/percentileRose.md),
  [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md),
  [`polarCluster()`](https://openair-project.github.io/openair/reference/polarCluster.md),
  [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md))
  gain `compass.points`: `8` adds NE/SE/SW/NW, `16` adds NNE/ENE/etc.,
  and `0` removes all compass labels
  ([\#398](https://github.com/openair-project/openair/issues/398)).

- [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md)
  gains `format` to control how `start` and `end` are read. A character
  `end` includes the whole period its format specifies, e.g.,
  `start = "2003-06", end = "2003-08", format = "%Y-%m"` selects June to
  August.

- [`splitByDate()`](https://openair-project.github.io/openair/reference/splitByDate.md)
  gains `right`, controlling whether a time exactly on a split date
  falls in the earlier (`TRUE`, the default) or later (`FALSE`)
  partition. It also now reads `dates` like
  [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md)
  (yyyy-mm-dd, yyyy/mm/dd or dd/mm/yyyy, optionally with a time).

- [`rollingQuantile()`](https://openair-project.github.io/openair/reference/rollingQuantile.md)
  gains `new.name` to name its quantile columns, e.g.,
  `new.name = c("o3_low", "o3_high")`.

- [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
  now uses version 9 of Fabio Crameri’s Scientific Colour Maps. Many
  existing palettes have updated colours (e.g., `"bam"`, `"broc"`,
  `"cork"`, `"hawaii"`, `"lisbon"` and `"vik"`), and six palettes are
  new: `"batlowO"`, `"bukavu"`, `"delphi"`, `"fes"`, `"oleron"` and
  `"ston"`.
  [`openSchemes()`](https://openair-project.github.io/openair/reference/openSchemes.md)
  gains `"multiseq"` (`"bukavu"`, `"fes"`, `"oleron"`) and `"cyclic"`
  (`"bamO"`, `"batlowO"`, `"brocO"`, `"corkO"`, `"romaO"`, `"vikO"`)
  `palette_type`s; these palettes are no longer listed as sequential.

- openair objects gain
  [`grid::grid.draw()`](https://rdrr.io/r/grid/grid.draw.html),
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) and
  [`tibble::as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html)
  methods, so they can be saved with
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  and their data extracted directly. Use `subset` to choose between
  several data frames (e.g., from
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)).

- [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
  and
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  gain `windflow`, adding arrows showing the vector-averaged wind for
  each point (separately for each `group`). The averaged `ws` and `wd`
  are returned in `data`.

- [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  gains `legend` and `legend.title`. `legend = TRUE` adds a legend of
  arrows labelled with the wind speeds they represent, drawn at the same
  lengths as on the plot. It is off by default. Arrowheads are now sized
  in proportion to the arrow length so they match the legend.

- `windflow` arrow lengths now increase linearly with wind speed,
  starting from 0 m/s. Previously, lengths scaled with the square root
  of wind speed relative to the calmest value in the data, which
  exaggerated differences between light winds. A lower `limits` of `NA`
  now means `0`.

- [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
  gives more informative errors and warnings:

  - Invalid arguments (e.g., an unknown `statistic`, `percentile`
    outside 0-100, a non-positive `upper`, or `"york_slope"` without
    `x_error`/`y_error`) now give clear errors rather than obscure
    failures. A malformed `limits` now errors rather than being silently
    ignored.
  - A `percentile` that looks like a proportion (e.g., `0.9`) gives a
    warning suggesting `90`, and a `wd` that looks like it is in radians
    gives a warning.
  - Data where the radial variable `x` has only one value, or where no
    surface could be calculated at all, now give clear errors.
  - When there are too few data to fit a surface, the warning now says
    which panel is affected, how many bins have data, and what to try.
    With `uncertainty = TRUE` this is now an informative error, and
    `type` being ignored now gives a warning.

- [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md)
  matches `statistic` case-insensitively (e.g., `"rmse"`) and passes
  `method` (e.g., `"spearman"`) to
  [`cor.test()`](https://rdrr.io/r/stats/cor.test.html) for `r`. Its
  documentation now gives the formula for each statistic.

- [`runRegression()`](https://openair-project.github.io/openair/reference/runRegression.md)
  gains `type`, so rolling regressions can be calculated separately for
  each site (e.g., `type = "site"`) or any other
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  option, without windows spanning groups. Previously, data from several
  sites gave an error.

### Bug Fixes

- [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  fixes:

  - Text is only formatted as a whole word, so e.g. `no3` no longer
    becomes “nO₃”, nor `pm100` “PM₁₀0”.
  - Overlapping text is formatted correctly, e.g. `pmcoarse`, `pmfine`
    and `km/hour` (previously “PM_(coarse)oarse” etc.).
  - Matching ignores case, so e.g. `PMC` and `UG/M3` are formatted too.
  - Labels no longer gain a trailing space, and `tau` is now recognised.
  - Text with more than one line break (`\n`) now shows every line,
    rather than silently dropping all but the first two.
  - Backslashes are kept as typed; previously, e.g., `"C:\\data"` was
    left unformatted.

- `scatterPlot(linear = TRUE)` no longer fails to draw for long variable
  names, or for names containing an apostrophe when `auto.text = FALSE`.

- [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md)
  fixes:

  - Wind speed bins are now drawn in the right place, e.g., 0 to 1 m/s
    rather than 0.5 to 1.5 m/s; previously every bin was drawn half a
    `ws.int` too far out.
  - An unsupported `statistic` (e.g., `"min"`) now gives an informative
    error, rather than “argument is not a matrix”.
  - `wd.nint` is now respected when the wind direction column isn’t
    called `"wd"`.

- [`calcPercentile()`](https://openair-project.github.io/openair/reference/calcPercentile.md)
  fixes:

  - More than one `pollutant` now gives a clear error.
  - Repeated `percentile` values no longer give duplicate `.x`/`.y`
    columns.
  - It is faster, as only `pollutant` is averaged rather than every
    column in `mydata`.

- [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  output data from `statistic = "cwt"` or `"pscf"` with `smooth = TRUE`
  now includes the `statistic` (and `percentile`) columns, as other
  statistics do.

- [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
  fixes:

  - ColorBrewer qualitative palettes (e.g., `"Set1"`) now return their
    maximum number of colours by default, like other qualitative
    palettes, and warn when interpolated beyond it.
  - `begin` and `end` now act continuously rather than snapping to each
    palette’s defining colours, and now also work for ColorBrewer
    diverging palettes.
  - `begin` and `end` now select a subset of the colours of qualitative
    palettes, e.g., `openColours("okabeito", end = 0.9)` drops its final
    black.
  - With `direction = -1`, all qualitative palettes now reverse their
    first `n` colours, as ColorBrewer palettes did; others previously
    took the last `n` colours.
  - `n` is now validated, and invalid `scheme` values give clearer
    errors.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  no longer merges repeated clock times when the clocks go back, e.g.,
  01:00 BST and 01:00 GMT in data in `"Europe/London"` time, which were
  previously averaged as one period. Output is now always sorted by
  date.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  now adds `NA` rows for missing periods in data with daylight saving
  time, as it already did for data in UTC/GMT.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  now returns `NA` for wind direction when `statistic` is `"sd"`,
  `"percentile"` or `"sum"`. These were previously applied to the wind
  components (or, for `"sum"`, to the directions themselves), giving
  meaningless values, e.g., `"sd"` directions were always between 0 and
  90 degrees. `"mean"` and `"median"` are unchanged.

- [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md)
  fixes:

  - `statistic = "cpf"` without a `percentile` now warns and uses the
    75th percentile, as
    [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
    does. Previously, the CPF was silently zero everywhere.
  - With more than one `pollutant`, a `type` is no longer silently
    ignored; the plot is split by both. Only one `type` can be used
    alongside several pollutants.
  - `period = "trend"` no longer returns grid cells with missing dates
    at the start and end of each year.
  - `period = "weekday"` now places each hour correctly, rather than the
    last hour of each day at the same position as the first hour of the
    next.
  - An invalid `resolution` now gives a clear error. The `"ultra.fine"`
    resolution is now documented, and the documentation of `date.pad`
    has been corrected.
  - `period = "hour"` now runs from 0 to 24, with each hour placed in
    the middle of its interval, and its axis labels are at the right
    hours. Previously, the axis stopped at 23 and labels were up to an
    hour out (e.g., “24” at 23:00).
  - Time bins are now placed at their middles, so all periods are
    slightly more accurately positioned.

- [`runRegression()`](https://openair-project.github.io/openair/reference/runRegression.md)
  now checks `run.len`, which must be a whole number of at least 3.
  Previously, a fractional `run.len` (e.g., `2.5`) silently gave
  incorrect regressions, `run.len = 2` gave meaningless results (a line
  through two points always has R² = 1), and a `run.len` longer than the
  data gave an unclear error.

- [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)
  fixes:

  - Dates on the y axis are now shown as dates, rather than as numbers
    of seconds. Dates were already supported on the x axis.
  - `method = "hexbin"` now uses the same default continuous colour
    palette as the other methods, rather than stretching the qualitative
    `"hue"` palette across its colour scale. With `linear = TRUE`, its
    fitted equations are now placed in the same way as for
    `method = "scatter"`, and it no longer gives a message about the
    formula used.
  - `ref.x` and `ref.y` now work correctly with `method = "density"`,
    and use the type of the other axis (e.g., dates) correctly with
    `method = "scatter"`.
  - `plot.type = "l"` and `"b"` with a `group` no longer warn about an
    unknown `shape` aesthetic.
  - Options for `type` passed through `...` (e.g.,
    `hemisphere = "southern"`) are now used when `avg.time` isn’t set.
    Previously they were silently ignored.

- [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md)
  and
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  handle trajectories crossing the 180th meridian (e.g., in New Zealand
  and the Pacific):

  - With a lat/lon `crs` (including the default, `4326`), trajectories
    crossing the 180th meridian were drawn (and gridded) across the
    whole world. Their longitudes are now converted to 0-360 so they are
    continuous, and the base map is shifted to match. Data that don’t
    cross the 180th meridian are unaffected.
  - With local projections (e.g., New Zealand Transverse Mercator,
    `crs = 2193`), countries far from the plotted area could be smeared
    into grey bands across the map. The base map is now cropped to the
    plotted area before it is projected.

- [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  fixes:

  - It no longer errors when `windflow` is used with `group = TRUE` and
    no `type`.
  - `normalise` now applies within each `type` panel and `group`.
    Previously, series were normalised only by pollutant, e.g., with
    `group = "site"` all sites were scaled by the same value, and with a
    date only one panel was 100 on that date.
  - `stack = TRUE` no longer drops data (with a “Removed rows” warning)
    for 29 February when the first year of data isn’t a leap year, or
    around daylight saving time changes, e.g., in `"Europe/London"`
    time.
  - A `type` or `group` column called `variable` or `value` now gives a
    clear error. Previously it gave an obscure “Names must be unique”
    error.
  - `date.pad = TRUE` now works when `group` is a column in the data,
    padding each group separately. Previously it gave a “duplicate
    dates” error.
  - The default y axis label now uses `name.pol`, rather than the column
    names.
  - With `stack = TRUE` (or `type = "year"`), the returned data now have
    their real dates. Previously all dates were moved into the same
    year, as they are for plotting.
  - `normalise` with a date now works with `Date` columns, and reads the
    date in the time zone of the data rather than always in GMT. It also
    accepts `Date` and `POSIXct` objects, and strings like
    `"1998-01-01"` as well as `"1/1/1998"`, like
    [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md).
    It now warns when a series has no data near the date (its nearest
    value is still used), or when a series would be normalised by zero.
  - A `name.pol` of the wrong length now gives an error. Previously, a
    single name for several pollutants silently gave numbered labels,
    e.g., `"name1"`, `"name2"`.
  - An invalid `smooth_k` now gives a clear error, rather than failing
    when the smooth is fitted.

- [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md)
  with `deseason = TRUE` now warns when the data aren’t deseasonalised,
  i.e., when `avg.time` is `"season"` or `"year"`, or there are 2 years
  or fewer of monthly data. Previously `deseason` was silently ignored.
  Imputed months are also now drawn at the same `size` as other points,
  and gaps in the data no longer give “Removed rows containing missing
  values” warnings.

- [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
  fixes:

  - `deseason = TRUE` now warns when `avg.time = "year"` or there are
    too few data to deseasonalise, rather than silently skipping it.
    Other non-monthly `avg.time` values (e.g., `"week"`) now give a
    clear error, rather than an obscure one.
  - Imputed months (shown when `deseason = TRUE`) are now drawn at the
    same size as other points, rather than at the default size with an
    “empty aesthetic” warning.
  - With `simulate = TRUE`, the bootstrap refits now use `k`. Previously
    only the first fit did, so the confidence intervals came from a
    different model to the trend line.
  - When a GAM can’t be fitted (e.g., too few data for `k`), the fall
    back to a loess smooth now gives a warning naming the affected
    panels, and the returned `fit` data gain a `method` column (`"gam"`,
    `"loess"` or `"none"`). Previously this happened silently, which was
    common with `type = "season"` and only a few years of data.
  - The returned `fit` dates now keep the timezone of the data.
  - `type = "variable"` (a column called `variable`) no longer errors.
    In the returned data, the column is renamed `theVar`, as `variable`
    holds the pollutant names.
  - Missing averaged values, e.g., the months outside each season with
    `type = "season"`, no longer give “Removed rows containing missing
    values” warnings.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  and
  [`datePad()`](https://openair-project.github.io/openair/reference/datePad.md)
  (and so
  [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md)
  and
  [`calcPercentile()`](https://openair-project.github.io/openair/reference/calcPercentile.md))
  now read `start.date` and `end.date` like
  [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md).
  Previously dd/mm/yyyy dates were misread, e.g., `"1/1/1998"` as 19
  January in year 1.

- [`datePad()`](https://openair-project.github.io/openair/reference/datePad.md)
  now works with `Date` columns at intervals other than daily (e.g.,
  weekly).

- [`distPlot()`](https://openair-project.github.io/openair/reference/distPlot.md):

  - `method = "density"` now shows density for the default
    `position = "identity"` and counts for other positions, as
    documented; these were the wrong way round, so the y values didn’t
    match the axis label.
  - `log = TRUE` now removes values `<= 0` with a message rather than
    warning about infinite values. The docs also now note that
    `binwidth` is in log10 units when `log = TRUE`.
  - `group = "pollutant"` (or `type = "pollutant"`) now works, e.g., to
    overlay several pollutants in one panel; previously it errored.
  - The returned `data` now keeps the `pollutant` column.
  - `position = "dodge"` with `method = "freqpoly"` (as already with
    `"density"`) and any non-identity `position` with `method = "ecdf"`
    now fall back to `"identity"` with a message, rather than being
    silently changed or giving a meaningless plot.

- `polarPlot(statistic = "percentile")` works again; previously it
  always errored when making the legend title. Setting `min.bin` so high
  that no bins remain now gives an informative error rather than a
  row-count mismatch.

- [`importImperial()`](https://openair-project.github.io/openair/reference/importImperial.md)
  now accepts several `pollutant`s (e.g.,
  `pollutant = c("nox", "no2")`); previously this gave an error.

- [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md):

  - Groups with fewer than 3 complete pairs give `NA` for `r` and `P`
    rather than an error.
  - Statistics that can’t be calculated (e.g., `COE` for constant
    observations) are now `NA` rather than `-Inf`, `Inf` or `-1`.
  - `rank.name` is added to `type` if needed (previously ranking
    silently did nothing), and `"COE"` is added to `statistic` when
    ranking.
  - Output `type` columns follow the order given in `type`.

- [`splitByDate()`](https://openair-project.github.io/openair/reference/splitByDate.md)
  now returns `mydata` unchanged apart from the new column; previously
  it re-sorted rows, dropped rows with missing dates and altered other
  columns. It also now handles mixed `Date`/`POSIXct` inputs, split
  dates at the end of the data, and `POSIXct` dates in other time zones,
  and errors on unsorted `dates`.

- [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md):

  - Dates not matching `format` now error rather than being misread
    (e.g., `"2003-06"` as 20 March 2006).
  - `end` always includes the whole day when no time is given, including
    for `Date`s.
  - Invalid `month`, `hour` or `day` values, `hour` with `Date` data,
    and multiple `start`/`end` values now give clear errors.

- [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md)
  gives a clear error for more than one `type`, and
  [`polarCluster()`](https://openair-project.github.io/openair/reference/polarCluster.md)
  checks `key.position` before clustering.

- All plotting functions give a clear error when there is nothing to
  plot (no rows, or a variable with only missing values).

- Plot labels are handled consistently: legend titles can be overridden
  with
  [`ggplot2::labs()`](https://ggplot2.tidyverse.org/reference/labs.html),
  any default label can be removed with `NULL`, and `auto.text` applies
  to all labels. Unused titles no longer leave blank space.
  [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
  and
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  now respect `xlab`,
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  captions show the confidence interval correctly, and
  [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md)
  passes all label arguments to
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md).

- Refined the built-in `theme`s: clearer hierarchy and spacing for
  titles, subtitles and captions; right-aligned captions in `"modern"`,
  `"soft"` and `"print"`; slightly smaller axis and strip text in
  `"default"` and `"dark"`. Fixed settings being lost, e.g., `fontsize`
  turning text black in `"dark"`, and missing vertical graticules in
  `"print"` maps.

- [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md)
  and
  [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)
  now squish out-of-range colour values to the ends of the scale rather
  than treating them as missing, like
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md).

- [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)
  respects `key.title` for all methods.

- [`conditionalEval()`](https://openair-project.github.io/openair/reference/conditionalEval.md)
  uses `title`, `subtitle` and `caption` for the whole figure rather
  than repeating the title on each panel.

- [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  with a single panel (e.g., `panels = "hour"`) keeps its title,
  subtitle and caption.

- [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
  and
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  no longer error when `"wd"` is a `pollutant`, and vector-average it
  with `group` (previously 350 and 10 degrees averaged to 180).
  `difference = TRUE` with `"wd"` now gives a clear error.

- [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  and
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md)
  clean wind data consistently with non-default `ws`/`wd` column names;
  previously `rm.neg` had no effect and out-of-range `wd` was kept. This
  may change outputs.

- Methods for openair objects:

  - [`print()`](https://rdrr.io/r/base/print.html) returns the object
    invisibly and writes to standard output (so it works with
    [`capture.output()`](https://rdrr.io/r/utils/capture.output.html), R
    Markdown and Quarto), with a more compact description. Long calls
    now display correctly, also in `results()`.
  - [`head()`](https://rdrr.io/r/utils/head.html),
    [`tail()`](https://rdrr.io/r/utils/head.html) and
    [`summary()`](https://rdrr.io/r/base/summary.html) return their
    results without printing, and warn about (rather than error on)
    missing `subset`s.

- Percentile labels now use the correct ordinal suffix for every value:
  [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  and
  [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md)
  previously gave, e.g., “11st”, “12nd” and “13rd”, and
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
  gave, e.g., “1th” and “2th”.

- [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
  no longer errors when two variables have no data at the same times (or
  too few to correlate). The pair is now shown as a circle filled with
  the new `col.na` argument (default `"grey"`, or black with
  `theme = "dark"`), with no annotation, and is treated as uncorrelated
  when clustering.

- [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
  annotations are now drawn once per cell. Previously each label was
  drawn many times over and relied on `check_overlap` to hide the
  copies, which could also hide genuine labels (e.g., some cells had no
  label when some correlations were missing).

- [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
  no longer draws gridlines behind the ellipses. They were meant to be
  removed already, but the openair themes’ own gridline settings took
  precedence.

- [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  fixes:

  - `cex.date` now sets the size of the day-of-month labels. Previously
    it was ignored and `cex.lim` was used instead.
  - A month that starts on the first day of the week (e.g., a Saturday
    with the default `w.shift = 0`) no longer has a whole row of the
    previous month’s dates above it.
  - When `year` isn’t given and the data cover several years, the
    earliest year is now selected, rather than the year of the first row
    (which differed for unsorted data). Missing dates no longer count as
    a separate year.
  - `w.shift` must now be a whole number; values like `1.5` previously
    gave a garbled calendar and a stream of warnings.
  - `percentile` now defaults to `95`, so `statistic = "percentile"`
    works without also setting `percentile`.
  - Setting `annotate` alongside `windflow` now warns that the labels
    can’t be shown, rather than silently dropping them.
  - The `type` documentation now correctly describes the layout: a
    single `type` forms the columns, and `c("month", type)` makes the
    months the columns.
  - With `statistic = "percentile"`, the default key title now reads,
    e.g., “95th percentile o3” rather than “percentile o3”.
  - The returned `data` no longer includes the unused `dateColour`
    column.
  - `remove.empty = FALSE` now shows every month of each year, as
    intended. Previously, months before the first data or after the last
    were never shown, e.g., data from March to October gave no January,
    February, November or December panels.

## openair 3.2.0

CRAN release: 2026-11-19

### Dependency Changes

- [MASS](http://www.stats.ox.ac.uk/pub/MASS4/) (only used for one
  statistic type in
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md))
  and [readr](https://readr.tidyverse.org) (only used for the
  discontinued European data in
  [`importEurope()`](https://openair-project.github.io/openair/reference/importEurope.md)
  and `importMeta(source = "europe")`) have been moved to Suggests.

- [openair](https://openair-project.github.io/openair/) now requires
  [legendry](https://teunbrand.github.io/legendry/) version 0.3.0 or
  later for features which use it (e.g., `corPlot(dendrogram = TRUE)`).

### Breaking Changes

- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  and its wrappers
  ([`importAURN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importAQE()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importSAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importWAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importNI()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  and
  [`importLocal()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md))
  no longer have default `site` and `year` arguments, which previously
  silently imported data for an arbitrary site and year. `year` must now
  always be provided, and `site` must be provided unless `data_type` is
  `"annual"`, `"monthly"` or `"daqi"`, in which case omitting it imports
  all sites. Similarly,
  [`importImperial()`](https://openair-project.github.io/openair/reference/importImperial.md),
  [`importKCL()`](https://openair-project.github.io/openair/reference/importImperial.md)
  and
  [`importEurope()`](https://openair-project.github.io/openair/reference/importEurope.md)
  now require both `site` and `year` to be provided.

- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  and its wrappers (e.g.,
  [`importAURN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md))
  are stricter about some inputs and outputs:

  - `pollutant` now matches pollutants exactly when `data_type` is
    `"annual"`, `"monthly"` or `"daqi"`, consistent with other
    `data_type`s. Previously, partial matching meant that, e.g.,
    `pollutant = "no"` also returned NO2 and NOx. Capture rates, derived
    statistics (e.g., `"o3.daily.max.8hour"`) and gravimetric PM
    measurements are still returned alongside their pollutant.

  - An unrecognised `data_type` now raises an error rather than a
    warning and silently importing hourly data instead.

  - The `source` column is now always a character vector; previously it
    was a factor when `source` was guessed.

- Wind direction data in tibbles (e.g., `mydata` or data from
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md))
  are now checked and cleaned consistently with `data.frame` inputs.
  Previously, `wd` values outside 0-360 were not removed and, where
  relevant, calms were not removed and `wd` was not rounded for tibble
  inputs. This may change outputs for some functions.

- [`kzFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  and
  [`kzaFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  now use `k = 3` for the `m = 8761` window by default (previously
  `k = 5`), which will change the default outputs of both functions. See
  New Features for more on `k`.

- [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  factor levels for `"weekend"`, `"dst"` and `"daylight"` now always use
  a consistent order (e.g., `"DST"` before `"Non-DST"`, `"daylight"`
  before `"nighttime"`), which may change panel and legend ordering.

- `key.columns` now defaults to `NULL` in most functions, which will use
  [ggplot2](https://ggplot2.tidyverse.org)’s logic for the number of
  columns. This may change legend layouts.

### New Features

- Added
  [`distPlot()`](https://openair-project.github.io/openair/reference/distPlot.md),
  which examines the ‘shape’ of the distribution of numeric data using
  histograms, frequency polygons, density plots or empirical cumulative
  distribution functions.

- All plots gain the `theme` argument to provide a convenient way to set
  non-data plot aesthetic features, such as gridlines and fonts. The
  following options are provided:

  - `"default"`: the default
    [openair](https://openair-project.github.io/openair/) theme.

  - `"dark"`: a dark-background variant of the default theme for
    presentations and low-light viewing.

  - `"modern"`: a minimalist, dashboard-style theme with reduced clutter
    and horizontal grid emphasis.

  - `"soft"`: a low-contrast, publication-focused theme with warm tones
    and gently muted colours for reports and dense plots.

  - `"print"`: a greyscale-first theme optimised for black-and-white
    output, with stronger structural elements for improved readability
    when printed.

  - Any
    [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
    object, which will be used to modify the `"default"` theme.

- [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  refinements:

  - Gains the `label`, `label_size` and `label_colo(u)r` arguments.
    These options require the
    [legendry](https://teunbrand.github.io/legendry/) package and add
    direct labels to the reference lines on the opposite side to the
    numeric axes.

  - Gains the `method` argument, which defaults to `"line"` to use the
    current behaviour but can now also be `"band"` to draw shaded
    regions rather than single lines. See
    [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
    for more details.

- [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
  gains the `ref.y` argument.

- `scatterPlot(linear = TRUE)` now returns the fitted linear model
  coefficients in a new `fit` component (e.g., `output$fit`), with one
  row per panel and `group`. This includes the intercept, slope, their
  standard errors, R² and the number of observations used
  ([\#454](https://github.com/openair-project/openair/issues/454)).

- `key.rows` has been added alongside `key.columns` (which now defaults
  to `NULL`; see Breaking Changes).
  [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md),
  [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md),
  [`percentileRose()`](https://openair-project.github.io/openair/reference/percentileRose.md),
  [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md),
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md),
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md),
  [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  and
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  gain both arguments, which apply when their legend shows binned
  values.

- [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  gains the `step` argument, which creates a “stairstep” plot instead of
  a traditional line chart. This is likely most useful for low
  resolution or ‘multi-day’ (e.g., diffusion tube) data.

- `date.breaks` in functions like
  [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  can now take a character string, in line with the `date_breaks`
  argument of functions like
  [`ggplot2::scale_x_datetime()`](https://ggplot2.tidyverse.org/reference/scale_date.html).
  It may also take `NULL`, which will use
  [ggplot2](https://ggplot2.tidyverse.org) defaults.

- [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  now uses a diverging blue-white-red palette by default when comparing
  two sets of met data with `ws2` and `wd2`.

- The `"gaf.seq"` palette in
  [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
  has been updated to reflect the latest guidance from the UK Government
  Analysis Function.

- [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
  can now filter by site code, site name, site type, pollutants
  measured, and the distance from a given coordinate.

- [`kzFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  and
  [`kzaFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  now accept a vector for `k`, allowing a different number of iterations
  to be set for each `m` window size (a single value is still recycled
  across all `m`).

- `cutData(type = "daylight")` (and therefore any use of
  `type = "daylight"` and/or `group = "daylight"`) now warns if
  `latitude` and/or `longitude` are not also provided.

- Numeric inputs (e.g., `pollutant`, `ws`, `wd`, `obs` and `mod`) are
  now checked consistently across
  [openair](https://openair-project.github.io/openair/). Numbers stored
  as text or factors are converted with a warning, and anything that
  can’t be converted to numbers, such as dates or site names, raises an
  informative error. Previously, most functions failed with an unhelpful
  error, produced an empty plot, or (for
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md),
  [`pollutionRose()`](https://openair-project.github.io/openair/reference/pollutionRose.md)
  and
  [`TaylorDiagram()`](https://openair-project.github.io/openair/reference/TaylorDiagram.md))
  silently converted these values to `NA`. This applies to all plotting
  functions that take numeric variables, as well as
  [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md),
  [`binData()`](https://openair-project.github.io/openair/reference/bootMeans.md),
  [`bootMeanDF()`](https://openair-project.github.io/openair/reference/bootMeans.md),
  [`calcPercentile()`](https://openair-project.github.io/openair/reference/calcPercentile.md),
  [`GaussianSmooth()`](https://openair-project.github.io/openair/reference/GaussianSmooth.md),
  [`kzFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md),
  [`kzaFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md),
  [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md),
  [`rollingMean()`](https://openair-project.github.io/openair/reference/rollingMean.md),
  [`rollingQuantile()`](https://openair-project.github.io/openair/reference/rollingQuantile.md),
  [`runRegression()`](https://openair-project.github.io/openair/reference/runRegression.md),
  [`selectRunning()`](https://openair-project.github.io/openair/reference/selectRunning.md)
  and
  [`WhittakerSmooth()`](https://openair-project.github.io/openair/reference/WhittakerSmooth.md).

- The number of `type` values is now checked consistently across all
  plotting functions, with a single informative error if too many are
  provided. Previously,
  [`percentileRose()`](https://openair-project.github.io/openair/reference/percentileRose.md),
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md),
  [`pollutionRose()`](https://openair-project.github.io/openair/reference/pollutionRose.md),
  [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md),
  [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md),
  [`TaylorDiagram()`](https://openair-project.github.io/openair/reference/TaylorDiagram.md),
  [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md),
  [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md),
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md),
  [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md)
  and
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  silently accepted three or more `type`s and produced overplotted
  panels, as only the first two were used for faceting.
  [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  now errors rather than warning and dropping any `type`s beyond the
  first two, and
  [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
  no longer incorrectly says only one `type` is allowed when more than
  two are given.

### Bug Fixes

- Plotting functions (e.g.,
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md))
  now work with ‘grouped’ tibbles created with
  [`dplyr::group_by()`](https://dplyr.tidyverse.org/reference/group_by.html)
  by automatically ungrouping input data.

- `ref.x` and `ref.y` accept plain lists (e.g., `list(h = 10)`) as well
  as
  [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md).
  Plain lists also now default to a solid line, and labels default to
  the line colour.

- ColorBrewer palettes in
  [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
  (and therefore all plotting functions):

  - Qualitative palettes (e.g., `"Set1"`) now use their first colours
    when fewer than three are needed, consistent with
    [ggplot2](https://ggplot2.tidyverse.org). Previously, the first and
    last colours of the full palette were used instead (e.g., red and
    grey rather than red and blue for `"Set1"`).

  - `lightness` and `saturation` are now applied for any number of
    colours. Previously, they were ignored unless more colours were
    requested than the palette contains.

- `calendarPlot(annotate = "value")` now works correctly when `breaks`
  is not `NULL`.

- `corPlot(cluster = FALSE)` no longer raises a missing data error, and
  the `data` object is now constructed correctly.

- [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  fixes:

  - Factor levels no longer depend on the row order of the data.
    Previously, `"monthyear"`, `"quarteryear"`, `"seasonyear"` and
    `"week"` levels were ordered by their first appearance in the data
    rather than chronologically, and `drop = "outside"` could silently
    return `NA` for many rows (e.g., `"monthyear"`) if the data weren’t
    sorted by date.

  - `"seasonyear"` levels are now always chronological (e.g., winter
    2003, spring 2003, …, winter 2004). Previously, `drop = "outside"`
    and `drop = "none"` placed winter after autumn within each year.

  - A numeric `type` column containing a single unique value now
    produces a single level, rather than several meaningless intervals.

  - Numeric `type` columns are now always given the correct interval
    labels. Previously, if a quantile interval contained no data (e.g.,
    with sparse or highly discrete data), the labels of all following
    intervals were shifted onto the wrong values.

- [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
  fixes:

  - Any network whose metadata cannot be imported (e.g., if its server
    is temporarily unavailable) is now skipped with a warning rather
    than causing
    [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
    to fail completely; it only errors if no metadata can be imported at
    all. This also means that
    [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
    can still guess the `source` of sites when another network is
    unavailable.

  - `end_date` is no longer returned as a character column if `year` is
    not given, and the `start_year` and `end_year` columns are no longer
    returned if it is.

- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  and its wrappers (e.g.,
  [`importAURN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md))
  are more robust to user input:

  - `pollutant` is now genuinely case-insensitive for all `data_type`s;
    previously, e.g., `pollutant = "NO2"` silently returned no pollutant
    data for hourly data.

  - `source` is now case-insensitive, accepts the same aliases as
    [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md),
    and raises an informative error if an unknown network is provided
    rather than failing silently.

  - `data_type` is now case-insensitive.

  - `ratified = TRUE` now correctly flags data for sites which are part
    of multiple networks (e.g., both the AURN and SAQN) when they are
    imported from more than one `source`.

  - `ratified = TRUE` no longer errors when importing data from locally
    managed networks, which have no ratification information. A warning
    is now raised and their `qc` values are `NA`.

- `kzFilter(components = TRUE)` and `kzaFilter(components = TRUE)` now
  return components when a single `m` is provided. Previously, they were
  silently omitted.

- [`percentileRose()`](https://openair-project.github.io/openair/reference/percentileRose.md)
  fixes:

  - The north (0/360°) segment no longer disappears in some renderers.
    Previously, each shaded area wrapped slightly more than a full
    circle, overlapping itself at north, which renderers using the
    “even-odd” fill rule drew as a gap.

  - Wind directions with no data in a given panel are now shown as gaps
    when `type` is used. Previously, only one panel received the empty
    directions and the others were shaded straight across them.

- [`polarCluster()`](https://openair-project.github.io/openair/reference/polarCluster.md)
  once again clusters using only the polar plot surface, restoring the
  results of previous versions. Previously, other columns of the
  prediction grid were also used for clustering.

- `polarPlot(upper = )` once again limits the radial axis to `upper`.
  Previously, the axis always extended to the maximum of `x`.

- [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md)
  now interprets `start` and `end` in the time zone of `mydata$date`
  rather than UTC.

- [`selectRunning()`](https://openair-project.github.io/openair/reference/selectRunning.md)
  no longer silently returns incorrect results when `pollutant` contains
  numbers stored as text. Previously, these were compared alphabetically
  against `threshold` (e.g., `"99"` was treated as greater than `500`).

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  no longer reports duplicate dates when `start.date` and `end.date` are
  already in `mydata`.

- [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  fixes:

  - `group` no longer errors if `avg.time = "default"` and `group` is a
    ‘date’ option (e.g., `"season"`).

  - `windflow = TRUE` no longer duplicates rows when `ws` or `wd` is a
    `pollutant` and `type` or `group` is also used.

- [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  and
  [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
  fixes:

  - `type = "wd"` now uses the compass facet layout, consistent with
    other [openair](https://openair-project.github.io/openair/) plotting
    functions. Previously, a standard wrapped facet layout was used.

  - A caption referencing an irrelevant confidence interval is no longer
    added when `ci = FALSE`.

  - [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
    overall titles, subtitles and captions are now centred by default,
    in line with all other
    [openair](https://openair-project.github.io/openair/) plotting
    functions.

- [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md)
  now returns its plot as well as its data and the function call.

- `trajLevel(statistic = "pscf", smooth = TRUE)` no longer raises an
  error.

- [`WhittakerSmooth()`](https://openair-project.github.io/openair/reference/WhittakerSmooth.md)
  now handles data with leading or trailing `NA` values, or which are
  entirely `NA`.

## openair 3.1.0

CRAN release: 2026-05-20

### Dependency Changes

- [openair](https://openair-project.github.io/openair/) now suggests
  [rnaturalearth](https://docs.ropensci.org/rnaturalearth/) over
  [rnaturalearthdata](https://docs.ropensci.org/rnaturalearthdata/).
  [rnaturalearthdata](https://docs.ropensci.org/rnaturalearthdata/) is
  still required for a medium map resolution and `{rnaturalearthhires}`
  for a high map resolution, but these are now managed by
  [rnaturalearth](https://docs.ropensci.org/rnaturalearth/) directly.

### Breaking Changes

- `strip.position`, `x.relation`, and `y.relation` are now no longer
  function-level arguments and are handled via `...`.

- The `labels` argument (as paired with `breaks`) is deprecated. If
  passed through `...` it will be automatically mapped to its new place
  in the
  [`breakOpts()`](https://openair-project.github.io/openair/reference/breakOpts.md)
  function.

### New Features

- Refinements to how parameters are passed via `...` to plotting
  functions:

  - Graphical parameters are now defined using `ggplot2` conventions
    (e.g., `shape` over `pch`).

  - `base`/`lattice` paramters are automatically remapped to their
    `ggplot2` equivalent with a warning.

  - `nrow` and `ncol` can now be provided to control facet layout. As
    above, `layout` is automatically unpacked into `ncol` and `nrow`
    with a warning.

  - `scales` can now be provided to control facet scale restrictions. As
    above, `x.relation` and `y.relation` are automatically combined into
    `scales` with a warning.

  - `space`, `axes`, `axis.labels`, `strip.position` and `switch` are
    now passed to
    [`ggplot2::facet_wrap()`](https://ggplot2.tidyverse.org/reference/facet_wrap.html)
    or
    [`ggplot2::facet_grid()`](https://ggplot2.tidyverse.org/reference/facet_grid.html).

  - `title`, `subtitle`, `tag`, and `caption` can be used throughout
    `openair` (`title` replacing `main` and `caption` replacing `sub`).
    All are passed through
    [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
    if `auto.text = TRUE`.

  - `lineend`, `linejoin` and `linemitre` tweak the appearance of line
    plots; see
    [`ggplot2::geom_line()`](https://ggplot2.tidyverse.org/reference/geom_path.html)
    for more information.

- Additional interactions between `...` parameters and various plots:

  - [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
    now takes `shape` to add markers to the line chart. This can be a
    vector to vary with pollutant/group.

  - [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md)
    now takes `linewidth` and `linetype` to control `border` style.

  - [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md)
    now takes `linewidth`, `linetype`, `shape` and `alpha`.

  - [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
    now takes `linetype`, `linewidth`, `shape` and `size`. These can be
    vectors to vary based on pollutant. The linewidth of the data will
    always be half of that of the model.

- Refinements to how `ref.x` and `ref.y` behave throughout
  [openair](https://openair-project.github.io/openair/):

  - `ref.x` and `ref.y` can now take a vector rather than a list, which
    will just use those values as the x/y intercept with default
    graphical parameters.

  - `ref.x` and `ref.y` have been added to
    [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md)
    and
    [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md).

  - `ref.x` and `ref.y` can now take
    [ggplot2](https://ggplot2.tidyverse.org)-style parameters
    (`intercept`, `alpha`, `colour`, `linetype`, `linewidth`). The old
    parameter names (`h`/`v`, `cols`, `lty` and `lwd`) are automatically
    remapped so still work.

  - The non-intercept arguments passed to `ref.x` and `ref.y` (e.g.,
    `alpha`) are now automatically recycled to the length of
    `intercept`, similar to how `...` parameters are recycled.

  - Added
    [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
    to help construct values for `ref.x` and `ref.y`, similar to
    [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md).

- Refinements to how `breaks` are implemented in functions like
  [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md):

  - If `breaks` doesn’t cover the full range of the data being binned,
    the maximum and minimum `breaks` will be overwritten so that it
    does.

  - If `breaks` is of length `1`, the colour range will be split into
    `breaks` categories, defaulting to using the same logic as running
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    on a numeric column.

  - `breaks` can now take a named list, defined using the new
    [`breakOpts()`](https://openair-project.github.io/openair/reference/breakOpts.md)
    function. Most significantly, this allows for the method of binning
    to change for single-value `breaks` (quantiles, equal range bins,
    user-defined bin widths, approximate ‘pretty’ breaks and wind
    direction binning at time of writing).

  - [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md),
    [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md),
    [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
    and
    [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
    have gained `breaks`.

  - `labels` is no longer a top-level argument and can be defined by
    passing a list to `breaks`. `labels` given to `...` will be
    converted with a warning.

- All functions which take `breaks` also now contain the `trans`
  argument to perform scale transforms on continuous colour scales. This
  can take `FALSE` (no scale transform), `TRUE` (an appropriate default
  transform - usually `"log10"`), or a
  [scales](https://scales.r-lib.org) transform object (or string
  shorthand).

- Refinements to colours in
  [openair](https://openair-project.github.io/openair/):

  - [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
    gains `direction`, `alpha`, `begin`, `end`, `lightness` and
    `saturation` for better control over colour palettes.

  - Added
    [`colourOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md).
    Any `cols` argument in
    [openair](https://openair-project.github.io/openair/) can now take
    the
    [`colourOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md)
    function, which tells each plotting function how to use the new
    [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
    arguments.

  - Added
    [`openSchemes()`](https://openair-project.github.io/openair/reference/openSchemes.md)
    which returns a table of available colour palettes.

  - New palettes:

    - Completed the set of “viridis” palettes with `"rocket"` and
      `"mako"`.

    - Added additional palettes by Paul Tol; `"tol.highcontrast"`,
      `"tol.vibrant"`, `"tol.mediumcontrast"`, `"tol.pale"` and
      `"tol.dark"`.

    - Added various palettes based on the work of Fabio Crameri - see
      [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
      for more details.

  - Added
    [`openColors()`](https://openair-project.github.io/openair/reference/openColours.md)
    and
    [`colorOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md)
    which are synonymous with their British English equivalents
    [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
    and
    [`colourOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md).

- New Kolmogorov-Zurbenko (KZ) Filter functions
  [`kzFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  and
  [`kzaFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md).
  These functions significantly enhance the capability of
  [openair](https://openair-project.github.io/openair/) by allowing
  different time components to be separated and analysed separately. The
  [`kzFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  function is considered a good default for a wide range of problems
  whereas the
  [`kzaFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  function is the adaptive version that is well-suited to capturing
  abrupt changes, e.g., through an intervention. The range of uses of
  the filters will be covered in the
  [openair](https://openair-project.github.io/openair/) book.

- [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md)
  and
  [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
  now use a more straightforward way to input missing data when
  `deseason = TRUE` and missing monthly data are present based on
  monthly linear regression by month. The user is alerted to the
  imputation and the monthly plot shows the imputed data as a filled
  grey circle.

- [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
  will now use `loess` when it has insufficient data to fit a GAM.

- [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  gains the `wd.res` argument, which can take one of `4`, `8`, or `16`,
  defaulting to `8`. `4` cuts the data into North, East, South and West.
  `16` cuts the data into N, NNE, NE, ENE, etc. All plotting function’s
  `type` argument now responds to this, showing only four panels when
  `wd.res = 4` and a 5x5 grid of sixteen panels when `wd.res = 16`.

- [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md)
  and
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  regain the `map.res` argument. This is passed to
  [`rnaturalearth::ne_countries()`](https://docs.ropensci.org/rnaturalearth/reference/ne_countries.html)
  so can take three different resolutions.

- [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
  will now annotate the identity of the radial axis as a caption, if
  `annotate = TRUE`.

- `ws` and/or `wd` have been added to
  [`percentileRose()`](https://openair-project.github.io/openair/reference/percentileRose.md),
  [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md),
  [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md)
  and
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md)
  in line with
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md).

- `angle.scale` has been added to
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md)
  in line with all other polar coordinate plots.

- The default `key.position` of
  [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
  is now `"right"`.

- [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  has gained the `key.title` argument.

### Bug Fixes

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  now has a more robust approach to multi-period averaging time such as
  “3 day”. Bin boundaries are at fixed periods of time, which should
  ensure consistency across data sets that start at different times.
  This also means there is less need to use the argument `start.date`
  unless there is a need to extend the start date of the data for some
  reason e.g. to the beginning of a year. THis change may result in
  slight differences in returned output but should not affect periods
  such as “day”, “hour” and “month”.

- [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  will no longer duplicate `windflow` arrows when `type != "default"`.

- [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  now supports `type = "wd"`.

- Fix intercept calculation in
  [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md).
  Updated the intercept formula from `median(y) - slope * median(x)` to
  `median(y - slope * x)`. This resolves a visual bug where trend lines
  (especially annual aggregations with negative slopes) appeared
  horizontally displaced due to inaccurate intercept estimates on sparse
  data. This fix affects the visual display of the trend lines but not
  the calculated slopes or uncertainties.

- [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  is once again tolerant of apostrophes.

- [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  will no longer overwrite the default `range` of functions like
  [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  and
  [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  if `range` is not supplied by the user.

- [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
  will no longer produce a square-shaped surface when
  `exclude.missing = FALSE`.

- `fontsize` is now correctly passed to
  [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md),
  [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md),
  [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md),
  and
  [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md).

- Strings with line breaks (e.g., the result of
  `cutData(type="seasonyear"))`) will no longer error when used for
  facet labels.

- `name.pol` will now correctly map onto the names of `pollutant`s in
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md).

- [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  now respects `cols` when `ws2` and `wd2` are provided.

- `xlim` is now correctly passed to the coordinates of
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md).

## openair 3.0.0

CRAN release: 2026-04-02

### Dependency Changes

- `openair` now depends on R v4.1 and, internally, uses the base R pipe
  (`|>`).

- `openair` now imports `ggplot2` and `scales` and suggests `sf`,
  `geomtextpath`, `legendry` and `rnaturalearthdata`.

- `openair` no longer imports `lattice`, `latticeExtra`, `hexbin` or
  `mapproj` nor suggests `mapdata` or `maps`.

### Breaking Changes

- All plotting functions are now written in `ggplot2`. `lattice`
  specific options and annotations will no longer work, but many can now
  be achieved using
  [`ggplot2::theme()`](https://ggplot2.tidyverse.org/reference/theme.html)
  and
  [`ggplot2::annotate()`](https://ggplot2.tidyverse.org/reference/annotate.html).

- [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md),
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  and
  [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md)
  have had their three projection related arguments removed and replaced
  with a single `crs` argument, which defaults to lat/lng (`4326`).

- As the above three functions no longer call
  [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md),
  [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)
  no longer has the `map` argument.

- `drawOpenKey()` has been removed due to being `lattice`-specific.

- `linearRelation()` and `calcFno2()` have been removed from `openair`
  due to using outdated methodology and assumptions.

- `summaryPlot()` has been removed from `openair`. This function was
  very old and inconsistent with the rest of `openair`. It is planned to
  be replaced in the future with new summary functions.

- `key.header` and `key.footer` have been replaced with a single
  `key.title`. This is due to `ggplot2` not supporting a separate
  “header” and “footer” for guides.

- The `key` argument has been deprecated, as it now only exists to
  overwrite `key.position` when it is `FALSE`. Please use
  `key.position = "none"` going forward.

- Argument names have been standardised throughout `openair`. For
  example, instances of `col` have been replaced with `cols`. This may
  cause some existing code to break, but will ensure each function
  behaves more similarly going into the future.

### New Features

- [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  has been almost completely rewritten. It is now a thin wrapper around
  the new
  [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md),
  which can take any arbitrary `x` value - passed to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md) -
  to use for its x-axis. Furthermore, it has gained the following
  changes:

  - Gained the `panels` argument. This allows for panels other than
    “hour.weekday”, “hour”, “month”, and “weekday” to be represented in
    the plot assembly.

  - When `key` is `FALSE`, no key is shown for any of the four
    [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
    plots. Previously, any value passed to `key` would cause all four
    plots to display a key.

  - (!) BREAKING: The order of `xlab` and `ylim` now matches the order
    of `panels`. `month.last` has also been deprecated; if used and
    `TRUE`, this will override `panels` with a warning. The output names
    `output$data` will now vary based on `panels`, and the `type` column
    will be named `{type}_type` (e.g., “hour_type”).

  - (!) BREAKING: The names of the `plot` and `data` objects returned by
    [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
    are now named after `panels` and have a more consistent structure.

- [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  refinements:

  - `group` can now take a character string, passed to
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    via
    [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).
    This works similarly to `group` in
    [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
    in that it colours traces within the panel, rather than splitting
    them into multiple panels.

  - Gained the `x.relation` argument, allowing for different x ranges on
    different panels.

- [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
  refinements:

  - Gained the `x.relation`, `date.format`, and `key.position`
    arguments, in line with
    [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md).

  - Gained the `progress` argument, passed to
    [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).

  - `avg.time` is also no longer restricted to just three options (any
    [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
    option is permitted), although too fine a time resolution may
    obscure the smooth trend for long running data.

- [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  refinements:

  - Gained the `type` argument. This can take one `type` and creates a
    2D matrix using month & whatever the user has selected.
    `type = "year"` has special handling.

  - Gained the `windflow` argument, which deprecates passing `"ws"` or
    `"wd"` to `annotate`.

  - Gained the `percentile` argument, passed on to
    [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).

  - Gained the `show.year` argument, defaulting to `TRUE`. When `FALSE`
    and only one year of data is given, the strip titles will only read,
    e.g., “January” instead of “January-2000”. This can create cleaner
    plots, as well as being useful for certain edge cases (e.g., if the
    calendarPlot is showing day-of-year averages over multiple years).

  - When `statistic == "min"` and `annotation %in% c("ws", "wd")`, the
    ws/wd returned will correspond to the minimum daily pollutant,
    rather than the minimum daily ws/wd.

- [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md)
  refinements:

  - `proportion` is now treated more like `type` internally. For a user,
    this means it can now be passed `"default"` to avoid any
    conditioning and create a regular period average barchart.

  - `sub` can now be defined via `...`; set `sub = NA` to remove the
    text annotation which appears by default at the bottom of a
    [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md)
    plot.

  - Gained the `key` argument to remove a legend.

  - `"season"` is now a permitted `avg.time` option in
    [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md),
    better aligning it with the options in
    [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).

  - `...` is now correctly passed to
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    when using `type`/`proportion`.

- [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
  refinements:

  - Added the `annotate` argument which can change the correlation
    annotation to a p-value marker or stars, or remove it entirely.

  - Added two new arguments `triangle` and `diagonal` for controlling
    the plot appearance.

  - Added arguments `key` and `key.title` for adding and refining a plot
    legend.

- [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  refinements:

  - (!) BREAKING: `type` now defaults to `"default"`, in line with other
    `openair` functions.

  - Added `windflow` and `min.bin` arguments, in line with similar
    functions.

  - Two `type` values are now supported.

- [`TaylorDiagram()`](https://openair-project.github.io/openair/reference/TaylorDiagram.md)
  refinements:

  - Added the `pos.cor` argument which controls whether the negative
    correlation quadrant is shown.

- New function
  [`WhittakerSmooth()`](https://openair-project.github.io/openair/reference/WhittakerSmooth.md)
  to do Whittaker-Eilers Smoothing. This is a fast and general smoothing
  technique, well-suited to a wide range of problems. The function can
  be used to flexibly smooth and interpolate missing data. Additionally,
  the function can flexibly define a baseline (and hence increment) for
  a time series.

- New function
  [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  which can be passed to the `windflow` argument of various `openair`
  functions to thoroughly customise the “windflow” arrows.

- All `openair` plotting functions have gained `strip.position` to
  control the placement of the facet strip.

- [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md)
  and
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  have gained the `grid.nx` and `grid.ny` arguments which can be used to
  control the number of ticks on the coordinate grid, or remove it
  altogether.

- [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  now contains the `drop` argument. This allows for greater control over
  factor levels for appended columns. For example, consider a situation
  in which `data` only contains dates in March and May and
  `type = "month"` is used:

  - `drop = "empty"` will ensure the resulting vector only has factor
    levels `"March"` and `"May"`.

  - `drop = "none"` will ensure the vector has all twelve months
    (January, February, March, etc.).

  - `drop = "outside"` will retain ‘inclusive’ factor levels within the
    range of the data - in this case `"March"`, `"April"`, and `"May"`.

  - `drop = "default"` is the existing
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    behaviour - in the case of `type = "month"`, it is equivalent to
    `drop = "empty"`.

- [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  also gains the `"quarter"` and `"quarteryear"`/`"yearquarter"` `type`
  options. These split a year cleanly into quarters, as an alternative
  to `"season"` and `"seasonyear"`/`"yearseason"`. While seasons better
  align with meteorology, quarters more cleanly fit into a single
  calendar year and may better align with other relevant periods (e.g.,
  reporting schedules, ratification calendars, economic activity, etc.).

- `is.axis` now has an effect on `weekday`, `season`, `seasonyear` and
  `monthyear`.

- [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  now converts `air_temp` (a common `worldmet` variable) into
  `"temperature"`.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  is much faster with the bulk of the calculations made using C++.

- [`runRegression()`](https://openair-project.github.io/openair/reference/runRegression.md)
  is now much faster with a new algorithm.

### Bug Fixes

- [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  now allows duplicate dates when `time.avg` is used. The user will
  still receive a warning from
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md),
  which is used internally, but the plot will still be created.

- The `windflow` argument of
  [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  now works when `"ws"` and/or `"wd"` are in `pollutant`.

- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  now closes its [`url()`](https://rdrr.io/r/base/connections.html)
  connections and generally fails more gracefully when
  `data_type %in% c("annual", "monthly", "daqi")`. This was already the
  case for other data types.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  will no longer leave `Uu` and `Vv` columns behind when
  `statistic = "data.cap"`.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  now correctly passes `...` to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md).

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  now properly calculates wind speed and direction when
  `vector.ws = TRUE`.

- [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md)
  now correctly handles the `end` date if supplied when in a date format
  (i.e., dd/mm/yyyy) and selects all hours in that day if present.

## openair 2.19.0

CRAN release: 2025-08-28

### Deprecations

[`importEurope()`](https://openair-project.github.io/openair/reference/importEurope.md)
relies on the same back-end database as the `saqgetr` package
(<https://github.com/skgrange/saqgetr>), which was retired in February
2024.
[`importEurope()`](https://openair-project.github.io/openair/reference/importEurope.md)
will now warn users of this, and outright error if `year >= 2025`. Users
are instead encouraged to use the EEA Air Quality Download Service
<https://eeadmz1-downloads-webapp.azurewebsites.net> to obtain European
data for the time being. An R package,
<https://github.com/openair-project/euroaq>, has been developed to
facilitate its use.

### New Features

#### Data Access

- The `source` argument of
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  now defaults to `NULL`. This option allows the function to assign the
  `source` of each `site` itself, with some caveats:

  - Ambiguous codes (e.g., `"AD1"`, which corresponds to a SAQN and
    locally managed site) will preferentially import from the national
    networks (AURN, then AQE/SAQN/WAQN/NIAQN) over locally-managed
    networks. To override this users should manually define `source`.

  - Incorrect codes not found in
    [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
    will error if
    [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
    is left to assign the `source`.

  - When `data_type` is one of the aggregate types (e.g., `"annual"`)
    and a `site` isn’t defined, a `source` must be provided.

  - It is likely *slightly* slower for the function to assign `source`
    itself than for users to specify it themselves.

- The specific metadata columns appended when `importUKAQ(meta = TRUE)`
  can now be controlled using the `meta_columns` argument. For example,
  setting `meta_columns` to `c("zone", "agglomeration")` will append the
  zone/agglomeration information instead of the default site
  type/latitude/longitude.

- DAQI information imported using `importUKAQ(data_type = "daqi")` will
  be returned with the relevant DAQI band appended as an additional
  factor column; either “Low” (1-3), “Moderate” (4-6), “High” (7-9), or
  “Very High” (10). See <https://uk-air.defra.gov.uk/air-pollution/daqi>
  for more information.

- [`importImperial()`](https://openair-project.github.io/openair/reference/importImperial.md)
  has been added, superseding
  [`importKCL()`](https://openair-project.github.io/openair/reference/importImperial.md).
  They are functionally identical, but reflect that londonair is now
  managed by Imperial College London. Function arguments have been
  renamed in
  [`importImperial()`](https://openair-project.github.io/openair/reference/importImperial.md)
  to better match
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md).

#### Utility Functions

- [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  gained numerous new features:

  - Added the `names` argument to specify the name of the appended
    columns. For example, `cutData(mydata, "wd", names = c("windDir"))`
    will append a column named “windDir”.

  - Added the `suffix` argument as an alternative to `names`. If a new
    column would otherwise overwrite an existing column, `suffix` will
    be appended. For example,
    `cutData(mydata, c("nox", "o3"), suffix = "_cuts")` would append
    `nox_cuts` and `o3_cuts` columns.

  - [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    is now less destructive and better cleans up after itself. For
    example, when `type = "yearseason"`, it will no longer leave ‘year’
    and ‘season’ columns behind, or overwrite existing ‘year’ and
    ‘season’ columns.

  - [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
    will now give an informative error message if the user provides a
    `type` which is in neither an in-built option nor a column in their
    dataframe.

- [`calcPercentile()`](https://openair-project.github.io/openair/reference/calcPercentile.md)
  gained the following arguments:

  - Added the `type` argument, in line with
    [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).

  - Added the `prefix` argument to control the naming of the returned
    columns.

- [`binData()`](https://openair-project.github.io/openair/reference/bootMeans.md)
  gained the following arguments:

  - Added the `type` argument, passed to
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md).

  - Added the `B` and `conf.int` arguments, passed to
    [`bootMeanDF()`](https://openair-project.github.io/openair/reference/bootMeans.md).

- [`selectRunning()`](https://openair-project.github.io/openair/reference/selectRunning.md)
  gained the following arguments:

  - Added the `type` argument, passed to
    [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md).

  - Added the `name` argument, which changes the name of the new column
    appended by the function.

  - Added the `mode` argument, which allows
    [`selectRunning()`](https://openair-project.github.io/openair/reference/selectRunning.md)
    to filter the dataset rather than append a column.

- [`rollingMean()`](https://openair-project.github.io/openair/reference/rollingMean.md)
  has gained the `type` argument. This will likely be of most use for
  distinguishing between - and calculating separate statistics for -
  different monitoring stations within the same data frame.

- [`splitByDate()`](https://openair-project.github.io/openair/reference/splitByDate.md)
  can now more consistently take `Date` / `POSIXct` inputs as well as
  characters, and provides more flexibility over inputs with a new
  `format` argument.

- [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md)
  gained the `progress` argument, in line with
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).

- Many ‘data utility’ functions will now either warn or error if
  duplicate dates are detected, which is suggestive of a mix of either
  sites or averaging times within the same dataframe. The following
  functions have new behaviour:

  - [`selectRunning()`](https://openair-project.github.io/openair/reference/selectRunning.md)
    and
    [`rollingMean()`](https://openair-project.github.io/openair/reference/rollingMean.md)
    will error (duplicate dates break the logic of ‘rolling window’
    functions).

  - [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md)
    will also error, as it relies on
    [`rollingMean()`](https://openair-project.github.io/openair/reference/rollingMean.md).

  - [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
    will warn the user but proceed with calculations, as averaging
    across different sites may be a legitimate action.

  - Functions which rely on
    [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
    will also warn but not error (notably
    [`calcPercentile()`](https://openair-project.github.io/openair/reference/calcPercentile.md)
    but also many plotting functions with `avg.time` arguments).

#### Plotting Functions

- Added new features for
  [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md):

  - Added new qualitative colour palettes: the “tol” family are
    colour-blind friendly palettes based on the work of Paul Tol, and
    “tableau” and “observable” provide access to the “Tableau10” and
    “Observable10” palettes to aid in consistency with plots made in
    those platforms.

  - When `n` isn’t defined for a qualitative palette (e.g., “Dark2”),
    the full qualitative palette will be returned. Previously this
    errored with the default of `100`.

  - [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
    will now check whether the provided `scheme` is either a known
    scheme name *or* a vector of valid R colours, and provide an
    informative error if this is not the case.

- [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md)
  has gained the `type` argument, and correctly responds to `main` and
  `key.title` via the `...` options.

- [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  has gained new `statistic` types to match
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md),
  including `"mean"`, `"median"`, `"min"`, `"max"`, `"sd"`, `"sum"`,
  `"frequency"` and `"percentile"`.

- [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  will now automatically generate appropriate `labels` if `breaks` are
  provided. The `labels` argument can still be used to provide custom
  labels per break.

- The `formula.label` argument of
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
  will now control whether concentration information is printed when
  `statistic = "cpf"`.

- Added `calm.thresh` as an option to
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md).
  This change allows users to set a non-zero wind speed threshold that
  is considered as calm.

- Added the `map.lwd`, `map.lty` and `map.border` arguments to
  [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md),
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  and
  [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md)
  for greater control over the ‘basemap’ of each plot.

### Bug fixes

- Fixed repeated day number in
  [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  when `statistic = max`.

- Fixed `annotate = FALSE` in
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  where axes and labels were not shown

- Fixed an issue wherein
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  would drop sites if importing from `local` sites *and* another
  network.

- [`polarCluster()`](https://openair-project.github.io/openair/reference/polarCluster.md)
  will no longer error with multiple `pollutant`s and a single
  `n.clusters`.

- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  will correctly append site meta data when `meta = TRUE`, `source` is a
  length greater than 1, and a single site is repeated in more than one
  source (e.g.,
  `importUKAQ(source = c("waqn", "aurn"), data_type = "daqi", year = 2024L))`)

- [`calcPercentile()`](https://openair-project.github.io/openair/reference/calcPercentile.md)
  will now correctly pass its arguments (e.g., `date.start`) to
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  will now more consistently return `NA` values rather than `NaN` or
  `Inf` when all values are `NA`. This specifically affects the `"mean"`
  and `"min"` statistics.

- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  will now correctly label a measurement as ratified when it is on the
  day of `ratified_to`. i.e., if a site is ratified to `2020/01/01`, the
  measurement at `2020/01/01 23:00` will now be labelled as ratified.

- Fixed
  [`importImperial()`](https://openair-project.github.io/openair/reference/importImperial.md)
  URLs.

## openair 2.18-2

CRAN release: 2024-03-11

### New Features

- add option to
  [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
  to carry through “use” option in `cor`.

### Bug fixes

- fix date formatting issue in
  [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md).
- fix wrong formula for Euclidian distances in
  [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md)
  that did not transform coordinates before distance matrix was
  calculated. Thanks to Dan Jaffe.
- “15_min” can once again be used as a `data_type` in the
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  family.
- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  can now be used to import annual, monthly, and DAQI statistics for
  multiple combinations of `source` and `year`.

## openair 2.18-0

CRAN release: 2023-10-09

### New Features

- added a new
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  function, which supersedes
  [`importAURN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importAQE()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importWAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importSAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
  [`importNI()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  and
  [`importLocal()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md).
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  brings a lot of new functionality to accessing UK air quality data
  through [openair](https://openair-project.github.io/openair/).

  - [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
    has all of the same arguments as the functions it supersedes, as
    well as “source” to define the specific network of interest. The
    “source” argument can either be of length 1 or equal to the length
    of the “site” argument. This means that
    [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
    can import statistics from multiple different networks at once.

  - [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
    allows `ratified = TRUE` and `to_narrow = TRUE` simultaneously. This
    will return a tibble with two columns per observation - “value”
    containing the concentration and “qc” containing `TRUE`/`FALSE`
    which indicates whether the concentration is validated.

  - The AQE, WAQN, SAQN and NI networks now allow for
    `data_type = "daqi"`. At time of writing, only data from 2022 is
    present.

  - the `site` and `pollutant` arguments of
    [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
    are respected when `data_type` is “daqi”, “annual” or “monthly”. The
    default behaviour to return all available statistics has not
    changed.
    ([\#346](https://github.com/openair-project/openair/issues/346))

  - the various arguments which augment import function outputs now
    behave more consistently with one another. For example, `ratified`
    now respects `pollutant` and only returns the “\_qc” columns for the
    pollutants of interest.

  - [`importAURN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
    [`importAQE()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
    [`importWAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
    [`importSAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md),
    [`importNI()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
    and
    [`importLocal()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
    are still exported by
    [openair](https://openair-project.github.io/openair/). These are all
    simply wrappers around
    [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
    with forced “source” arguments, and remain for back-compatibility
    and convenience.

  - While
    [`importKCL()`](https://openair-project.github.io/openair/reference/importImperial.md)
    also imports UK air quality data, it is not currently made available
    through
    [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md).
    Users should continue to import KCL data via
    [`importKCL()`](https://openair-project.github.io/openair/reference/importImperial.md)
    for the time being.

- [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
  has gained two new “source” options to assist with the new
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  function:

  - `source = "ukaq"` will return metadata for all of the “UKAQ”
    networks.

  - `source = "all"` will return all available metadata (including KCL
    and Europe).

- new function
  [`runRegression()`](https://openair-project.github.io/openair/reference/runRegression.md)
  for extracting ‘dilution lines’ from air quality and other data.
  Online manual will be updated with principles and examples.

- [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  now automatically creates its own `labels` if `breaks` are specified.
  For example, `c(0, 10, 20)` will create the labels
  `c("0 - 10", "10 - 20")`. `labels` can still be used to override the
  default values.
  ([\#341](https://github.com/openair-project/openair/issues/341))

- Added the `w.abbr.len` argument to
  [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  which controls the length of the weekday abbreviation. This was
  requested to help people using written Chinese, but will be more
  broadly useful (e.g., to use “Mon”, “Tue”, “Wed” in place of “M”, “T”,
  “W”). ([\#101](https://github.com/openair-project/openair/issues/101))

- return tibble from
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).

- add option `panel.gap` to leave space between panels in `timeAverage`
  day-hour plots. Set to 0 for previous behaviour.

- Move regression formula off main plot for
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
  for clarity and label slope as ‘m’.

- Tweak seasonal trend decomposition using STL to allow the seasonal
  amplitude to vary more. Affects
  [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
  and
  [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md).

- Added colours recommended by the UK Government Analysis Function
  (<https://analysisfunction.civilservice.gov.uk/policy-store/data-visualisation-colours-in-charts/>)
  to
  [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md).

- `polarCluster` now prints the cluster contributions and returns a data
  frame of them in the output.

### Bug Fixes

- The order of columns in
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  will remain consistent (metadata, date, pollutants, meteo) regardless
  of whether `hc` is `TRUE` or `FALSE`.

- [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  will now automatically capitalise “no” to “NO”.
  ([\#343](https://github.com/openair-project/openair/issues/343))

- The `year` argument of
  [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
  is now respected when `source = "kcl"` and `"europe"`.

- Several of the directional analysis plot family (e.g.,
  [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md))
  have been refactored to use
  [`is.null()`](https://rdrr.io/r/base/NULL.html) or
  [`is.na()`](https://rdrr.io/r/base/NA.html) over
  [`missing()`](https://rdrr.io/r/base/missing.html). While
  predominantly an internal change, this should be make these functions
  easier to use inside of other functions (e.g.,
  `function(data, breaks = NA) polarFreq(data, breaks = breaks))` will
  now run successfully).

- For `calendarPlot` when annotated with ws or wd arrows, use max ws/wd
  that corresponds to hour of maximum pollutant concentration and not
  simple the max ws/wd for a day.

- `summaryPlot()` no longer forces time zones to be GMT.
  ([\#356](https://github.com/openair-project/openair/issues/356))

## openair 2.17-0

CRAN release: 2023-05-02

### New Features

- add option `meteo` to
  [`importAURN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  family of functions. By default modelled wind speed, direction and
  ambient temperature are returned if available, but not if
  `meteo = FALSE`.

- added a new column to
  [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md),
  “P”, which represents the P-value of the correlation as reported by
  [`cor.test()`](https://rdrr.io/r/stats/cor.test.html).

- update processing of ADMS meteorological (.MOP) files to return
  stability and tidier data.

- refined the output of
  [`pollutionRose()`](https://openair-project.github.io/openair/reference/pollutionRose.md)
  where the `ws2` and `wd2` options are provided; instead of the
  misleading N/E/S/W, the markers become 0, +90, +/-180, -90.

- the
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  progress bar is now powered by
  [cli](https://cli.r-lib.org)/[purrr](https://purrr.tidyverse.org/) and
  can be silenced using the new `progress` argument.

- the
  [`polarCluster()`](https://openair-project.github.io/openair/reference/polarCluster.md)
  progress bar is now also powered by
  [cli](https://cli.r-lib.org)/[purrr](https://purrr.tidyverse.org/).

- colours corresponding to the UK daily air quality index
  (<https://uk-air.defra.gov.uk/air-pollution/daqi>) have been added as
  options to
  [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md).

- the [openair](https://openair-project.github.io/openair/) object’s
  `data` property returned by the
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  function is now consistently formatted regardless of `statistic`
  choice, and contains relevant statistic-specific information (e.g.,
  `sigma` for `"SQTBA"`).

### Bug Fixes

- fixed issue with
  [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md)
  such that “method” can now be changed (e.g., to “spearman”).

- fixed issue with
  [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md)
  where output wasn’t being properly split by pollutant/type.

- fixed issue with
  [`conditionalQuantile()`](https://openair-project.github.io/openair/reference/conditionalQuantile.md)
  where the plot would fail to be produced when “type” was not
  specified.

- fixed issue with
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  where “season” wouldn’t respect system locale (e.g., would still show
  “(DJF)” on Italian systems, instead of the correct “(gla)”). Note that
  the season name itself (e.g., “Winter”) cannot be automatically
  converted.

- fixed the `theilSen()` `silent` argument. The message “taking
  bootstrap samples. please wait” is also now sent via
  [`message()`](https://rdrr.io/r/base/message.html) rather than
  [`print()`](https://rdrr.io/r/base/print.html) and only appears once
  per function call.

- fixed issue where
  [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md)
  proportions would overlap when clustering forward trajectories.
  Proportions should now appear at the end of cluster paths, regardless
  of whether the trajectory is back or forward.

- fixed issue where not all
  [openair](https://openair-project.github.io/openair/) plotting
  functions would properly return an openair S3 object, and that not all
  `data` objects were tibbles.

- Fixed issue with
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  where date formatting caused problems, possibly due to latest version
  of R (4.3.0).

## openair 2.15

CRAN release: 2023-02-06

- do not use native pipe yet - does not work with old versions of R

- fix issue with
  [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md)
  where the resulting `openair` object did not contain the `plot`
  element.

## openair 2.14

CRAN release: 2023-01-25

- add `year` as an option to `importMeta`. This allows the user to
  select sites that were only open at some point in the chosen year or
  duration of years.

- make sure full daily gravimetric data are returned for PM10 and PM2.5
  if available when using `importAURN` family of functions. These data
  will be returned as `gr_pm2.5` and `gr_pm10` if `data_type = "daily"`

- add `alpha` argument to all polar directional analysis functions. This
  is mainly for use in `openairmaps` but may be of general interest for
  specific use cases.

- fix small bug in `smoothTrend` in returned fit data when data is
  missing.

## openair 2.13

CRAN release: 2023-01-06

- add `importLocal` to access locally-managed automatic monitoring data
- fix bug in `pollutionRose` when single number of breaks given (was
  ignored)
- remove legacy functions `import`, `import.2`, `importAURNcsv` and
  `kernelExceed`

## openair 2.11

CRAN release: 2022-09-25

- add `sigma` to options for SQTBA trajectory analysis for control over
  plume spread assumptions; set to 1.5 km (in one hour)
- fix bug introduced in `timeAverage` for multi-time period averages
- fix bug in `timeProp` and simplify code

## openair 2.10

- add Daily Air Quality Index (DAQI) to `importAURN` as `data_type`.
- add rolling 8 and 24 hour statistics to `importAURN` family as
  `data_type`.
- use https on importing meta data in `importMeta`
- fix `calendarPlot` issue when there are gaps between selected months
  e.g.`month = c(1, 2, 12)`
- fix warning message in `calendarPlot`
- don’t pad missing dates in `timeAverage` if DST
- deprecate `resolution` in `polarPlot` — now uses predictions at a
  coarser resolution that are interpolated. Will also speed-up plotting
- add new source method to trajectory analysis (`trajlevel`), SQTBA —
  Simplified Quantitative Transport Bias Analysis
- fix bivariate Gaussian function in `polarPlot` when two pollutants
  supplied for different statistics
- add initial version of ‘York regression’ approach as an option to
  `polarPlot`. This regression approach determines a best fit line when
  there is error in the ‘x’ and the ‘y’. The openair book will be
  updated to cover this in more detail.

## openair 2.9-1

CRAN release: 2022-03-30

- Do not return hydrocarbon measurements by default for annual and
  monthly summaries in `importAURN`.
- fix issue with class of date-time object for importing some air
  quality data e.g. `importAURN`.
- refine default grid lines in `windRose` and `pollutionRose`.

## openair 2.9-0

CRAN release: 2022-03-22

- add option to `TaylorDiagram` for annotation of observed data.
- fix issue with `timevariation` when `difference = TRUE`
- fix `trajCluster` issue to do with `dplyr`
- access other time-averaged air quality data using `importAURN`,
  `importSAQN`, `importWAQN`, `importAQE` and `importNI`. New option
  `data_type`, which can be “hourly” (default), “annual”, “monthly”,
  “daily” and “15min” (for SO₂). These new data sources should make it
  much easier to work with long-term time series with many sites. See
  [the openair
  manual](https://openair-project.github.io/book/sections/data-access/UK-air-quality-data.html)
  for more details.
- fix terrible spelling in `selectRunning`.

## openair 2.8-6

CRAN release: 2021-11-22

- fix annotation bug when comparing two data sets in `windRose`
- enhance `selectRunning`. Now returns full data frame with a new
  condition column.
- make sure “hemisphere” argument goes to type “monthyear” and
  “yearmonth”
- argument `month` not passed in `calendarPlot`

## openair 2.8-4

CRAN release: 2021-09-15

- fix bug in `windRose` where whole period is calm
- add optimisation to `polarCluster` to speed up clustering through
  option `pamonce = 3`. This should not appreciably affect results.
- fix strange bug in `aqStats` due to `lubridate` time zone issue.
- fix bug in `TaylorDiagram` when group was present.
- Do not convert times with Daylight Saving Time when checking data —
  just report presence.
- add option `plot.type` to `summaryPlot` to change line style; most
  useful for vertical lines in time series with `plot.type = "h"`

### openair 2.8-1

- Fix bug that crept in for `polarCluster`

### openair 2.8-0

- New function `polarDiff` to consider the difference surface between
  two polar plots.
- Modify `polarCluster` to consider clustering of differences in polar
  plot surfaces.
- Fix user annotation in `windRose` and pass on option for number of
  significant figures used to annotate plots (`dig.lab`)

### openair 2.7-6

- fix bug with `percentileRose` when `statistic = "cpf"` and multiple
  pollutants
- fix bug in `timeAverage` when `type = "season"` and
  `avg.time = "season"`
- add `week` to openair default types
- fix bug in `timeVariation` when considering difference plots with
  missing data
- fix CRAN check when using `return`

### openair 2.7-4

- add ambient temperature (`air_temp`) to meteorological variables
  returned from `importAURN`, `importSAQN` and `importWAQN` (using WRF
  model).
- re-format date returned in `importAQE` due to strange `dplyr` join
  issues
- add `statistic = "Spearman"` to `polarPlot` as an option when
  considering two pollutants.
- add `method` option to `corPlot` to allow different correlation
  methods (“pearson”, “spearman” or “kendall”)
- re-factor all UK air quality data import functions i.e. `importAURN`,
  `importSAQN`, `importWAQN`, `importAQE`.
- Add `importNI` to import data from Northern Ireland.
- Add option to UK air quality import functions to return information on
  whether individual pollutants have been quality-assured using option
  `ratified`. These functions include `importAURN`, `importSAQN`,
  `importWAQN`, `importAQE` and `importNI`
- Clean up what is returned from `importMeta`
- Return air quality data site name and code as character rather than
  factor

### openair 2.7-2

- fix tibble recycling issue
- fix shading issue in lowest percentile range in `percentileRose`.
- fix strange bug in `importWAQN` that would intermittently fail;
  sometimes crashing R.
- add option `date.format` to `TheilSen`.

### openair 2.7-0

- fix `calendarPlot` slowness on MacOS
- Refine use of Gaussian kernels when two pollutant statistics are
  considered in `polarPlot`
- Add option `statistic = "nwr"` in `polarPlot` that implements the
  Non-parametric Wind Regression based on Henry et al. (2009). The
  `openair` implementation is not identical but should yield similar
  results.
- NEW `importAQE` function to import data from [Air Quality
  England](https://www.airqualityengland.co.uk/) sites.
- NEW `importEurope` to provide access to some the data from the
  `saqgetr` package.

### openair 2.6-6

- fix bug in `TheilSen` when no missing data and `deseason = TRUE`
- fix bug in `timeAverage` when interval padding dates and date is
  “Date” class and not “POSIXct”
- fix example for `trajCluster`, should be `n.cluster` not `n.clusters`
- fix issue with DST in `cutData`
- allow ‘hemisphere’ to be supplied as an argument to `timeAverage`,
  used for avg.time = “season”.
- add option `to_narrow` to `importAURN`, `importSAQN`, `importKCL` and
  `importWAQN` to stack data into a tidy format. The data are now
  returned as a ‘tibble’
- Allow meta data to be returned in `importSAQN` and `importWAQN`.

### openair 2.6-4

- fix issue with `TheilSen` when conditioning and \< 6 annual
  measurements
- remove arrow heads in `polarPlot` axes.
- Use a Kalman filter and Kalman smooth to impute missing monthly means
  when `deseason = TRUE` in `smoothTrend` and `TheilSen`. This replaces
  simple linear interpolation.
- fix bug in `smoothTrend` when `ci = FALSE` (no smooth was fitted).
- Add `importWAQN` to access data from the [Welsh air quality
  network](https://airquality.gov.wales/).
- Add “waqn” as a data source to `importMeta`.

### openair 2.6-1

- Update handling of meta data in `importMeta`.

### openair 2.6-0

- In `aqStats` use default `data.thresh = 0` rather than 75% to ensure
  summaries are calculated
- Fix confidence intervals in `timeVariation` when statistic - “median”.
  Revision will result in narrower range.
- Change default in `corPlot` to plot lower and upper triangles; add
  `lower` as an option.
- Update meta data for Scottish Air Quality Network (“saqn”); was badly
  out of date
- fix bug in `timeAverage` when interval more than one time unit
  e.g. “10 day”

### openair 2.5-0

- add simple versions of **viridis** colour palettes: “viridis”,
  “plasma”, “magma”, “inferno” and “cividis”
  e.g. `polarPlot(mydata, cols = "plasma")`
- allow option `align` to be used in `aqStats` to determine how rolling
  means are calculated. Can take the values “centre” (default), “left”
  and “right”.
- make sure full year present in `importAURN`
- fix issue with multiple pollutants in `polarAnnulus`
- fix issues in trajectory functions due to `dplyr`.

### openair 2.4-0

- use `lubridate` in `timeAverage` to improve speed / simplicity
- make sure all strip colours are white for `openair` objects
- fix bug in `polarPlot` when `statistic = "cpf"` when using tibbles
- fix bug in `polarCluster` with exported data (date was not correctly
  merged to produce single date column)
- convert internal `mydata` to a ‘tibble’ for easier printing.
- allow `npoints = NA` in `trajPlot` to suppress plotting of interval
  points.
- fix bias correction bug in `windRose` when ws/wd have different names
- fix bug in `timeAverage` for wind direction (`wd`) when
  `statistic = "data.cap"`
- New built-in colour palette for the colour blind “cbPalette”. Note
  maximum number of colours is 8
  e.g. `windRose(mydata, col = "cbPalette", breaks = 6)`. Thanks to
  Jerry Martin.

### openair 2.3-0

- add option `plot` to `TheilSen`. `FALSE` can be useful when analysing
  data to extract the trend components and plot in other ways and when
  the `TheilSen` plot is not required.
- add option `silent` to `TheilSen` to avoid printing updates to trend
  fitting. By default it is `FALSE`.
- fix wrong ordering of names in `timeVariation` when more than one
  pollutant
- fix date parsing issues in `selectByDate`.
- fix wrong ordering in `timePlot`
- allow `calendarPlot` to span any time period. The function can now
  straddle parts of two years or several years.
- add option `col.arrow` to `calendarPlot` to control colour of the wind
  speed / direction annotation arrows.

## openair 2.2-3

CRAN release: 2018-02-26

### Main changes

- refine `selectByDate` due to changes in `lubridate`
- fix issue with `importSAQN` when no data
- remove site information from help of `importAURN` and point users to
  `importMeta`
- fixed bug in `scatterPlot` when `method = "level"` due to NSE
- use `tidyr` in place of `reshape2`
- remove dependency of `plyr` and `reshape2`
- fix bug in `percentileRose` for `method = "cpf"` with multiple
  pollutants

## openair 2.1-5

CRAN release: 2017-08-31

### Main changes

- change `polarCluster` resolution to “normal” rather than “fine” to
  speed up.
- fix regression when fitting smooth using `trajLevel`
- remove all Airbase functions, will be available via new package that
  also incorporates newer e-reporting data
- fix bug in `timeAverage` when `statistic = "sum"` and all data in
  period was missing (would return 0 rather than `NA`)
- make sure that same data used in all `conditionalEval` plots by using
  data where there are no missing data for all variables used. This is
  more important of `var.obs` and `var.mod` are supplied and hence
  additional variables are considered relative to only `obs` and `mod`.
- fix date issues in `calendarPlot` to do with time zones
- remove missing data when type is a numeric value split up into
  quantiles
- fix bug in `windRose`/`pollutionRose` when two conditioning variables
  were given (problem in bias correction)

## openair 2.1-0

CRAN release: 2017-04-12

### Main changes

- add `angle` option to `percentileRose` to allow wind direction
  averages for sectors \>10 degrees.
- fix bug in `aqStats` if only a few lines of data
- allow `statistic` to equal “mean”, “median” or “frequency” in
  `scatterPlot`, when `method = "level"`
- change smoothing in `scatterPlot` when `method = "level"` to use
  tensor interaction to allow for better smoothing when x and y are on
  different scales.
- warn when \>10% negative data detected in `polarPlot` and suggest
  setting `force.postive = FALSE`
- make `maps` Suggests rather than Depends
- refine check on whether bias correction is needed in `windRose`
- still plot data when \<6 points in `TheilSen` and when no trend
  information is given
- New function `binData` to easily summarise mean and 95% confidence
  intervals for intervals of a variable
- Export `bootMeanDF`, used to calculate the bootstrap uncertainty in
  the mean of a vector.

## openair 2.0-0

CRAN release: 2016-11-23

### Main changes

- silence download progress by default in `importAURN`
- update `polarPlot` to work with pairwise statistics to compare two
  pollutants. The function can consider Pearson correlation and slopes
  from ordinary linear regression, robust regression (using **MASS**
  function `rlm`) and quantile regression (requires the **quantreg**
  package to be installed).
- change default `polarPlot` plot resolution to “fine”.
- fix `windRose` problem with some data due to missing data
- move `mapdata` package to Suggests
- add option to return meta data (site type, lat, lon) from `importAURN`
  and `importKCL`.
- fix statistic = “weighted.mean” issue in `polarPlot`.
- make sure `y.relation` is used when there is no grouping in
  `timePlot`. To retain the behaviour of earlier versions use
  `relation = "free"`
- fix issue with `type` when used with `timeProp`
- fix bias correction when not default type in `windRose`
- fix pch colour bug in `timePlot`
- add option `alpha` to `polarPlot` to control transparency of plotted
  surface. Mostly useful for overlaying polar plots on leaflet maps (see
  [openairmaps](https://github.com/openair-project/openairmaps) package)
- enhance `grid.line` option in `windRose` so that users can control
  grid spacing, line type and line colour

## openair 1.9-9

### Main changes

- correct citation information
- Now depends on R version of \>= 3.2.0 so that `download.file` can use
  `libcurl` for access to https (used in `importAURN`)
- add `avg.time` option to `summaryPlot` to control the averaging times
  of the time series lines and `print.datacap` to control whether the
  data capture % is shown for each interval.
- fix bug in `selectByDate` where a day number would not work
- remove arrows in `windRose`, `polarPlot` to avoid ambiguous
  interpretation of wind direction
- add `key.position` option to `timePlot` to control the location of the
  key.
- fix labels in `timeVariation` when data for some types is missing.
- fix `trendLevel` issue due to `dplyr`
- use `lubridate` package in `timeAverage`
- fix bug in `summaryPlot` related to `dplyr` use (would not plot
  missing data correctly)
- better handling of precision in `windRose` mean and statistics
  returned in data (thanks to Dr Ulrich Quass)
- fix bug in `importKCL` when incomplete time series (would drop site
  code and site name)
- fix bug in `pollutionRose` due to issue with calms
- fix bug in `smoothTrend` where model uncertainties were not returned
- fix bug in `summaryPlot` where missing data would not be shown
  correctly when date was not ordered in sequence
- fix annotation in `windRose` when comparing two data sets
- `GoogleMapsPlot` is deprecated and will be replaced with a better
  function.

## openair 1.8-6

CRAN release: 2016-06-15

- Only plot lower triangle for `corPlot`
- make sure date class is POSIXct, POSIXt in `importAURN`
- fix problem in `importMeta` for AURN - change in database source
  format
- fix `pollutionRose` plot warning
- fix NMB in `modStats`
- fix bug in `timeAverage` where estimating the time interval in input
  data could be unreliable due to low data availability
- fix time expansion bug in `timeAverage`
- add new `type` “yearseason” (or “seasonyear”). This will split data by
  every year / season combination, making sure the seasons are
  contiguous. For example, in winter in the northern hemisphere December
  2010 will be considered part of winter 2011, rather than winter 2010.
  Thanks to Ralf Weisse for the suggestion.
- fix download issues with `importAURN` and `importMeta` when users are
  within an organisational network. Problems likely due to move from
  http to https and SSL Certificates.
- fix `TheilSen` bug when two types.

## openair 1.8-2

CRAN release: 2016-04-25

- fixes for new version of `dplyr`
- adjust legends in `conditionalEval` to avoid plot error.
- fix problem on linux and simplify `importAURN`
- update `importAURN` meta data in help function.

## openair 1.8-0

CRAN release: 2016-03-24

- Allow `scatterPlot` to have control over plot symbol fill and colour
  (for symbols 21 to 25). Use `cols` and `fill` to control.
- `scatterPlot` can now fit more than one linear equation when there is
  a grouping variable
- give message when using a users’ own `type` such as month, year etc.
- fix ordering of bars on `timeProp`, remove `box.width` option
- fix bug introduced in 1.7-4 that affected `windRose` bias correction
  (thanks to Eric Christensen)
- Add option for `statistic = "r"` in `polarPlot` for comparing polar
  plot correlation surfaces between two pollutants using Gaussian kernel
  weighting.
- fix bug in `type = "daylight"` when time zone not UTC.
- remove `cutDaylight` as a separate function (`cutData` works for
  everything)
- add `w.shift` option to `calendarPlot` to control the first day of the
  week and subsequent order (thanks to Giovanni Bonafè)

## openair 1.7.3

- Fix regression in `timeAverage` when expanding time series
- Remove `dplyr` warnings in `TheilSen`
- Keep season order correct when averaging time is season and
  `type = "season"` in `TheilSen` and `smoothTrend`
- add origin marker to `trajCluster`
- better date padding when \>1 type
- fix some `dplyr` bugs where some functions would fail with two types
- return data frame of cluster information in `trajCluster`

## openair 1.7

CRAN release: 2016-02-22

- Allow `linearRelation` to use any arbitrary time averaging period.
- don’t add line to monthly plot in `timeVariation` when group =
  “season”
- fix `NA` factors in `trajPlot`
- make border black when using maps for improved clarity
- fix bug in `trajPlot` that sometimes failed to print map when grouping
- add percentage total trajectories for `trajCluster` and option
  `by.type`
- don’t touch existing date-based types in `cutData`
- refine date checks
- speed up `timeAverage`
- new dependent package `lubridate` for easier / faster date-time
  manipulations
- fix slow `timeProp` (lattice `panel.barchart` is very slow)
- only remove missing wind speed in `windRose` (wd can be `NA` and ws
  zero i.e. calm)
- correct order of labels in `timeVariation` when `difference = TRUE`
  for some factor levels (were in alphabetical)

## openair 1.6.6

- Not all labels shown if \>25 in `trendLevel`; make sure strip is white
- correct bug in `timeVariation` (`vector.ws` did not work)
- fix some cases where background strip was not white

## openair 1.6.5

CRAN release: 2015-11-04

- changes to fix examples not run during the R CMD check
- make `TaylorDiagram` more flexible when using two groups and the
  second is date-based

## openair 1.6.4

CRAN release: 2015-10-23

- fix bug in `GoogleMapsPlot` when pollutant not given
- don’t clutter up working directory with `GoogleMapsPlot`; write to
  temporary file instead
- fix bug when trying to access multiple sites with no data in
- fix problem with multiple sites in `aqStats`
- `TheilSen` should always give trend in units/year (would use xlab if
  supplied)
- fix `cutData` bug where quantile cuts are made
- don’t remove missing data in `scatterPlot` so that factors with no
  data still shown
- `TheilSen` should always give trend in units/year (would use xlab if
  supplied)
- New option `slope.text` in `TheilSen` to allow users to add their own
  text i.e. not the default “units/year”
- refine check on DST
- Always report data capture % in `aqStats`

## openair 1.6

CRAN release: 2015-07-23

- Don’t force integer results for `importAURN`
- fix bug with `period = "months"` in `summaryPlot`
- allow linear fit with `method = "hexbin"` in `scatterPlot`
- allow users to define own map limits in trajectory functions and
  better scaled map grids
- fix renaming bug in `airbaseStats`
- bug in `windRose` when all calm
- date bug fixes in `scatterPlot`
- add option `windflow` to `scatterPlot` and `timePlot` to allow wind
  flow plots
- suppress harmless warnings in `smoothTrend`
- fix bug in some functions when type more than one
- add support in `pollutionRose` for option `normalise` to show
  probability by wind sector (0 to 1).
- `timeAverage` now has an option `type` similar to other functions. A
  common use would be to apply `timeAverage` to a data frame with
  multiple sites where there is a column representing site name
  e.g. `type = "site"`.
- Add receptor location for trajectory plots `trajLevel` and `trajPlot`.
- Add an option `trend` to `TheilSen` to control how the trend lines are
  drawn.
- fix bug in `calendarPlot` when partial month available
- fix bug in `calendarPlot`, don’t need to cut data first
- add `npoints` option to `trajPlot` to control time spacing of dots
  shown on back trajectories
- don’t include missing data when `statistic = "frequency` in
  `timeAverage`
- fix bug in `timeProp` due to point above
- fix bug in `timeVariation` with `type = "season"` when space in
  pollutant name

## openair 1.5

CRAN release: 2015-04-14

- Add ‘days’ as a time unit to `summaryPlot` - useful for shorter time
  series
- Initial changes to use `dplyr` to speed up some of the code
  e.g. `timeAverage`
- Automate `x.inc` and `y.inc` if not supplied by user in `scatterPlot`
- Fix regression in `trajLevel` frequency calculation
- Fix a few problems with trajectory plotting - some methods would fail
  given recent updates
- Make trajectory gridded analysis faster
- Fix bug in `importMeta` introduced since using `dplyr`
- Add `angle.scale` to `windRose` to control placement of radial scale
  (helps to avoid clash with wind rose paddles)
- Fix bug in `timePlot` when `avg.time` given (regression)
- Allow `TaylorDiagram` to have `group` of length two. This will show
  all group combinations but will only differentiate them by
  colour/symbol according to the first grouping variable.
- `timeVariation` can now take a `ylim` list to control the y-limits on
  each individual plot
- For trajectory plotting allow `map.res` to be “state” to show the US
  States.
- Fix bug in `importKCL` when date was not at beginning of the year

## in openair 1.1-2

- Fix regression for openair methods e.g. affected plot method for
  `timeVariation` subsets
- Check data are numeric before applying running mean (would crash R if
  not)
- Begin transition to Github, more details to follow
- Add option dist to `scatterPlot` for surface modelling
- Sort out package dependencies etc. to make maps easier to load
- Add fontsize option to all openair plot functions
- Change contact details, fix citation problem
- Make sure `importKCL` is file of full year
- Fix warning messages in `aqStats` when multiple pollutants selected

## openair 1.1

- Add ref.y option to `timeVariation` for y references line(s)
- Fix type = “wd” labelling to `corPlot`
- Refine airbaseStats to include site type and city by default
- Make trendLevel colour scaling consistent with other functions and
  allow missing data to be shown in different colour
- Allow categorical scales in trendLevel
- Fix type = ‘season’ in `trajLevel` (winter period not properly
  calculated)
- Allow multiple reference lines to be added to `timePlot`,
  `scatterPlot`, `timeVariation` and add to `smoothTrend` together with
  full control of their properties. Note - ref.x and ref.y must now be
  lists; see help file for details.
- Don’t open graphics window in aqStats
- Add more flexibility to `timeAverage` for irregular time intervals
- Add 12-hour interval points on back trajectory lines
- Fix bug in `percentileRose` with stat = “cpf” and non-default type
  (now uses single percentile based on all data, not each panel)
- Check if date is in POSIXt format and throw error if TRUE
- Improve date checks in selectByDate
- Add dendrogram option to `corPlot` (thanks to James Durant for the
  suggestion)
- Remove strip in `corPlot` when type = “default”
- Remove statistic description in `pollutionRose` when annotate = FALSE.
- Fix colour scaling bug in `scatterPlot`/`trajPlot` when user limits
  supplied
- Check period = “years” or “months” in `summaryPlot`; some users
  supplied “year” resulting in incorrect statistics
- Give mean and percent calm in `pollutionRose` when statistic =
  “prop.mean” (was erroneously percentage)
- getMet function for downloading Hysplit met files in manual did not
  download as binary files; now corrected
- Add name.pol argument to `smoothTrend` for more control over names
  used for plotting
- Show first few dates when import fails to apply correct date format
  (helps to provide a clue as to actual date format)
- Updates to trajectory plots to allow for different map projections
  using the mapproj package (new dependency)
- Fix trajectory frequency calculation - underestimated frequencies.

## openair 1.0-0

- Pass all arguments in `corPlot`
- Enhance `timeVariation` to consider median + quantiles through option
  ‘statistic’
- Do not remove NA results from modStats
- Better scaling in polarCluster; consistent with `polarPlot`
- Fix `importKCL` where dates were filled if two non contiguous years
  were chosen
- Refine scaling of ws in `polarPlot` when upper is set
- Fix bug when type = “weekday” but not all days of the week are present
- Add annotate option to TaylorDiagram
- Allow modStat statistics to be chosen by user and add Index of
  Agreement
- Needs to be \>24 months to deseason in `smoothTrend`/`TheilSen` (was
  \>=)
- Refine names returned by importADMS when used with .pst file
- Fix trajectory code in appendix D in the manual (some function
  arguments were not passed)
- Better user defined limits scaling in `polarPlot`, `scatterPlot`,
  polarAnnulus when limits within data range
- Clarify time zone for importing data to openair and checking (see
  manual for details)
- Initial versions of functions to import EEA airbase data - see
  newsletter/manual for details
- Better treatment of daylight saving time in cutData, `timeVariation`
  and polarAnnulus (allow any local time zone to be used; was just
  GMT/BST before)
- Remove existing date-based columns in cutData to ensure date is used
  instead
- Allow users to shade/not shade alternate years in `smoothTrend` and
  `TheilSen`
- Do not smooth `percentileRose` by wind direction by default.
- Add option ‘wd’ to `percentileRose`
- Fix `trajPlot` bug when trajectory data was not at 3-hour intervals
- Return data and smooth fit information in `smoothTrend`

## openair 0.9-0

CRAN release: 2013-11-12

- Fix bug introduced in 0.8-0 for `scatterPlot` surfaces
- Add statistic and percentile option to polarAnnulus; allow Conditional
  Probability Functions
- Allow percentile intervals to be considered in `polarPlot` when
  statistic = “cpf”
- Correct calculation of AOT40 in aqStats to take account of daylight
  hours and growing season (Apr. to Sep.). Can use latitude/longitude,
  if supplied
- Fix bug in aqStats when non predefined pollutant used
- Allow log10 factor of 2 lines in `scatterPlot` when x and/or y are on
  a log scale
- Allow users to supply own transform/inverse functions to hexbin
- Don’t try and pad-out missing data in rollingMean when returning
  results
- Make latticeExtra a ‘depends’
- Don’t copy-down data by default in `timeAverage` when requested
  averaging time is \< original. Better handling when ‘site’ is present
- Update AURN help file site information; add site type
- Show where data removed when min.bin \> 1 for `polarPlot`
- Add ‘trim’ value to percentiles in `polarPlot` to extract more source
  information.
- Add ‘weights’ argument to `polarPlot` to down-weight bins with few
  data points - alternative to min.bin
- Use more wd sectors for surface modelling when wd is not already
  rounded to 10 degree intervals in `polarPlot`
- Fix bug in `timePlot` when pch supplied and group = TRUE.
- Add Air Quality Standard for O3 in aqStats (days \>120 ug/m3) not to
  be exceeded more than 10 days a year.
- Add max.freq option to `windRose`/`pollutionRose` to control extent of
  radial limits
- Add map.res option to `trajPlot` and `trajLevel` and make default
  lower resolution. Make default pollutant ‘height’ (always present)
- Add Oslo and Rotterdam to trajectory database for 2010-2012
- Better limits control on `calendarPlot`, use first year if not
  supplied, add option month to allow only selected month(s)
- Fix bug when type = “wd” and some are missing (remove them)
- Don’t open up graphic window in `timeAverage`
- Fix indexing problem in polarCluster which sometimes caused the
  function to trip up
- Only plot full length trajectories in `trajPlot`
- Allow smoothing parameter k to be used when smooth = TRUE for more
  control in `scatterPlot`
- Add a bias correction to `windRose` (thanks to Philippe Barneoud from
  Environment Canada for pointing out the need and solution)
- Better treatment of `pollutionRose` when comparing two met datasets
  when ws bias is zero
- Fix conditionalEval to use COE, not IOA and other minor changes
- Allow method = “density” in `trajLevel`

## openair 0.8-0

CRAN release: 2013-02-13

- make sure missing dates are plotted properly in `scatterPlot`
- fix regression in `corPlot` - main did not work
- remove time zone options in import - users must supply data in GMT
  (UTC). Too many problems introduced due to daylight saving time
- Use Legates and McCabe Coefficient of Efficiency in modStats in place
  of the Index of Agreement - easier to interpret.
- Allow type = “month” etc to be used in `timeVariation` (was variable
  clash). Allow more flexibility when group and type are used
- Better handling of user-defined limits in `polarPlot` and
  `scatterPlot` (method = “level”)
- Add optional mean line option to `percentileRose`.
- Correct `pollutionRose` documentation about comparing 2 data sets
  (first subtracted from second)
- Fix bug in `timeVariation` that showed extra NA level for certain
  groups/types
- Fix scaling bug in polarCluster when there is negative data e.g. x =
  “temp”
- Allow statistic = “median” in `trajLevel`
- NEW FUNCTION timeProp to plot time series by category as a bar chart
- Fix `windRose` bug when wind direction name was not wd
- Fix bug in `importAURN` when pollutant = “all” was specified
- Allow minimum value of breaks in ws to be above minimum ws value, but
  warn.
- Allow day to be numeric in selectByDate to select days of the month
- Better base maps with trajectory plotting (filled and alpha
  transparency)
- Fix `windRose` bug where all data are missing
- Use higher resolution mapdata not maps package for trajectory plots
- Allow method = “hexbin” in `trajLevel` for hexagonal binning of
  trajectory frequencies
- Refine rollingMean to allow moving window to be aligned centre/center,
  left or right + better treatment of ends when data capture threshold
  used. Use option ‘width’ rather than ‘hours’ because non-hourly data
  can be considered.
- Fix `pollutionRose` scaling issue, which sometimes missed the lower
  interval
- Fix `timeAverage` data capture issue - was not always setting data to
  NA
- Output clusters as C1, C2 etc. not 1, 2.
- Use same labelling in `calendarPlot` as other functions (wrong month
  order in non-English locales)
- Export dendogram in `corPlot` - see example in help file
- Fix scaling bug in `polarPlot` when radial variable was negative and
  small
- Update ‘mydata’ to set negative data to NA
- Add method = CPF to percentile rose and `polarPlot`
- Update trajectory analysis to allow Potential Source Contribution
  Function (PSCF) and Concentration Weighted Trajectory (CWT) to be
  considered

## openair 0.7-0

CRAN release: 2012-09-19

- Allow more flexible layout when two or more pollutants are used with
  `polarPlot` and type is default
- Fix colour scale problem for `windRose` when interval does not exist
- Added ‘nativeRaster’ class handler for GoogleMapsPlots
- (test) Fix for GoogleMapsPlot xlim, ylim
- Do not remove missing data from `timeVariation`
- Fix bug in FAC2 in modStats when observations = 0 (exclude from
  calculation because indeterminate)
- Fix bug in `windRose` for empty panels and panel labelling when data
  missing
- New option start.day in cutData that affects most plots; allows users
  to set start day when type = “weekday”
- Allow categorical scales in `calendarPlot`
- Allow two met data sets to be compared in `pollutionRose`
- Allow statistic = “percentile” to be used with `polarPlot`
- Allow ‘method’ to be passed to cor in `corPlot`
- Added more back trajectory locations.
- Try harder to plot `polarPlot`s when there is insufficient data to
  calculate a smooth surface.
- Rename some variables in `timeAverage` to avoid variable clash.
- Add gridded frequency capability to `trajLevel`
- Fix bug in colour scaling in polarFreq when statistic = “stdev” (0
  would not be plotted)
- Fix bug in `summaryPlot`: type = “density” broken in recent versions

## openair 0.6-0

CRAN release: 2012-05-11

- Add y.relation option to `timePlot`
- Fix interpolation bug in calcFno2 and names in documentation.
- Refine conditionalQuantile scales
- Provide volatile and non-volatile components for FDMS PM10 and PM2.5
  in `importKCL` - now consistent with `importAURN`
- NEW FUNCTION conditionalEval for model evaluation - allows other
  variable performance to be assessed.
- Make lattice strips white by default for cleaner look on complicated
  plots
- Complete re-write of import to simplify - changes are NOT backward
  compatible but will allow more developments
- Allow line breaks in titles using to work with quickText
  - thanks to Karl
- Allow better annotation of `calendarPlot` - highlight values
  above/below a certain threshold.

## openair 0.5-25

CRAN release: 2012-03-19

- Fix bug when type = “wd” - would add missing data to north sector
- Add observed histogram to conditionalQuantile
- Fix bug in `timeAverage` when ws was not available but wd was
- Temporary fix to GoogleMapsPlot documentation due to new package
  version

## openair 0.5-23

CRAN release: 2012-03-05

- Fix bug in `windRose` when paddle = FALSE

## openair 0.5-22

- Fix scaling bug that could sometime affect `polarPlot` grid lines
- Fix regression in `importKCL` that was introduced in 0.5-21
- Make sure wd data are rounded to 10 degrees in polarFreq
- Fix date padding issue in `smoothTrend` when type = “site”
- `windRose` now gives mean ws in each panel rather than count
- add option date.format to `timePlot` for more control over date format
  on axis

## openair 0.5-21

CRAN release: 2012-02-22

- Use C++ code for rolling mean calcs. Much faster, more to follow
- NEW function trajCluster to carry out cluster analysis on back
  trajectories
- Simple model ranking available in modStats \# Changes in openair
  0.5-18 \[2012-01-16\]
- Update trajectory files to 2011 and add Berlin, Paris
- Add option seg to `pollutionRose` to control the width of the segments
- Add option start.day to `timeVariation` to control the order of
  weekdays.
- Fixed bug in polarAnnulus where 360 degree winds were absent.
- Remove dependency on zoo and proto.
- Allow `importAURN` to import new ws/wd from pre-calculated WRF data at
  AURN sites

## openair 0.5-17

- Update to \[IN DEVELOPMENT\] GoogleMapsPlot. (1 lat,lon default
  handling)

## openair 0.5-15

- Update imports etc.

## openair 0.5-15

- Update to \[IN DEVELOPMENT\] GoogleMapsPlot.
- Tidy up calcFno2 plotting.
- Improve speed of `timeAverage` by removing date.pad.
- Add vector averaging option to `timeAverage` for wind speed.

## openair 0.5-14

- NEW FUNCTION polarCluster for undertaking k-means clustering of
  bivariate polar plots

- Remove any considerations of time zones in selectByDate. If start and
  end are supplied, whole days based on Date format are used to select.
  Now accepts start/end in the form “YYYY-mm-dd” as well as UK format
  e.g. dd/mm/YYYY.

## openair 0.5-13

- Major update to `polarPlot` allowing variables other than “ws” to be
  plotted with wind direction.
- Improve documentation for `polarPlot`/TaylorDiagram
- Update openair citation information to Journal article

## openair 0.5-12

- do not clip `polarPlot` concentrations unless upper is supplied
- new option ‘intervals’ for `percentileRose`
- add min.bin option to polarAnnulus
- add Index of Agreement to modStats
- new averaging time “season” for `timeAverage`
- better treatment of avg.time = “season” and type = “season” in
  `TheilSen` and `smoothTrend`
- use bootstrap methods to calculate 95% confidence intervals in the
  mean for `timeVariation`
- New option ‘difference’ in `timeVariation` to show difference between
  two variables with bootstrap 95% CI in the mean
- Byte-compile package
- Place key on right be default in `scatterPlot` to avoid clash with x
  or y axis labels.
- Include all colour schemes defined in the RColorBrewer package

## openair 0.5-11

CRAN release: 2011-10-05

- update to `corPlot`, `scatterPlot`, `smoothTrend`, linearRelation,
  `percentileRose`, `trajPlot`, `trajLevel`, `timeVariation`,
  TaylorDiagram, `timePlot`, `summaryPlot` improved … handling
- remove warnings when importing air pollution data
- additional update to `corPlot` added pollutant option, and openair
  class output
- tweak scaling on `percentileRose` deal with negative data
- change MannKendall to use `TheilSen` for all estimates for
  consistency. May slightly affect some p estimates.

## openair 0.5-10

- update to `calendarPlot`, kernelExceed, MannKendall and
  conditionalQuantile improved … handling

- ``` R
    minor update to GoogleMapsPlot
  ```

## openair 0.5-9

- allow model performance change to be considered in TaylorDiagram
- update to `windRose` and `pollutionRose` stat related annotation
- update to `polarPlot`, ploarFreq and polarAnnulus improved … handling

## openair 0.5-8

- NEW FUNCTION `importMeta` to import site meta data from air pollution
  networks

## openair 0.5-7

- update to trendLevel: improved … handling
- update to `windRose`/`pollutionRose`: added statistic option
  “abs.count”; improved scaling of segment widths; improved … handling

## openair 0.5-6

- NEW FUNCTIONS importTraj, `trajPlot`, `trajLevel` for importing and
  plotting pre-defined HYSPLIT back trajectories. These functions are
  under active development and are for testing purposes only!
- Fix error in % upper/lower uncertainty intervals for MannKendall
- More control over trend information placement for MannKendall
  - arguments text.col, lab.frac (for vertical position) and lab.cex
    (for font size)

## openair 0.5-4

- Use roxygen2 for package documentation and future maintainability
- Allow splitByDate to handle multiple sites and output a new column
  controlled by argument ‘name’
- More options for MannKendall: control of colour and variable x-axis
  scales

## openair 0.5-0

- NEW FUNCTION `corPlot` for correlation matrices
- add sep argument to import

## openair 0.4-23

CRAN release: 2011-07-26

- enhance ‘normalise’ option in `timePlot`
- add annotate option to `windRose`/`pollutionRose`
- NEW FUNCTION TaylorDiagram for model evaluation.

## openair 0.4-22

- NOTE - use reshape2 in place of reshape for speed and reliability
- allow more than one pollutant with `percentileRose`
- fixed title bug with `scatterPlot` - not shown for some methods
- modified key handling on plots using drawOpenKey, so key = NULL or
  FALSE now removes colour key.
- added method = “level” to `scatterPlot` for binning data with optional
  smoothing, plus other code clean-ups
- fix bug in conditionalQuantile that labelled plots wrongly when
  site(s) has missing data
- added ref.x and ref.y to `timePlot` to allow reference lines to be
  added
- do not remove calm wind speed conditions in any functions where this
  is not necessary

## openair 0.4-21

- fixed bug in polarAnnulus that resulted in a failure to annotate the
  plot properly with period = “trend” and less than 1 year of data;
  improved smoothing default options used
- new ‘statistic’ option to `pollutionRose` to show contribution to
  counts and contribution to the mean. The latter is useful for
  displaying those wind directions that make most contribution to the
  overall mean. Panel mean is also now shown.
- small change to final example of re-shaping data in `importKCL`
- `timeAverage` can now expand data to shorter time periods e.g. hourly
  to 15-minute. This makes it more flexible to combine data sets with
  differing averaging times. For example, daily mean particle data can
  be expanded to 1-hour means and combined with an hourly meteorological
  data set.
- Fix treatment of calms in checkPrep, which affected cases with zero
  wind speeds in `timeAverage`
- Fix to vector averaging in `timeAverage` (did not include wind speed
  in calculations). For most data this will make very little difference,
  but will be more important for low wind speeds and/or variable wind
  directions.
- allow type = ‘variable’ in `smoothTrend`
- Add avg.time to `smoothTrend` for “month” or “year” averages

## openair 0.4-20

- Do not remove calms in `timeAverage`
- NEW FUNCTION importSAQN to import data from the Scottish Air Quality
  Network

## openair 0.4-19

- improved import date.name/time.name handling of spaces
- Improved scaling for polarFreq
- `scatterPlot` type = “wd” labels aligned
- Added option “statistic” to `polarPlot`, which can now consider
  “mean”, “median”, “max” (maximum), “frequency”. “stdev” (standard
  deviation) or “weighted.mean” in a similar way to polarFreq
- Fixed bad.24 and international tz bugs in import
- updated import/import.2

## openair 0.4-18

- Better handling of missing data in `smoothTrend`/MannKendall;
  particularly when there are multiple sites
- Do not run checkPrep on selectByDate because it removes calms
- Fixed scaling bug in polarFreq when ws.int != 1
- use avg.time in calcPercentile instead of ‘period’ to ensure
  consistency with other functions (`timePlot` would fail with
  percentiles)
- return NA in aqStats when no data present; previously it tried to
  calculate quantities, returning -Inf etc

## openair 0.4-17

CRAN release: 2011-04-24

- use readRDS and not .readRDS (caused failure on R Dev)
- openair now depends on \>=R2.13.0
- NEW FUNCTION sqStats to calculate common and pollutant-specific air
  quality statistics by year and site.
- Changed option data.capture in rollingMean to data.thresh to be
  consistent with other functions.

## openair 0.4-16

- Fixed bugs in cutData when a partial year was used with type =
  “month”. Also affected type = “season” and “weekday”. The plots were
  labelled in the wrong order.
- Ensure that missing wind sectors are skipped in type = “wd” for
  `smoothTrend`, MannKendall, `timePlot` and `scatterPlot`

## openair 0.4-15

CRAN release: 2011-04-12

- Preparation for CRAN release
- removed some restrictions on type/period combinations in polarAnnulus

## openair 0.4-14

- Added preliminary greyscale method to openColours and linked in strip
  background and other text and line colour control for standard openair
  plots.

## openair 0.4-13

- Removed ad-hoc sites from `importKCL`, added site classification to
  the help file and ensured GMT is exported.

## openair 0.4-12

- Added y.relation option to `smoothTrend` and MannKendall to allow
  flexible y-scales.
- NEW FUNCTION ‘`percentileRose`’ for flexible plotting of percentiles
  by wind direction
- NEW FUNCTION `selectRunning` for selecting run lengths of a numeric
  variable above a certain threshold.
- Modified plot layout in `polarPlot` to maximise plotting area
- Initial fixes to functions affected by time zone settings
- polarFreq now has consistent annotation cf. `windRose` and
  `percentileRose`; new option grid.line to control radial axes.
- Fixed couple of minor auto.text bugs in `summaryPlot` and `timePlot`
- Removed dependency of date for polar functions where time-based types
  are not required.

## openair 0.4-11

- More consistent use of strips in default plot (remove them)
- Add percentage units to `windRose` and `pollutionRose` on radial scale

## openair 0.4-10

CRAN release: 2011-03-08

- Fixed `calendarPlot` main/quickText handling.
- Fixed `calendarPlot` first day of month error.
- Fixed `summaryPlot` site ordering when more than one site.

## openair 0.4-9

- Added new options to `scatterPlot` (plot.type, lwd, and lty) making it
  possible to add points and/or lines

## openair 0.4-8

- Added new cutData type option ‘daylight’, enabled using new function
  cutDaylight.

## openair 0.4-7

CRAN release: 2011-02-17

- ``` R
  Added new function conditionalQuantile for model
  evaluation purposes.
  ```

- ``` R
  Fixed `importAURN` to account for a change in web domain
  address at AEA.
  ```
