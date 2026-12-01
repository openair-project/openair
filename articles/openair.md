# Getting started with openair

**openair** is a toolkit for analysing air quality and atmospheric
composition data. It can import data, prepare and summarise it, and
produce a wide range of plots, from simple time series to directional
analyses that help identify pollution sources.

This article is a quick tour. It covers the shape your data need to be
in, the arguments that work the same way across most functions, and a
sample of what openair can do. Each section ends with a link to the
relevant chapter of the [openair
book](https://openair-project.github.io/book/), which covers every
function in much more depth.

``` r

library(openair)
```

## Your data

openair works with a data frame in which each row is a time and each
column is a variable. A few column names have a special meaning:

- `date`: the date-time of each measurement, as a `POSIXct` (or `Date`)
  column. This is needed by any function that deals with time.
- `ws` and `wd`: wind speed and wind direction (in degrees, with 0/360
  as north). These are needed by the directional functions, such as
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  and
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md).

Everything else, such as pollutant concentrations, can have any name,
and you tell each function which column to use through its `pollutant`
argument.

openair comes with an example dataset, `mydata`, which contains hourly
measurements from Marylebone Road in London from 1998 to 2005. It is
used throughout this article.

``` r

head(mydata)
#>                  date   ws  wd nox no2 o3 pm10    so2      co pm25
#> 1 1998-01-01 00:00:00 0.60 280 285  39  1   29 4.7225  3.3725   NA
#> 2 1998-01-01 01:00:00 2.16 230  NA  NA NA   37     NA      NA   NA
#> 3 1998-01-01 02:00:00 2.76 190  NA  NA  3   34 6.8300  9.6025   NA
#> 4 1998-01-01 03:00:00 2.16 170 493  52  3   35 7.6625 10.2175   NA
#> 5 1998-01-01 04:00:00 2.40 180 468  78  2   34 8.0700  8.9125   NA
#> 6 1998-01-01 05:00:00 3.00 190 264  42  0   16 5.5050  3.0525   NA
```

### Getting your own data in

If you are interested in UK air quality data,
[`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
imports hourly (and other) data from several hundred monitoring sites
across the UK’s national and regional networks.
[`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
shows which sites are available.

``` r

# site metadata for the national network (AURN)
sites <- importMeta(source = "aurn")

# hourly data for London Marylebone Road for two years
mary <- importUKAQ(site = "my1", year = 2020:2021)
```

For your own data, any method of reading a file into R works, as long as
the result has a properly parsed `date` column. Times are best stored in
GMT/UTC, which avoids problems with daylight saving time.

``` r

my_data <- readr::read_csv("my_data.csv")
my_data$date <- as.POSIXct(my_data$date, format = "%d/%m/%Y %H:%M", tz = "GMT")
```

The [worldmet](https://openair-project.github.io/worldmet/) package can
provide meteorological data (including `ws` and `wd`) for sites around
the world, to combine with your own pollution measurements.

> **Learn more:** [Accessing UK air quality
> data](https://openair-project.github.io/book/sections/data-access/UK-air-quality-data.html)
> and [Accessing meteorological
> data](https://openair-project.github.io/book/sections/data-access/access-met-data.html).

## Preparing data

openair includes several functions for preparing data, all of which
return an ordinary data frame that you can keep working with.

[`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md)
selects data by year, month, day of the week, hour and more. For
example, weekday mornings in the summer of 2003:

``` r

summer_mornings <- selectByDate(
  mydata,
  year = 2003,
  month = 6:8,
  day = "weekday",
  hour = 7:10
)
head(summer_mornings)
#> # A tibble: 6 × 10
#>   date                   ws    wd   nox   no2    o3  pm10   so2    co  pm25
#>   <dttm>              <dbl> <int> <int> <int> <int> <int> <dbl> <dbl> <int>
#> 1 2003-06-02 07:00:00   3.1   210   261    84     2    50  5.5   1.82    NA
#> 2 2003-06-02 08:00:00   3.6   220   316    91     2    62  7     1.62    NA
#> 3 2003-06-02 09:00:00   4.6   210   288    86     3    60  7     1.27    NA
#> 4 2003-06-02 10:00:00   4.6   200   307    81     3    57  6.5   1.52    NA
#> 5 2003-06-03 07:00:00   2.6   100   188    75     6    28  5.75  1.08    NA
#> 6 2003-06-03 08:00:00   3.6   130   205    74     8    50  5.5   1.12    NA
```

[`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
averages data to a different time period. Any period can be used (e.g.,
`"day"`, `"week"`, `"2 month"`, `"year"`), as can other statistics, such
as the maximum or a percentile, and a minimum data capture can be set
with `data.thresh`. Wind direction is averaged correctly as a vector.

``` r

monthly <- timeAverage(mydata, avg.time = "month")
head(monthly)
#> # A tibble: 6 × 10
#>   date                   ws     wd   nox   no2    o3  pm10   so2    co  pm25
#>   <dttm>              <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl> <dbl>
#> 1 1998-01-01 00:00:00  5.09 201.    168.  42.2  4.35  29.2  5.18  1.95  NA  
#> 2 1998-02-01 00:00:00  4.26 232.    284.  58.3  2.49  40.2  9.65  2.90  NA  
#> 3 1998-03-01 00:00:00  4.67 255.    194.  49.7  5.29  32.7  8.98  2.05  NA  
#> 4 1998-04-01 00:00:00  4.20 223.    177.  47.9  8.81  28.9  6.60  1.78  NA  
#> 5 1998-05-01 00:00:00  3.46   3.48  122.  43.7  9.46  32.5  5.02  1.25  21.0
#> 6 1998-06-01 00:00:00  4.93 234.    197.  47.1  5.51  33.0  6.30  2.05  20
```

> **Learn more:** [Utility
> functions](https://openair-project.github.io/book/sections/utilities/utility-functions.html).

## Common arguments

Most openair functions share a set of arguments that work in the same
way. Learning these once makes the whole package easier to use.

- `pollutant`: the column(s) to analyse. Many functions accept several,
  e.g., `pollutant = c("nox", "no2")`.
- `type`: splits the data into panels (see below).
- `avg.time` and `statistic`: average the data before plotting, as in
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md).
- `cols`: the colours to use. This can be a named palette, such as
  `"viridis"`, `"jet"` or `"greyscale"`, or a vector of your own
  colours. See
  [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
  for the options.
- `key.position`: where to put the legend (`"top"`, `"bottom"`,
  `"left"`, `"right"` or `"none"`).
- `auto.text`: when `TRUE` (the default), labels are formatted
  automatically, so `"nox"` becomes NO_(x) and `"pm25"` becomes
  PM_(2.5).

### The `type` argument

`type` is one of the most useful ideas in openair. It splits the data
into groups and draws one panel for each, which makes it easy to see how
relationships change over time or with other conditions. Built-in
options include:

- Time-based: `"year"`, `"month"`, `"monthyear"`, `"season"`,
  `"seasonyear"`, `"weekday"`, `"weekend"`, `"hour"`, `"daylight"` and
  `"dst"`.
- `"wd"`: splits the data into eight wind direction sectors (N, NE, E,
  and so on).
- Any other column in your data: a categorical column (e.g., `"site"`)
  is used as-is, and a numeric column is split into quantiles (four by
  default; see `n.levels`).

For example,
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
shows mean nitrogen oxides (NO_(x)) by hour of the day and day of the
week. Adding `type = "season"` gives one panel per season:

``` r

trendLevel(mydata, pollutant = "nox", x = "hour", y = "weekday", type = "season")
```

![](openair_files/figure-html/type-example-1.png)

`type` can take up to two values (only one for some functions), to give
a grid of panels, e.g., `type = c("season", "weekend")`. The
[`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
function does the same splitting directly on your data, if you want to
use the groups in your own analysis.

## Time series and trends

[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
plots one or more variables over time. Here are daily means for 2003,
with each pollutant in its own panel:

``` r

timePlot(
  selectByDate(mydata, year = 2003),
  pollutant = c("nox", "no2", "o3"),
  avg.time = "day",
  scales = "free_y"
)
```

![](openair_files/figure-html/time-plot-1.png)

[`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
shows daily values laid out as a calendar, which is useful for seeing
patterns across weeks and picking out particular episodes:

``` r

calendarPlot(mydata, pollutant = "o3", year = 2003)
```

![](openair_files/figure-html/calendar-plot-1.png)

[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
shows how concentrations vary by hour of the day, day of the week and
month of the year, with confidence intervals in the mean. These patterns
often say a lot about where pollution comes from; road traffic, for
example, gives a clear weekday rush-hour pattern.

``` r

timeVariation(mydata, pollutant = c("nox", "no2"))
```

![](openair_files/figure-html/time-variation-1.png)

For longer-term trends,
[`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
fits a flexible smooth trend to monthly means, while
[`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md)
estimates a linear trend and its significance, optionally after removing
the seasonal cycle:

``` r

TheilSen(mydata, pollutant = "o3", deseason = TRUE)
```

![](openair_files/figure-html/theil-sen-1.png)

> **Learn more:** [Time series
> plots](https://openair-project.github.io/book/sections/trend-analysis/time-plot.html),
> [Calendar
> plots](https://openair-project.github.io/book/sections/trend-analysis/calendar-plot.html),
> [Temporal
> variations](https://openair-project.github.io/book/sections/trend-analysis/time-variation.html),
> [Trend heat
> maps](https://openair-project.github.io/book/sections/trend-analysis/trend-level.html),
> [Smooth
> trends](https://openair-project.github.io/book/sections/trend-analysis/smooth-trend.html)
> and [Theil-Sen
> trends](https://openair-project.github.io/book/sections/trend-analysis/theil-sen.html).

## Directional analysis

Combining pollution data with wind speed and direction is one of the
most powerful ways of understanding where pollution comes from, and is
an area where openair is particularly strong.

[`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
summarises wind conditions, and
[`pollutionRose()`](https://openair-project.github.io/openair/reference/pollutionRose.md)
does the same for a pollutant, showing which wind directions are
associated with high concentrations:

``` r

windRose(mydata)
```

![](openair_files/figure-html/wind-rose-1.png)

``` r

pollutionRose(mydata, pollutant = "nox")
```

![](openair_files/figure-html/pollution-rose-1.png)

[`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
goes further. It shows how concentrations vary with both wind speed (the
distance from the centre) and wind direction, as a smooth surface.
Different sources leave distinctive patterns: a nearby ground-level
source such as a road shows high concentrations at low wind speeds,
while a tall stack shows high concentrations at higher wind speeds, when
the plume is brought down to the ground.

``` r

polarPlot(mydata, pollutant = "so2")
```

![](openair_files/figure-html/polar-plot-1.png)

> **Learn more:** [Wind and pollution
> roses](https://openair-project.github.io/book/sections/directional-analysis/wind-roses.html),
> [Polar
> plots](https://openair-project.github.io/book/sections/directional-analysis/polar-plots.html),
> [Percentile
> roses](https://openair-project.github.io/book/sections/directional-analysis/percentile-roses.html),
> [Polar
> annulus](https://openair-project.github.io/book/sections/directional-analysis/polar-annulus.html)
> and [Trajectory
> analysis](https://openair-project.github.io/book/sections/directional-analysis/trajectory-analysis.html).
> The [openairmaps](https://openair-project.github.io/openairmaps/)
> package can place these plots on interactive maps.

## Relationships between variables

[`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)
is a flexible scatter plot, with options for averaging, fitting lines,
and colouring points by a third variable. It also handles large datasets
well with `method = "hexbin"`:

``` r

scatterPlot(mydata, x = "nox", y = "no2", method = "hexbin", cols = "viridis")
```

![](openair_files/figure-html/scatter-plot-1.png)

[`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
shows the correlation between every pair of variables, grouping those
that behave similarly:

``` r

corPlot(mydata)
```

![](openair_files/figure-html/cor-plot-1.png)

> **Learn more:** [Scatter
> plots](https://openair-project.github.io/book/sections/utilities/scatter-plot.html).

## Model evaluation

openair can also compare model predictions against measurements.
[`modStats()`](https://openair-project.github.io/openair/reference/modStats.md)
calculates a range of common statistics (e.g., the fraction of
predictions within a factor of two, mean bias and correlation), and
[`TaylorDiagram()`](https://openair-project.github.io/openair/reference/TaylorDiagram.md)
and
[`conditionalQuantile()`](https://openair-project.github.io/openair/reference/conditionalQuantile.md)
summarise model performance graphically. `mydata` does not include model
output, so these are not shown here.

> **Learn more:** [Model
> evaluation](https://openair-project.github.io/book/sections/model-evaluation/mod-stats.html),
> [Taylor
> diagrams](https://openair-project.github.io/book/sections/model-evaluation/taylor-diagram.html)
> and [Conditional
> quantiles](https://openair-project.github.io/book/sections/model-evaluation/conditional-quantiles.html).

## Working with openair output

Every openair plotting function returns an “openair object”: a list
containing the `plot`, the `data` used to make it, and the `call` that
created it. Use `plot = FALSE` to create the object without drawing it.

``` r

out <- trendLevel(mydata, pollutant = "nox", plot = FALSE)
names(out)
#> [1] "plot" "data" "call"
head(out$data)
#> # A tibble: 6 × 4
#>   month hour    nox     n
#>   <ord> <ord> <dbl> <int>
#> 1 Jan   0     152.    246
#> 2 Jan   1     121.    240
#> 3 Jan   2     104.    244
#> 4 Jan   3      98.5   246
#> 5 Jan   4      93.3   246
#> 6 Jan   5     106.    246
```

The data are often useful in their own right, e.g., the averages behind
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
or
[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md),
or the modelled surface from
[`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md).

The plots are made with [ggplot2](https://ggplot2.tidyverse.org/), so
you can modify them with ggplot2 functions, and save them with
[`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html):

``` r

out$plot +
  ggplot2::labs(title = "NOx at Marylebone Road")
```

![](openair_files/figure-html/ggplot-1.png)

``` r

ggplot2::ggsave("trend-level.png", out, width = 7, height = 5)
```

Functions that draw several plots, such as
[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md),
store each one separately, so that you can use
`plot(out, subset = "hour")` to show a single panel.

> **Learn more:** [Customising openair
> plots](https://openair-project.github.io/book/sections/appendices/appendix-annotate.html)
> and [Colour
> palettes](https://openair-project.github.io/book/sections/appendices/appendix-colours.html).

## Where next?

This article only scratches the surface. To go further:

- The [openair book](https://openair-project.github.io/book/) covers
  every function in detail, with many more examples and ideas for
  applying them.
- The [function
  reference](https://openair-project.github.io/openair/reference/)
  documents every function and argument. In R, use `?` (e.g.,
  [`?polarPlot`](https://openair-project.github.io/openair/reference/polarPlot.md)).
- The wider openair toolkit includes
  [worldmet](https://openair-project.github.io/worldmet/) for
  meteorological data,
  [openairmaps](https://openair-project.github.io/openairmaps/) for
  interactive maps, and
  [deweather](https://openair-project.github.io/deweather/) for removing
  the effect of the weather from air quality data.
- If you get stuck, see [Getting
  help](https://openair-project.github.io/book/sections/appendices/appendix-gethelp.html).
