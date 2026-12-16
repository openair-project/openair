# Define `ref.x` or `ref.y` options for `openair` plots

This function provides a convenient way to set default options for
`ref.x` or `ref.y` layers in `openair` plots, which show some form of
horizontal or vertical reference line, band, zone or rug. All arguments
besides `label` are recycled to the number of lines, bands, zones or
rugs. Use `method` to choose between them.

## Usage

``` r
refOpts(
  intercept,
  alpha = 1,
  colour = "black",
  linetype = 1,
  linewidth = 0.6,
  label = NULL,
  label_size = 10,
  label_colour = NULL,
  color = NULL,
  label_color = NULL,
  method = c("line", "band", "zone", "rug"),
  side = NULL
)
```

## Arguments

- intercept:

  The axis intercept(s) for the reference lines. Should be numeric,
  dates, or date-times depending on the axis types. Dates can also be
  given as strings in yyyy-mm-dd, yyyy/mm/dd or dd/mm/yyyy format,
  optionally followed by HH:MM or HH:MM:SS, and are read in the time
  zone of the data.

- alpha:

  Numeric value between `0` and `1` specifying the transparency of the
  lines. Default is `1` (fully opaque) for lines and `0.1` for bands.

- colour, color:

  Colour of the lines and/or bands. Default is `"black"`. `colour` and
  `color` are interchangeable, but `colour` is used preferentially if
  both are given.

- linetype:

  Line type. Can be an integer (e.g., `1` for solid, `2` for dashed) or
  a string (e.g., `"solid"`, `"dashed"`). Default is `1` (solid).

- linewidth:

  Numeric value specifying the width of the lines. Default is `0.6` for
  lines and `0` for bands.

- label, label_size, label_colour, label_color:

  `label` takes character string to add a direct label to the reference
  line. For `ref.x` this will be on top of the plot, and for `ref.y`
  this will be on the right hand side. `label_size` and `label_colour`
  set label aesthetics, with the latter defaulting to `colour` if not
  set.

- method:

  One of:

  - `"line"`: horizontal or vertical reference lines at each
    `intercept`.

  - `"band"`: shaded areas between pairs of `intercept` values, e.g.,
    `c(10, 20, 30, 40)` shades 10 to 20 and 30 to 40.

  - `"zone"`: shaded areas between consecutive `intercept` values, e.g.,
    `c(0, 10, 20, 30)` shades 0 to 10, 10 to 20 and 20 to 30. Useful for
    air quality index bands. By default, each zone gets a colour from
    the sequential `"YlOrRd"` palette.

  - `"rug"`: short ticks at the edge of the plot at each `intercept`,
    which mark values without drawing across the data. See `side`.

  Bands and zones can be open-ended: use `-Inf` or `Inf` to shade to the
  edge of the plot, e.g., `c(40, Inf)` or `c("2020-01-01", Inf)`.

- side:

  Which edge of the plot to draw rugs on. For `ref.x`, one of `"bottom"`
  (the default), `"top"` or `"both"`; for `ref.y`, one of `"left"` (the
  default), `"right"` or `"both"`. Only used when `method = "rug"`.

## Value

A list of options that can be passed to the `ref.x` or `ref.y` arguments
of functions like
[`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md).

## Examples

``` r
# `ref.y` can just be a value to plot
timePlot(mydata, avg.time = "month", ref.y = 250, ref.x = "2002/01/01")


# use the `refOpts()` function to customise reference lines
timePlot(
  mydata,
  avg.time = "month",
  ref.y = refOpts(
    c(250, 300),
    alpha = c(0.5, 1),
    colour = c("grey50", "blue"),
    linetype = c(2, 1),
    linewidth = c(1, 2)
  )
)


# use the 'bands' method for shaded areas
timePlot(
  mydata,
  avg.time = "month",
  ref.y = refOpts(
    c(200, 225, 250, 275),
    colour = c("purple", "green"),
    method = "band"
  )
)


# use the 'zone' method for consecutive bands, e.g., for air quality bands;
# `Inf` shades to the edge of the plot
timePlot(
  mydata,
  pollutant = "pm10",
  avg.time = "month",
  ref.y = refOpts(
    c(0, 20, 40, Inf),
    colour = c("green", "orange", "red"),
    method = "zone"
  )
)
```
