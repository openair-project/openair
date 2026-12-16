# Define `windflow` options for `openair` plots

This function provides a convenient way to set default options for
`windflow` layers in `openair` plots, which typically show the mean wind
speed and direction as compass arrows. It returns a list of options that
can be passed to the `windflow` argument of functions like
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md).

## Usage

``` r
windflowOpts(
  limits = c(NA, NA),
  range = c(0.1, 1),
  arrow.angle = 15,
  arrow.length = ggplot2::unit(0.5, "lines"),
  arrow.ends = "last",
  arrow.type = "closed",
  lineend = "butt",
  alpha = 1,
  colour = "black",
  linetype = 1,
  linewidth = 0.5,
  color = NULL,
  legend = FALSE,
  legend.title = NULL,
  windflow = TRUE
)
```

## Arguments

- limits:

  Numeric vector of length 2 specifying the limits for wind speed. An
  `NA` upper limit is the maximum wind speed in the data, and an `NA`
  lower limit is `0`. Wind speeds outside the limits are drawn at the
  nearest limit.

- range:

  Numeric vector of length 2 specifying the range of possible lengths
  (in cm) of the windflow arrows. Arrow length increases linearly with
  wind speed, from `range[1]` at the lower limit to `range[2]` at the
  upper limit; use `range = c(0, ...)` for lengths exactly proportional
  to wind speed. The default is broadly appropriate throughout
  `openair`, but if plots are being saved at different resolutions it
  may be appropriate to tweak this.

- arrow.angle, arrow.length, arrow.ends, arrow.type:

  Passed to the respective arguments of
  [`grid::arrow()`](https://rdrr.io/r/grid/arrow.html); used to control
  various arrow styling options.

- lineend:

  The style of line endings. Options include `"butt"`, `"round"`, and
  `"square"`. Default is `"butt"`.

- alpha:

  Numeric value between 0 and 1 specifying the transparency of the
  lines. Default is 1 (fully opaque).

- colour, color:

  Colour of the lines. Default is `"black"`. `colour` and `color` are
  interchangeable, but `colour` is used preferentially if both are
  given.

- linetype:

  Line type. Can be an integer (e.g., 1 for solid, 2 for dashed) or a
  string (e.g., "solid", "dashed"). Default is 1 (solid).

- linewidth:

  Numeric value specifying the width of the lines. Default is 0.5.

- legend:

  Logical value indicating whether to show a legend for the `windflow`
  arrows, showing the arrow lengths that correspond to different wind
  speeds. Default is `FALSE`. In
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md),
  each panel scales its arrows separately and only one legend is shown,
  so `limits` must also be set to give every panel the same scale (e.g.,
  `limits = c(0, 6)`).

- legend.title:

  Title for the `windflow` legend. If `NULL`, the default, the title
  will be `"ws"`. Like other titles, it is formatted by
  [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  when the plotting function's `auto.text = TRUE` (so `"ws"` appears as
  "wind spd."). Only used when `legend = TRUE`.

- windflow:

  Logical value indicating whether to include the `windflow` layer.
  Default is `TRUE`. Used internally by `openair` functions.

- arrow:

  A [`grid::arrow()`](https://rdrr.io/r/grid/arrow.html) object
  specifying the appearance of the arrows.

## Value

A list of options that can be passed to the `windflow` argument of
functions like
[`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md).

## Examples

``` r

# `windflow` can be `TRUE` to use defaults
trendLevel(mydata, cols = "greyscale", windflow = TRUE)


# use the `windflowOpts()` function to customise arrows
trendLevel(
  mydata,
  cols = "greyscale",
  windflow = windflowOpts(
    colour = "white",
    alpha = 0.8,
    linewidth = 0.25,
    linetype = 2
  )
)


# add a legend showing the wind speeds the arrows represent
trendLevel(
  mydata,
  cols = "greyscale",
  windflow = windflowOpts(legend = TRUE)
)
```
