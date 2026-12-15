# Automatic text formatting for openair

Formats common pollutant names, units and symbols in plot labels, e.g.,
subscripting the "2" in `"no2"` and showing `"ug/m3"` as micrograms per
cubic metre.

## Usage

``` r
quickText(text, auto.text = TRUE, ...)
```

## Arguments

- text:

  A character vector of labels. Other vectors (e.g., numbers) are shown
  as text.

- auto.text:

  If `TRUE` (the default), `text` is formatted. If `FALSE`, `text` is
  returned unchanged. openair's plotting functions pass their own
  `auto.text` here, so formatting can be turned off for a whole plot.

- ...:

  Not used.

## Value

An expression vector (see
[grDevices::plotmath](https://rdrr.io/r/grDevices/plotmath.html)), with
one element for each string in `text`. If `auto.text = FALSE`, or `text`
is already an expression, `text` is returned unchanged.

## Details

openair's plotting functions use `quickText()` to format their titles,
axis labels, legend titles and strip labels when `auto.text = TRUE`. It
can also be used directly to label other plots (see examples).

## Recognised text

Text is only formatted where it appears as a whole word, so
`"no2 (ug/m3)"` and `"no2_roadside"` are formatted, but `"no3"` and
`"pm100"` are not. Case is ignored, so `"NOx"`, `"nox"` and `"NOX"` are
all formatted the same. Where recognised text overlaps, the longest is
used, e.g., `"pm10"` rather than `"pm1"`.

The text recognised is: `no`, `no2`, `nox`, `nh3`, `co`, `co2`, `so2`,
`h2s`, `ch4`, `o3`, `ozone`, `nmhc`, `pm1`, `pm2.5`, `pm25`, `pm4`,
`pm10`, `pmc`, `pmcoarse`, `pmf`, `pmfine`, `pmtot`, `ws`, `wd`,
`air_temp`, `rh`, `ug/m3`, `ug.m-3`, `ug m-3`, `ugm-3`, `mg/m3`,
`mg.m-3`, `mg m-3`, `mgm-3`, `ng/m3`, `ng.m-3`, `ng m-3`, `ngm-3`,
`g/m3`, `g/kg`, `cm-3`, `umol/m2`, `umol/m2/s`, `m/s`, `m.s-1`, `m s-1`,
`m/s2`, `km/h`, `km/hr`, `km/hour`, `km/h/s`, `km/hr/s`, `km/hour/s`,
`km2`, `g/km`, `g/s`, `g/hr`, `g/hour`, `kW/t`, `degrees`, `degreesC`,
`degreeC`, `deg. C`, `dgrC`, `r2`, `delta`, `tau`.

A line break (`"\n"`) starts a new line in the label.

## Author

Karl Ropkins

David Carslaw

Jack Davison

## Examples

``` r
# formatted axis labels in an openair plot
scatterPlot(mydata, x = "no2", y = "pm10")
#> Warning: Removed 4000 rows containing missing values or values outside the scale range
#> (`geom_point()`).


# ... and without formatting
scatterPlot(mydata, x = "no2", y = "pm10", auto.text = FALSE)
#> Warning: Removed 4000 rows containing missing values or values outside the scale range
#> (`geom_point()`).


# labels for other plots
plot(
  mydata$no2,
  mydata$pm10,
  xlab = quickText("no2 (ug/m3)"),
  ylab = quickText("pm10 (ug/m3)")
)


# several labels at once, e.g., for the labels of a ggplot2 scale, and a
# label over two lines
quickText(c("nox", "pm2.5", "o3\nugm-3"))
#> expression(paste("NO"[x]), paste("PM"[2.5]), paste(atop(displaystyle("O"[3]), 
#>     displaystyle(mu * "g m"^-3))))
```
