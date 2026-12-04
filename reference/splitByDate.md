# Divide up a data frame by time

This function partitions a data frame up into different time segments.
It produces a new column, named using `name`, that can be used in many
`openair` functions. Note that there must be one more `labels` than
there are `dates`.

## Usage

``` r
splitByDate(
  mydata,
  dates = "1/1/2003",
  labels = NULL,
  right = TRUE,
  name = "split.by",
  format = c("%Y-%m-%d %H:%M:%S", "%Y-%m-%d %H:%M", "%Y-%m-%d",
    "%Y/%m/%d %H:%M:%S", "%Y/%m/%d %H:%M", "%Y/%m/%d",
    "%d/%m/%Y %H:%M:%S", "%d/%m/%Y %H:%M", "%d/%m/%Y")
)
```

## Arguments

- mydata:

  A data frame containing a `date` field in `Date` or `POSIXct` format.

- dates:

  A date or dates to split data by, in increasing order. Can be passed
  as `Date` or `POSIXct` objects, or as character strings in one of the
  formats given by `format`. Character dates are read in the time zone
  of `mydata$date`.

- labels:

  Labels for each time partition. Should always be one more `label` than
  there are `dates`; for example, if `dates = "2020-01-01"`,
  `splitByDate()` requires one label for *before* that date and one
  label for *after*. If `NULL`, the default, labels are generated from
  `dates`. With one date, these are `"before 2020-01-01"` and
  `"after 2020-01-01"`. With several dates, they are like
  `"<= 2020-01-01"`, `"2020-01-01 to 2021-01-01"` and `"> 2021-01-01"`
  (`"<"` and `">="` if `right = FALSE`). Times are only shown if any of
  `dates` are not at midnight.

- right:

  Which partition a time exactly equal to one of `dates` belongs to. If
  `TRUE`, the default, it belongs to the partition *before* the split
  date (i.e., partitions are closed on the right). If `FALSE`, it
  belongs to the partition *after* the split date, which is consistent
  with how `start` is treated in
  [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md).

- name:

  The name to give the new column to identify the periods split.
  Defaults to `"split.by"`.

- format:

  When `dates` are provided as character strings, the format(s) used to
  read them, in [`strptime()`](https://rdrr.io/r/base/strptime.html)
  notation. Formats are tried in order and the first that matches the
  whole string is used. The defaults accept yyyy-mm-dd, yyyy/mm/dd and
  dd/mm/yyyy dates, optionally followed by HH:MM or HH:MM:SS. For
  example, use `format = "%m/%d/%Y"` for US-style dates.

## Value

`mydata` with an additional factor column, named using `name`,
identifying the time period each row falls into.

## Author

David Carslaw

## Examples

``` r
# split data in two, with labels generated from the date
mydata <- splitByDate(mydata, dates = "1/04/2000")
levels(mydata$split.by)
#> [1] "before 2000-04-01" "after 2000-04-01" 

# or give your own labels
mydata <- splitByDate(
  mydata,
  dates = "1/04/2000",
  labels = c("before", "after")
)

# split data into 3 partitions
mydata <- splitByDate(
  mydata,
  dates = c("1/1/2000", "1/3/2003"),
  labels = c("before", "during", "after")
)

# make the split dates the first time in the "after" partitions
mydata <- splitByDate(
  mydata,
  dates = c("2000-01-01", "2003-03-01"),
  labels = c("before", "during", "after"),
  right = FALSE
)

# if you have modelled data - could split into modelled and measured by the
# break date
dummy <- data.frame(
  date = Sys.Date() + (-5:5),
  nox = 100 + seq(-50, 50, 10)
)
splitByDate(
  dummy,
  dates = Sys.Date(),
  labels = c("measured", "modelled"),
  name = "data_type"
)
#>          date nox data_type
#> 1  2026-11-29  50  measured
#> 2  2026-11-30  60  measured
#> 3  2026-12-01  70  measured
#> 4  2026-12-02  80  measured
#> 5  2026-12-03  90  measured
#> 6  2026-12-04 100  measured
#> 7  2026-12-05 110  modelled
#> 8  2026-12-06 120  modelled
#> 9  2026-12-07 130  modelled
#> 10 2026-12-08 140  modelled
#> 11 2026-12-09 150  modelled
```
