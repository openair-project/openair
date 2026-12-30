# Function to select runs of values meeting a criterion

This is a utility function to select runs of consecutive values that
meet a criterion, such as being above a certain threshold. For example,
for a data frame of hourly NOx values we may want to select all those
hours where the concentration is above 500 for contiguous periods of 5
or more hours.

## Usage

``` r
selectRunning(
  mydata,
  pollutant = "nox",
  criterion = ">",
  run.len = 5L,
  threshold = 500,
  type = NULL,
  name = "criterion",
  result = c("yes", "no"),
  mode = c("flag", "filter"),
  ...
)
```

## Arguments

- mydata:

  A data frame containing a `date` field and at least one numeric column
  to analyse.

- pollutant:

  The name of the numeric column to analyse, e.g., `"nox"`.

- criterion:

  The comparison to make between `pollutant` and `threshold`. One of:
  `">"` (the default), `">="`, `"<"`, `"<="`, `"=="` or `"!="`.

- run.len:

  The minimum number of consecutive values of `pollutant` which must
  meet the `criterion` to be selected.

- threshold:

  The number to compare `pollutant` with, using `criterion`.

- type:

  The way to split the data into groups, which are processed separately.
  Can be anything accepted by
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md),
  such as the name of a column (e.g., `"site"`) or a built-in type
  (e.g., `"season"`). Note that a run ends when the group changes so,
  for example, runs can't continue past midnight when
  `type = "weekday"`. When `type = "hour"`, a run is the same hour on
  consecutive days.

- name:

  The name of the column to be appended to the data frame when
  `mode = "flag"`. If `mydata` already has a column with this name, it
  is replaced.

- result:

  A vector of length 2, defining how to label the rows when
  `mode = "flag"`. The first is the label for rows in a selected run,
  and the second the label for all other rows - e.g., `c("yes", "no")`.

- mode:

  The type of output to return. One of:

  - `"flag"` (the default), which appends a column flagging the rows in
    a selected run.

  - `"filter"`, which only returns the rows in a selected run.

- ...:

  Additional arguments passed to
  [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  for use with `type`.

## Value

A data frame, ordered by `date` (within each site, for example, if used
as a `type`).

## Details

This function is useful, for example, for selecting pollution episodes
from a data frame where concentrations remain elevated for a certain
period of time. It may also be of more general use when analysing air
pollution and atmospheric composition data. For example,
`selectRunning()` could be used to extract continuous periods of
rainfall — which could be important for particle concentrations.

Missing values end a run, as do gaps in the dates. Any gaps are filled
with rows of missing data, so with `mode = "flag"` more rows can be
returned than were supplied.

## Author

David Carslaw

## Examples

``` r
# flag those hours where there are at least 5 consecutive NOx
# concentrations above 500 units
episodes <- selectRunning(mydata, run.len = 5, threshold = 500)

# make a polar plot of those conditions, which shows that those
# conditions are dominated by low wind speeds, not
# in-canyon recirculation
if (FALSE) { # \dontrun{
polarPlot(episodes, pollutant = "nox", type = "criterion")
} # }
```
