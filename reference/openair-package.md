# openair: Tools for the Analysis of Air Pollution Data

Tools to analyse, interpret and understand air pollution data. Data are
typically regular time series and air quality measurement,
meteorological data and dispersion model output can be analysed. The
package is described in Carslaw and Ropkins (2012,
[doi:10.1016/j.envsoft.2011.09.008](https://doi.org/10.1016/j.envsoft.2011.09.008)
) and subsequent papers.

## Details

`openair` is a collection of functions to analyse air quality data, or
more generally atmospheric composition data, from both monitoring and
dispersion modelling. It includes functions for:

- **Accessing data** from several hundred UK monitoring sites, e.g., the
  Automatic Urban and Rural Network (AURN), the Scottish Air Quality
  Network (SAQN) and networks run by Imperial College London (e.g., the
  LAQN). See
  [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  and
  [`importImperial()`](https://openair-project.github.io/openair/reference/importImperial.md).

- **Time series and trend analysis**, e.g.,
  [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md),
  [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md),
  [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  and
  [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md).

- **Directional analysis** to help characterise different sources of
  pollution, e.g.,
  [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  and
  [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md).

- **Trajectory analysis** of HYSPLIT back trajectories, e.g.,
  [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md),
  [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  and
  [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md).

- **Model evaluation**, e.g.,
  [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md)
  and
  [`TaylorDiagram()`](https://openair-project.github.io/openair/reference/TaylorDiagram.md).

- **Manipulating data**, e.g.,
  [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  and
  [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md).

Most functions work in a very straightforward way, but offer many
options for finer control and more in-depth analysis. In particular,
most can split data by season, day of the week, site, and so on, using
the `type` argument (see
[`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)).

The project was initially funded by the UK Natural Environment Research
Council (NERC), with additional support from Defra.

## Input data

Data are typically hourly, although most functions work with other
regular time series. The key requirements are:

- Dates or date-times must be in a column named `date`, in `Date` or
  `POSIXct` format.

- Wind speed and direction are expected in columns named `ws` and `wd`,
  although many functions have `ws` and `wd` arguments to use other
  names. Having meteorological data at the same time resolution as the
  pollutant data greatly enhances what can be done.

- Dates should be in UTC/GMT (or a fixed offset from it), rather than a
  local time with daylight saving time, which can cause problems. Many
  functions give a message if they detect daylight saving time, but not
  all of them check.

The [openair book](https://openair-project.github.io/book/) discusses
these requirements in more detail.

## The `openair` class

As well as generating the plots themselves, `openair` plotting functions
also return an object of class `"openair"`. The object includes three
main components:

- `plot`, the plot itself, usually a `ggplot2` object.

- `data`, the data frame of summarised information used to make the
  plot.

- `call`, the command used to generate the plot.

Some functions return more than one plot or data frame, in which case
`plot` or `data` is a list, and some add further components. For
example,
[`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
returns a list of plots and a list of data frames, one for each panel.

If retained, e.g., using `output <- polarPlot(mydata, "nox")`, this
output can be used to recover the data, reproduce or rework the original
plot or undertake further analysis. The following can be used with
`openair` objects:

- [`print()`](https://rdrr.io/r/base/print.html) and
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) to draw the
  plot, and
  [`ggplot2::ggsave()`](https://ggplot2.tidyverse.org/reference/ggsave.html)
  to save it.

- [`summary()`](https://rdrr.io/r/base/summary.html),
  [`head()`](https://rdrr.io/r/utils/head.html) and
  [`tail()`](https://rdrr.io/r/utils/head.html) to inspect the data.

- `results()`,
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) and
  [`tibble::as_tibble()`](https://tibble.tidyverse.org/reference/as_tibble.html)
  to extract the data.

## References

Most reference details are given under the specific functions. The
principal reference is:

Carslaw, D.C. and K. Ropkins (2012). openair — An R package for air
quality data analysis. Environmental Modelling & Software 27-28, 52-61.
[doi:10.1016/j.envsoft.2011.09.008](https://doi.org/10.1016/j.envsoft.2011.09.008)
.

## See also

The [openair website](https://openair-project.github.io/openair/) for up
to date information on the project, and the [openair
book](https://openair-project.github.io/book/) for thorough
documentation and examples.

## Author

**Maintainer**: David Carslaw <david.carslaw@york.ac.uk>
([ORCID](https://orcid.org/0000-0003-0991-950X))

Authors:

- David Carslaw <david.carslaw@york.ac.uk>
  ([ORCID](https://orcid.org/0000-0003-0991-950X))

- Jack Davison <jack.davison@wsp.com>
  ([ORCID](https://orcid.org/0000-0003-2653-6615))

- Karl Ropkins <K.Ropkins@its.leeds.ac.uk>
  ([ORCID](https://orcid.org/0000-0002-0294-6997))

## Examples

``` r
# draw a wind rose, and keep the output
rose <- windRose(mydata)


# see the call
rose$call
#> windRose(mydata = mydata)

# summarise the data used in the plot
summary(rose)
#>        wd            freqs            calm         panel.fun     mean.wd      
#>  Min.   : 30.0   Min.   : 2601   Min.   :0.3   Length   :12   Min.   :-118.3  
#>  1st Qu.:112.5   1st Qu.: 3284   1st Qu.:0.3   N.unique : 1   1st Qu.:-118.3  
#>  Median :195.0   Median : 4619   Median :0.3   N.blank  : 0   Median :-118.3  
#>  Mean   :195.0   Mean   : 5391   Mean   :0.3   Min.nchar: 6   Mean   :-118.3  
#>  3rd Qu.:277.5   3rd Qu.: 6848   3rd Qu.:0.3   Max.nchar: 6   3rd Qu.:-118.3  
#>  Max.   :360.0   Max.   :10802   Max.   :0.3                  Max.   :-118.3  
#>                                                                               
#>       norm       Interval1        Interval2       Interval3    
#>  Min.   : NA   Min.   :0.4253   Min.   :2.393   Min.   :3.579  
#>  1st Qu.: NA   1st Qu.:0.5917   1st Qu.:2.701   1st Qu.:4.332  
#>  Median : NA   Median :0.8066   Median :4.298   Median :6.608  
#>  Mean   :NaN   Mean   :1.0052   Mean   :3.986   Mean   :6.379  
#>  3rd Qu.: NA   3rd Qu.:1.2943   3rd Qu.:4.845   3rd Qu.:7.515  
#>  Max.   : NA   Max.   :2.1664   Max.   :5.391   Max.   :9.576  
#>  NAs    :12                                                    
#>    Interval4     
#>  Min.   : 4.008  
#>  1st Qu.: 5.061  
#>  Median : 7.117  
#>  Mean   : 8.306  
#>  3rd Qu.:10.551  
#>  Max.   :16.644  
#>                  

# extract the data
head(as.data.frame(rose))
#>    wd freqs calm panel.fun mean.wd norm Interval1 Interval2 Interval3 Interval4
#> 1  30  4426  0.3    4.4887  -118.3   NA 0.9891989  4.548466  6.304988  6.819618
#> 2  60  3310  0.3    4.4887  -118.3   NA 0.4653241  2.671762  4.332753  5.100075
#> 3  90  3208  0.3    4.4887  -118.3   NA 0.4252631  2.472997  4.328131  4.942913
#> 4 120  2601  0.3    4.4887  -118.3   NA 0.5546910  2.392875  3.579298  4.007642
#> 5 150  3148  0.3    4.4887  -118.3   NA 0.6039969  2.710282  4.093928  4.850465
#> 6 180  6632  0.3    4.4887  -118.3   NA 0.7103126  3.787307  7.321921 10.218641
```
