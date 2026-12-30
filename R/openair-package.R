#' @details `openair` is a collection of functions to analyse air quality data,
#'   or more generally atmospheric composition data, from both monitoring and
#'   dispersion modelling. It includes functions for:
#'
#'   - **Accessing data** from several hundred UK monitoring sites, e.g., the
#'   Automatic Urban and Rural Network (AURN), the Scottish Air Quality Network
#'   (SAQN) and networks run by Imperial College London (e.g., the LAQN). See
#'   [importUKAQ()] and [importImperial()].
#'
#'   - **Time series and trend analysis**, e.g., [timePlot()],
#'   [timeVariation()], [calendarPlot()] and [TheilSen()].
#'
#'   - **Directional analysis** to help characterise different sources of
#'   pollution, e.g., [windRose()] and [polarPlot()].
#'
#'   - **Trajectory analysis** of HYSPLIT back trajectories, e.g., [trajPlot()],
#'   [trajLevel()] and [trajCluster()].
#'
#'   - **Model evaluation**, e.g., [modStats()] and [TaylorDiagram()].
#'
#'   - **Manipulating data**, e.g., [timeAverage()] and [selectByDate()].
#'
#'   Most functions work in a very straightforward way, but offer many options
#'   for finer control and more in-depth analysis. In particular, most can split
#'   data by season, day of the week, site, and so on, using the `type` argument
#'   (see [cutData()]).
#'
#'   The project was initially funded by the UK Natural Environment Research
#'   Council (NERC), with additional support from Defra.
#'
#' @section Input data:
#'
#'   Data are typically hourly, although most functions work with other regular
#'   time series. The key requirements are:
#'
#'   - Dates or date-times must be in a column named `date`, in `Date` or
#'   `POSIXct` format.
#'
#'   - Wind speed and direction are expected in columns named `ws` and `wd`,
#'   although many functions have `ws` and `wd` arguments to use other names.
#'   Having meteorological data at the same time resolution as the pollutant
#'   data greatly enhances what can be done.
#'
#'   - Dates should be in UTC/GMT (or a fixed offset from it), rather than a
#'   local time with daylight saving time, which can cause problems. Many
#'   functions give a message if they detect daylight saving time, but not all of
#'   them check.
#'
#'   The [openair book](https://openair-project.github.io/book/) discusses these
#'   requirements in more detail.
#'
#' @section The `openair` class:
#'
#'   As well as generating the plots themselves, `openair` plotting functions
#'   also return an object of class `"openair"`. The object includes three main
#'   components:
#'
#'   - `plot`, the plot itself, usually a `ggplot2` object.
#'
#'   - `data`, the data frame of summarised information used to make the plot.
#'
#'   - `call`, the command used to generate the plot.
#'
#'   Some functions return more than one plot or data frame, in which case `plot`
#'   or `data` is a list, and some add further components. For example,
#'   [timeVariation()] returns a list of plots and a list of data frames, one for
#'   each panel.
#'
#'   If retained, e.g., using `output <- polarPlot(mydata, "nox")`, this output
#'   can be used to recover the data, reproduce or rework the original plot or
#'   undertake further analysis. The following can be used with `openair`
#'   objects:
#'
#'   - `print()` and `plot()` to draw the plot, and [ggplot2::ggsave()] to save
#'   it.
#'
#'   - `summary()`, `head()` and `tail()` to inspect the data.
#'
#'   - `results()`, `as.data.frame()` and [tibble::as_tibble()] to extract the
#'   data.
#'
#' @references Most reference details are given under the specific functions.
#'   The principal reference is:
#'
#'   Carslaw, D.C. and K. Ropkins (2012). openair --- An R package for air
#'   quality data analysis. Environmental Modelling & Software 27-28, 52-61.
#'   \doi{10.1016/j.envsoft.2011.09.008}.
#'
#' @seealso The [openair website](https://openair-project.github.io/openair/)
#'   for up to date information on the project, and the [openair
#'   book](https://openair-project.github.io/book/) for thorough documentation
#'   and examples.
#'
#' @examples
#' # draw a wind rose, and keep the output
#' rose <- windRose(mydata)
#'
#' # see the call
#' rose$call
#'
#' # summarise the data used in the plot
#' summary(rose)
#'
#' # extract the data
#' head(as.data.frame(rose))
#' @keywords internal
"_PACKAGE"
## usethis namespace: start
#' @importFrom lifecycle deprecated
#' @importFrom Rcpp evalCpp
#' @importFrom rlang %||%
#' @importFrom rlang .data
#' @importFrom rlang :=
## usethis namespace: end
NULL
