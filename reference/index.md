# Package index

## Data import

Import measurements from UK and European monitoring networks, site
metadata, back trajectories and dispersion model output.

- [`importUKAQ()`](https://openair-project.github.io/openair/reference/importUKAQ.md)
  : Import data from the UK Air Pollution Networks
- [`importAURN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  [`importAQE()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  [`importSAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  [`importWAQN()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  [`importNI()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  [`importLocal()`](https://openair-project.github.io/openair/reference/importUKAQ-wrapper.md)
  : Import data from individual UK Air Pollution Networks
- [`importMeta()`](https://openair-project.github.io/openair/reference/importMeta.md)
  : Import monitoring site meta data for UK and European networks
- [`importImperial()`](https://openair-project.github.io/openair/reference/importImperial.md)
  [`importKCL()`](https://openair-project.github.io/openair/reference/importImperial.md)
  : Import data from Imperial College London networks
- [`importEurope()`](https://openair-project.github.io/openair/reference/importEurope.md)
  : Import air quality data from European database until February 2024
- [`importTraj()`](https://openair-project.github.io/openair/reference/importTraj.md)
  : Import pre-calculated HYSPLIT 96-hour back trajectories
- [`importADMS()`](https://openair-project.github.io/openair/reference/importADMS.md)
  : CERC Atmospheric Dispersion Modelling System (ADMS) data import
  function(s) for openair

## Data handling

Functions for selecting, averaging and smoothing time series data.

### Selection and splitting

Select data by date or by runs above a threshold, pad missing time
steps, and split data into groups for use with `type`.

- [`selectByDate()`](https://openair-project.github.io/openair/reference/selectByDate.md)
  : Subset a data frame based on date
- [`selectRunning()`](https://openair-project.github.io/openair/reference/selectRunning.md)
  : Function to extract run lengths greater than a threshold
- [`splitByDate()`](https://openair-project.github.io/openair/reference/splitByDate.md)
  : Divide up a data frame by time
- [`datePad()`](https://openair-project.github.io/openair/reference/datePad.md)
  : Pad a time-series dataframe and optionally fill values by block
- [`cutData()`](https://openair-project.github.io/openair/reference/cutData.md)
  : Function to split data in different ways for conditioning

### Averaging and summary statistics

Calculate time averages and percentiles with data capture thresholds and
vector-averaged wind direction, and annual air quality statistics.

- [`timeAverage()`](https://openair-project.github.io/openair/reference/timeAverage.md)
  : Function to calculate time averages for data frames
- [`calcPercentile()`](https://openair-project.github.io/openair/reference/calcPercentile.md)
  : Calculate percentile values from a time series
- [`aqStats()`](https://openair-project.github.io/openair/reference/aqStats.md)
  : Calculate summary statistics for air pollution data by year
- [`binData()`](https://openair-project.github.io/openair/reference/bootMeans.md)
  [`bootMeanDF()`](https://openair-project.github.io/openair/reference/bootMeans.md)
  : Bin data, calculate mean and bootstrap confidence interval in the
  mean

### Smoothing and filtering

Rolling statistics, smoothers and filters for time series.

- [`rollingMean()`](https://openair-project.github.io/openair/reference/rollingMean.md)
  : Calculate rolling mean pollutant values
- [`rollingQuantile()`](https://openair-project.github.io/openair/reference/rollingQuantile.md)
  : Calculate rolling quantile pollutant values
- [`GaussianSmooth()`](https://openair-project.github.io/openair/reference/GaussianSmooth.md)
  : Calculate rolling Gaussian smooth of pollutant values
- [`WhittakerSmooth()`](https://openair-project.github.io/openair/reference/WhittakerSmooth.md)
  : Calculate Whittaker-Eilers Smoothing, Interpolation and Baseline
  Determination
- [`kzFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  [`kzaFilter()`](https://openair-project.github.io/openair/reference/kzFilter.md)
  : (Adaptive) Kolmogorov-Zurbenko (KZ) Filter

## Directional analysis

Analyse concentrations by wind speed, wind direction and air mass origin
to characterise sources.

### Wind and pollution roses

Frequency distributions of wind direction and wind speed, and of
concentrations by wind direction.

- [`windRose()`](https://openair-project.github.io/openair/reference/windRose.md)
  : Traditional wind rose plot
- [`pollutionRose()`](https://openair-project.github.io/openair/reference/pollutionRose.md)
  : Pollution rose variation of the traditional wind rose plot
- [`percentileRose()`](https://openair-project.github.io/openair/reference/percentileRose.md)
  : Function to plot percentiles by wind direction
- [`polarFreq()`](https://openair-project.github.io/openair/reference/polarFreq.md)
  : Function to plot wind speed/direction frequencies and other
  statistics

### Polar plots

Bivariate polar plots of concentration by wind speed and direction, and
their variation over time, comparison between periods and clustering.

- [`polarPlot()`](https://openair-project.github.io/openair/reference/polarPlot.md)
  : Function for plotting bivariate polar plots with smoothing
- [`polarAnnulus()`](https://openair-project.github.io/openair/reference/polarAnnulus.md)
  : Bivariate polarAnnulus plot
- [`polarDiff()`](https://openair-project.github.io/openair/reference/polarDiff.md)
  : Polar plots considering changes in concentrations between two time
  periods
- [`polarCluster()`](https://openair-project.github.io/openair/reference/polarCluster.md)
  : K-means clustering of bivariate polar plots

### Trajectories

Plot HYSPLIT back trajectories, calculate gridded source contribution
statistics and cluster trajectories.

- [`trajPlot()`](https://openair-project.github.io/openair/reference/trajPlot.md)
  : Trajectory line plots with conditioning
- [`trajLevel()`](https://openair-project.github.io/openair/reference/trajLevel.md)
  : Trajectory level plots with conditioning
- [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md)
  : Calculate clusters for back trajectories

## Time series and trends

Analyse temporal variation and long-term trends in concentrations.

### Time series

Time series, temporal variation by hour, weekday and month, calendar
plots and heat maps.

- [`timePlot()`](https://openair-project.github.io/openair/reference/timePlot.md)
  : Plot time series, perhaps for multiple pollutants, grouped or in
  separate panels
- [`timeProp()`](https://openair-project.github.io/openair/reference/timeProp.md)
  : Time series plot with categories shown as a stacked bar chart
- [`timeVariation()`](https://openair-project.github.io/openair/reference/timeVariation.md)
  : Temporal variation plots with flexible panel control
- [`calendarPlot()`](https://openair-project.github.io/openair/reference/calendarPlot.md)
  : Plot time series values in a conventional calendar format
- [`trendLevel()`](https://openair-project.github.io/openair/reference/trendLevel.md)
  : Plot heat maps of atmospheric composition data

### Trends

Linear and smooth trend estimates with uncertainty.

- [`TheilSen()`](https://openair-project.github.io/openair/reference/TheilSen.md)
  : Tests for trends using Theil-Sen estimates
- [`smoothTrend()`](https://openair-project.github.io/openair/reference/smoothTrend.md)
  : Calculate nonparametric smooth trends

## Distributions and relationships

Distributions of variables and relationships between them.

- [`scatterPlot()`](https://openair-project.github.io/openair/reference/scatterPlot.md)
  : Flexible scatter plots
- [`corPlot()`](https://openair-project.github.io/openair/reference/corPlot.md)
  : Correlation matrices with conditioning
- [`runRegression()`](https://openair-project.github.io/openair/reference/runRegression.md)
  : Rolling regression for pollutant source characterisation
- [`distPlot()`](https://openair-project.github.io/openair/reference/distPlot.md)
  : Plot the distribution of a variable with conditioning
- [`variationPlot()`](https://openair-project.github.io/openair/reference/variationPlot.md)
  : Variation Plot

## Model evaluation

Compare model predictions with measurements using performance
statistics, Taylor diagrams and conditional quantiles.

- [`modStats()`](https://openair-project.github.io/openair/reference/modStats.md)
  : Calculate common model evaluation statistics
- [`TaylorDiagram()`](https://openair-project.github.io/openair/reference/TaylorDiagram.md)
  : Taylor Diagram for model evaluation with conditioning
- [`conditionalQuantile()`](https://openair-project.github.io/openair/reference/conditionalQuantile.md)
  : Conditional quantile estimates for model evaluation
- [`conditionalEval()`](https://openair-project.github.io/openair/reference/conditionalEval.md)
  : Conditional quantile estimates with additional variables for model
  evaluation

## Plot customisation

Options for controlling openair plots, which are ggplot2 objects.

### Colours

Built-in and user-defined colour schemes.

- [`openColours()`](https://openair-project.github.io/openair/reference/openColours.md)
  [`openColors()`](https://openair-project.github.io/openair/reference/openColours.md)
  : Pre-defined openair colours and definition of user-defined colours

- [`openSchemes()`](https://openair-project.github.io/openair/reference/openSchemes.md)
  :

  List available colour schemes in `openair`

- [`colourOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md)
  [`colorOpts()`](https://openair-project.github.io/openair/reference/colourOpts.md)
  :

  Define `cols` options for `openair` plots

### Plot options

Options for scale breaks, reference lines and wind flow arrows, and
formatting of pollutant names and units.

- [`breakOpts()`](https://openair-project.github.io/openair/reference/breakOpts.md)
  :

  Define `breaks` options for `openair` plots

- [`refOpts()`](https://openair-project.github.io/openair/reference/refOpts.md)
  :

  Define `ref.x` or `ref.y` options for `openair` plots

- [`windflowOpts()`](https://openair-project.github.io/openair/reference/windflowOpts.md)
  :

  Define `windflow` options for `openair` plots

- [`quickText()`](https://openair-project.github.io/openair/reference/quickText.md)
  : Automatic text formatting for openair

## Example data

Hourly air quality and meteorological data from London Marylebone Road,
1998 to 2005.

- [`mydata`](https://openair-project.github.io/openair/reference/mydata.md)
  : Example air quality monitoring data for openair
