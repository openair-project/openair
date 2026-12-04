# Optimized Distance matrix based on similarity of trajectory angles

Optimized Distance matrix based on similarity of trajectory angles

## Usage

``` r
distAngle(Lonm, Latm)
```

## Arguments

- Lonm, Latm:

  Matrices of trajectory longitudes and latitudes respectively, with one
  column per trajectory and one row per time step. The last row of the
  first column is taken as the origin. Used by
  [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md).

## Value

A lower-triangular matrix of angle-based distances between each pair of
trajectories.
