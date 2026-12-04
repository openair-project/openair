# Optimized Euclidean distance for trajectories

Optimized Euclidean distance for trajectories

## Usage

``` r
distEuclid(Am, Bm)
```

## Arguments

- Am, Bm:

  Matrices of trajectory coordinates, with one column per trajectory and
  one row per time step. Used by
  [`trajCluster()`](https://openair-project.github.io/openair/reference/trajCluster.md).

## Value

A lower-triangular matrix of distances between each pair of
trajectories.
