# Defunct geohash neighbourhood refinement

Geohash refinement is no longer supported. For new hotspot searches, use
[`concentration_hotspot()`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md)
on the original observations.

## Usage

``` r
neighborhood_gh_search(
  hc,
  highest_geohash = 1,
  max.call = 1000,
  verbose = TRUE,
  seed = 1
)
```

## Arguments

- hc, highest_geohash, max.call, verbose, seed:

  Former refinement arguments. Not evaluated.

## Value

Always raises a defunct error.

## Author

Martin Haringa
