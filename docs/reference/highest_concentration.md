# Defunct geohash hotspot search

Geohash searches are no longer supported. For fixed-radius hotspot
detection, use
[`concentration_hotspot()`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md).

## Usage

``` r
highest_concentration(
  df,
  value,
  lon = lon,
  lat = lat,
  lowerbound = NULL,
  radius = 200,
  grid_distance = 25,
  gh_precision = 6,
  display_progress = TRUE
)
```

## Arguments

- df, value, lon, lat:

  Former data arguments. Not evaluated.

- lowerbound, radius, grid_distance, gh_precision, display_progress:

  Former search settings. Not evaluated.

## Value

Always raises a defunct error.

## Author

Martin Haringa
