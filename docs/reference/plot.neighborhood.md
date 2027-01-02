# Defunct plot method for geohash neighbourhood results

Plotting legacy geohash results is no longer supported. Use
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) on a new result
from
[`concentration_hotspot()`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md).

## Usage

``` r
# S3 method for class 'neighborhood'
plot(
  x,
  buffer = 0,
  legend_title = NULL,
  palette = "viridis",
  legend_position = "bottomleft",
  palette_circle = "YlOrRd",
  legend_position_circle = "bottomright",
  legend_title_circle = "Highest concentration",
  providers = c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery"),
  ...
)
```

## Arguments

- x:

  Legacy object of class `neighborhood`.

- buffer, legend_title, palette, legend_position, providers, ...:

  Former map settings. Not evaluated.

- palette_circle, legend_position_circle, legend_title_circle:

  Former circle settings. Not evaluated.

## Value

Always raises a defunct error.

## Author

Martin Haringa
