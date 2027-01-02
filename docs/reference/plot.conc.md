# Defunct plot method for geohash hotspot results

Plotting legacy geohash results is no longer supported. Use
[`plot()`](https://rdrr.io/r/graphics/plot.default.html) on a new result
from
[`concentration_hotspot()`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md).

## Usage

``` r
# S3 method for class 'conc'
plot(
  x,
  grid_points = TRUE,
  legend_title = NULL,
  palette = "viridis",
  legend_position = "bottomleft",
  providers = c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery"),
  ...
)
```

## Arguments

- x:

  Legacy object of class `conc`.

- grid_points, legend_title, palette, legend_position, providers, ...:

  Former plotting arguments. Not evaluated.

## Value

Always raises a defunct error.

## Author

Martin Haringa
