# Create interactive point map

Creates an interactive map for a data.frame containing point
coordinates, optionally colored by a selected variable.

## Usage

``` r
map_points(
  data,
  value = NULL,
  x = "lon",
  y = "lat",
  crs = 4326,
  at = NULL,
  layer_name = NULL,
  ...,
  basemaps = c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery"),
  point_size = 3.5,
  point_alpha = 0.65,
  palette = "viridis",
  lon = lifecycle::deprecated(),
  lat = lifecycle::deprecated()
)
```

## Arguments

- data:

  A data.frame containing coordinate columns, or an `sf` object with
  non-empty XY POINT geometries.

- value:

  A string giving the name of the column in `data` to be visualized. If
  `NULL`, points are mapped without a color variable.

- x:

  A string with the name of the first coordinate column (longitude or
  projected x). Default is `"lon"`. Coordinates are interpreted in `crs`
  (EPSG:4326 by default). Ignored for `sf` input.

- y:

  A string with the name of the second coordinate column (latitude or
  projected y). Default is `"lat"`. Coordinates must use the same input
  `crs` as `x`. Ignored for `sf` input.

- crs:

  Input CRS as an EPSG code, character definition, or
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
  object. Defaults to `4326` for plain data frames. `sf` inputs use
  their geometry CRS automatically; explicit conflicting CRS arguments
  are rejected.

- at:

  Optional numeric vector; breakpoints used for visualization.

- layer_name:

  Optional layer name passed to `mapview`.

- ...:

  Additional arguments passed to
  [`mapview::mapview()`](https://r-spatial.github.io/mapview/reference/mapView.html).
  The mapview arguments `cex`, `alpha.regions`, and `col.regions`
  override `point_size`, `point_alpha`, and `palette`, respectively.
  Points have no outline by default; supply `lwd` to change the outline
  width. Markers gain a thin white outline on `"OpenStreetMap"` and
  `"Esri.WorldImagery"`; switching to other basemaps restores the
  original style. Maps use Leaflet canvas rendering by default so this
  also works when mapview is configured to use FlatGeobuf or WebGL.
  Global mapview settings are restored after rendering. Supply
  `canvas = FALSE` for SVG rendering. An explicit `gl = TRUE` uses WebGL
  instead and bypasses the automatic basemap outlines.

- basemaps:

  Character vector of basemap providers. The first provider is shown
  initially; the others are available in the layer control. Defaults to
  `"Esri.WorldGrayCanvas"`, `"OpenStreetMap"`, and
  `"Esri.WorldImagery"`. Passed to
  [`mapview::mapview()`](https://r-spatial.github.io/mapview/reference/mapView.html).

- point_size:

  A positive number giving the point radius in screen pixels. Default is
  `3.5`; the size is constant across records.

- point_alpha:

  Point fill opacity between `0` (transparent) and `1` (opaque). Default
  is `0.65`.

- palette:

  A palette name from
  [`grDevices::hcl.pals()`](https://rdrr.io/r/grDevices/palettes.html),
  a vector of colors, or a function returning `n` colors. Default is
  `"viridis"`.

- lon, lat:

  Deprecated aliases for `x` and `y`. Supplying conflicting names for
  the same coordinate is an error.

## Value

An interactive `mapview` object.

## Examples

``` r
if (FALSE) { # \dontrun{
map_points(Groningen, value = "amount")
map_points(Groningen, value = "amount", basemaps = "OpenStreetMap")
map_points(Groningen, value = "amount", point_size = 4,
           point_alpha = 0.8, palette = "cividis")
} # }
```
