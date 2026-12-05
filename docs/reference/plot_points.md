# Deprecated alias for map_points()

\`plot_points()\` is deprecated. Use \[map_points()\] instead.

## Usage

``` r
plot_points(
  df,
  value = NULL,
  lon = "lon",
  lat = "lat",
  crs = 4326,
  at = NULL,
  layer_name = NULL,
  ...
)
```

## Arguments

- df:

  Deprecated. Use `data` instead.

- value:

  Optional column used to colour points.

- lon:

  First coordinate column (longitude or projected x), interpreted in
  `crs` (EPSG:4326 by default). For another input CRS, set `crs`
  accordingly, or first use
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  with the source CRS as `crs_from` and `crs_to = 4326` and then use
  `crs = 4326` here.

- lat:

  Second coordinate column (latitude or projected y), interpreted in the
  same `crs` as `lon`. See
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for CRS conversion.

- crs:

  Coordinate reference system of the input coordinates.

- at:

  Optional break points passed to \[map_points()\].

- layer_name:

  Optional layer name.

- ...:

  Additional arguments passed to \[map_points()\].

## Value

See \[map_points()\].
