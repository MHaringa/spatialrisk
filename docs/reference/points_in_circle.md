# Deprecated alias for points_within_radius()

\`points_in_circle()\` is deprecated. Use \[points_within_radius()\]
instead.

## Usage

``` r
points_in_circle(
  data,
  lon_center,
  lat_center,
  lon = lon,
  lat = lat,
  radius = 200,
  sort = TRUE
)
```

## Arguments

- data:

  A data.frame containing point coordinates.

- lon_center:

  Longitude of the circle centre in decimal degrees (EPSG:4326). For a
  centre in another CRS, first transform its coordinate data frame with
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  using the source CRS as `crs_from` and `crs_to = 4326`, then extract
  the centre coordinates.

- lat_center:

  Latitude of the circle centre in decimal degrees (EPSG:4326). See
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for CRS conversion.

- lon:

  Column name with longitude in decimal degrees (EPSG:4326). For data in
  another CRS, first use
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  with the source CRS as `crs_from` and `crs_to = 4326`.

- lat:

  Column name with latitude in decimal degrees (EPSG:4326). See
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for CRS conversion.

- radius:

  Radius in meters.

- sort:

  Logical. Whether to sort output by distance.

## Value

See \[points_within_radius()\].
