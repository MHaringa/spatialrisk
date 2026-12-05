# Deprecated alias for radius_sum()

\`concentration()\` is deprecated. Use \[radius_sum()\] instead.

## Usage

``` r
concentration(
  sub,
  full,
  value,
  lon_sub = lon,
  lat_sub = lat,
  lon_full = lon,
  lat_full = lat,
  radius = 200,
  display_progress = TRUE,
  result_col = "radius_sum"
)
```

## Arguments

- sub:

  Deprecated. Use `targets` in \[radius_sum()\] instead.

- full:

  Deprecated. Use `reference` in \[radius_sum()\] instead.

- value:

  Column name with values to sum.

- lon_sub:

  Deprecated. Use `lon_targets` instead. Coordinates must be in decimal
  degrees (EPSG:4326). For another CRS, first use
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  with the source CRS as `crs_from` and `crs_to = 4326`.

- lat_sub:

  Deprecated. Use `lat_targets` instead. Coordinates must be in decimal
  degrees (EPSG:4326); see
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for conversion.

- lon_full:

  Deprecated. Use `lon_reference` instead. Coordinates must be in
  decimal degrees (EPSG:4326). For another CRS, first use
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  with the source CRS as `crs_from` and `crs_to = 4326`.

- lat_full:

  Deprecated. Use `lat_reference` instead. Coordinates must be in
  decimal degrees (EPSG:4326); see
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for conversion.

- radius:

  Radius in meters.

- display_progress:

  Deprecated. Use `progress` in
  [`radius_sum()`](https://mharinga.github.io/spatialrisk/reference/radius_sum.md)
  instead.

- result_col:

  Name of the output column.

## Value

See \[radius_sum()\].
