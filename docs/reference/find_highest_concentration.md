# Deprecated alias for concentration_hotspot()

\`find_highest_concentration()\` is deprecated. Use
\[concentration_hotspot()\] instead.

## Usage

``` r
find_highest_concentration(
  df,
  value,
  top_n = 1,
  radius = 200,
  cell_size = 100,
  grid_precision = 1,
  x = "lon",
  y = "lat",
  crs_metric = 3035,
  print_progress = TRUE,
  lon = lifecycle::deprecated(),
  lat = lifecycle::deprecated()
)
```

## Arguments

- df:

  Deprecated wrapper argument.

- value:

  Deprecated wrapper argument.

- top_n:

  Deprecated wrapper argument.

- radius:

  Deprecated wrapper argument.

- cell_size:

  Deprecated wrapper argument.

- grid_precision:

  Deprecated wrapper argument.

- x:

  Deprecated wrapper argument. Longitude column in decimal degrees
  (EPSG:4326). For data in another CRS, first use
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  with the source CRS as `crs_from` and `crs_to = 4326`.

- y:

  Deprecated wrapper argument. Latitude column in decimal degrees
  (EPSG:4326). See
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for CRS conversion.

- crs_metric:

  Deprecated wrapper argument.

- print_progress:

  Deprecated wrapper argument.

- lon, lat:

  Deprecated aliases for `x` and `y`. Supplying conflicting names for
  the same coordinate is an error.

## Value

See \[concentration_hotspot()\].
