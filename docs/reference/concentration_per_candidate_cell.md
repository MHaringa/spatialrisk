# Determine the concentrations within the highest focal cells for the current iteration

Determine the concentrations within the highest focal cells for the
current iteration.

## Usage

``` r
concentration_per_candidate_cell(
  candidate_cells,
  dff,
  value,
  size,
  points,
  cache,
  radius,
  crs_metric,
  lon,
  lat
)
```

## Arguments

- candidate_cells:

  data.frame containing cell ids with focal values selected for
  refinement in the current iteration.

- dff:

  data.frame with all observations

- value:

  column name in \`dff\` to find concentrations for.

- size:

  size of cell in meters.

- points:

  number of points per \`size\`.

- cache:

  data.frame containing previously saved highest concentrations.

- radius:

  radius of circle in meters.

- crs_metric:

  metric CRS used for candidate cell coordinates.

- lon:

  Longitude column name in `dff`, in decimal degrees (EPSG:4326). For
  observations in another CRS, first use
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  with the source CRS as `crs_from` and `crs_to = 4326`.

- lat:

  Latitude column name in `dff`, in decimal degrees (EPSG:4326). See
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for CRS conversion.

## Author

Martin Haringa
