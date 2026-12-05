# Map point coordinates to cell indices

Map point coordinates to cell indices.

## Usage

``` r
map_points_to_cells(pts, focal, lon, lat, crs_from, crs_to, r = NULL)
```

## Arguments

- pts:

  data.frame with coordinate columns in `crs_from`.

- focal:

  focal (SpatRaster).

- lon:

  Name of the first coordinate column (longitude or projected x),
  interpreted in `crs_from`. Coordinates are transformed internally to
  `crs_to`; see
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  for data-frame CRS conversion.

- lat:

  Name of the second coordinate column (latitude or projected y),
  interpreted in the same `crs_from` as `lon`.

- crs_from:

  crs from

- crs_to:

  crs to

- r:

  buffer around extent (in units of the crs).

## Author

Martin Haringa
