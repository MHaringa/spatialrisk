# Convert data.frame to simple features (sf) object

This function converts a data.frame to a simple features (sf) object.

## Usage

``` r
convert_df_to_sf(df, lon = "lon", lat = "lat", crs_from = 4326, crs_to = 3035)
```

## Arguments

- df:

  data.frame containing coordinate columns in `crs_from`.

- lon:

  First coordinate column (longitude or projected x; default: "lon"),
  interpreted in `crs_from` (EPSG:4326 by default). Set `crs_from` to
  the actual source CRS; this function transforms the coordinates
  internally. See
  [`convert_crs_df`](https://mharinga.github.io/spatialrisk/reference/convert_crs_df.md)
  to transform coordinates in a data frame instead.

- lat:

  Second coordinate column (latitude or projected y; default: "lat"),
  interpreted in the same `crs_from` as `lon`.

- crs_from:

  crs of the original coordinate system (default: 4326).

- crs_to:

  crs of the target coordinate system (default: 3035).

## Value

Returns an sf object with the specified coordinate reference system.

## Author

Martin Haringa
