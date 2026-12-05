# Transform Coordinates Between Coordinate Reference Systems (CRS)

Transform coordinate columns in a data.frame from one Coordinate
Reference System (CRS) to another using `sf`.

## Usage

``` r
convert_crs_df(
  df,
  crs_from = 3035,
  crs_to = 4326,
  x_from = "x",
  y_from = "y",
  x_to = "lon",
  y_to = "lat",
  lon_from = lifecycle::deprecated(),
  lat_from = lifecycle::deprecated(),
  lon_to = lifecycle::deprecated(),
  lat_to = lifecycle::deprecated()
)
```

## Arguments

- df:

  A data.frame with two finite numeric coordinate columns and unique,
  non-empty column names. `NULL` is returned unchanged. Objects of class
  `sf` are not accepted; use
  [`sf::st_transform()`](https://r-spatial.github.io/sf/reference/st_transform.html)
  for those objects.

- crs_from:

  Source CRS as an EPSG code, a character CRS definition, or an
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
  object. Default is `3035`.

- crs_to:

  Target CRS in the same formats as `crs_from`. Default is `4326`.

- x_from:

  Name of the input column containing the x coordinate (or longitude for
  a geographic CRS). Default is `"x"`.

- y_from:

  Name of the input column containing the y coordinate (or latitude for
  a geographic CRS). Default is `"y"`.

- x_to:

  Name of the output x-coordinate column. Default is `"lon"`.

- y_to:

  Name of the output y-coordinate column. Default is `"lat"`.

- lon_from, lat_from, lon_to, lat_to:

  Deprecated aliases for `x_from`, `y_from`, `x_to` and `y_to`,
  respectively. Explicit use is softly deprecated. If an alias and its
  preferred argument are both supplied, their values must agree;
  conflicting values cause an error. Previous positional calls retain
  their meaning.

## Value

A data.frame preserving the row order, row names and non-coordinate
columns, with transformed coordinates in `x_to` and `y_to`. An empty
data.frame returns an empty data.frame with the output columns. `NULL`
input returns `NULL` for backwards compatibility.

## Details

The two input coordinate columns are replaced by the output coordinate
columns, which are appended after the other columns. Output names must
be distinct and must not conflict with columns other than the two input
coordinate columns. This allows in-place transformation using the same
input and output names without silently overwriting other data.
Coordinates must be finite before and after transformation.

## Author

Martin Haringa

## Examples

``` r
locations <- data.frame(
  lon = c(6.55, 6.57),
  lat = c(53.23, 53.24),
  amount = c(100, 200)
)
projected <- convert_crs_df(
  locations,
  crs_from = 4326,
  crs_to = 3035,
  x_from = "lon",
  y_from = "lat",
  x_to = "x",
  y_to = "y"
)
projected
#>   amount       x       y
#> 1    100 4090691 3352344
#> 2    200 4092078 3353392
# Generic x/y arguments can name longitude/latitude output columns.
convert_crs_df(
  projected, crs_from = 3035, crs_to = 4326,
  x_from = "x", y_from = "y", x_to = "lon", y_to = "lat"
)
#>   amount  lon   lat
#> 1    100 6.55 53.23
#> 2    200 6.57 53.24
```
