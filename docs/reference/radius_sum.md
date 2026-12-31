# Sum values within a radius around target coordinates

Sums reference weights within a fixed radius of each target point.
Reference objects can be points, disks, or polygonal geometries.

## Usage

``` r
radius_sum(
  targets,
  reference,
  value,
  x_targets = "lon",
  y_targets = "lat",
  x_reference = "lon",
  y_reference = "lat",
  radius = 200,
  progress = TRUE,
  result_col = "radius_sum",
  crs_targets = 4326,
  crs_reference = 4326,
  crs = 4326,
  object_radius = NULL,
  lon_targets = lifecycle::deprecated(),
  lat_targets = lifecycle::deprecated(),
  lon_reference = lifecycle::deprecated(),
  lat_reference = lifecycle::deprecated()
)
```

## Arguments

- targets:

  A data.frame of target points for which sums are calculated. Must
  include at least two coordinate columns in `crs_targets`. An `sf`
  POINT object can be supplied instead.

- reference:

  A data.frame containing reference points. Must include at least two
  coordinate columns in `crs_reference` and the value to summarize. An
  `sf` POINT, POLYGON or MULTIPOLYGON object can be supplied instead.

- value:

  A string giving the name of the column in \`reference\` to be summed.

- x_targets:

  A string naming the first target coordinate column (longitude or
  projected x), in `crs_targets`. Default is `"lon"`.

- y_targets:

  A string naming the second target coordinate column (latitude or
  projected y), in `crs_targets`. Default is `"lat"`.

- x_reference:

  A string naming the first reference coordinate column (longitude or
  projected x), in `crs_reference`. Default is `"lon"`.

- y_reference:

  A string naming the second reference coordinate column (latitude or
  projected y), in `crs_reference`. Default is `"lat"`.

- radius:

  Numeric. Radius of the circle in meters. Must be positive (default:
  200).

- progress:

  Logical. Whether to display a progress bar. Default is \`TRUE\`.

- result_col:

  A string giving the name of the output column. Default is
  \`"radius_sum"\`.

- crs_targets:

  Input CRS of `targets`, as an EPSG code, character CRS definition, or
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
  object. Defaults to `crs` for plain data frames; `sf` inputs use their
  stored CRS. Coordinate-column arguments are ignored for `sf` inputs.

- crs_reference:

  Input CRS of `reference`, in the same formats as `crs_targets`, with
  the same default and `sf` behaviour. The two data sets may use
  different CRS definitions. Explicit CRS arguments must agree with any
  `sf` geometry CRS.

- crs:

  Shared input CRS for plain data frames. Default is `4326`. Explicit
  `crs_targets` or `crs_reference` take precedence.

- object_radius:

  Disk radii in metres: one non-negative number, a numeric vector in
  reference row order, or the name of a numeric reference column. `NULL`
  (default) or all zero uses the original point calculation. Do not
  supply this argument with polygonal reference objects.

- lon_targets, lat_targets:

  Deprecated aliases for `x_targets` and `y_targets`. Conflicting
  selectors for the same coordinate are an error.

- lon_reference, lat_reference:

  Deprecated aliases for `x_reference` and `y_reference`.

## Value

A data.frame equal to \`targets\` with an additional numeric column
named by \`result_col\` containing the summed values from \`reference\`.
Target coordinates and column names are preserved in their original CRS.
`sf` targets return an `sf` object with their original geometry.

## Details

This function uses a C++ backend for efficient distance calculations
with Haversine distances when both inputs are geographic. If either
input is projected, Euclidean distances are used in the target CRS when
projected, otherwise in the reference CRS. The other input is aligned to
that CRS only when necessary. Linear units are converted to meters. Use
a projected CRS suitable for distance calculations in the study area.
The legacy point route excludes records at exactly `radius`.

A point score at a centre returned by
[`concentration_hotspot`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md)
need not reproduce the hotspot value, even in the same projected CRS:
the ordinary search uses a closed comparison with a numerical allowance.
Use the hotspot's contributing records to reconcile its reported score.
This function does not verify a bound on the continuous optimum.

The disk and polygon routes use planar distances and include boundary
contact, up to a small floating-point guard. A reference disk
contributes when its centre is within `radius + object_radius` of the
target. If both disk inputs are geographic, project at least one to a
suitable planar CRS first. Polygonal references must be valid, non-empty
2-D geometries in a projected CRS. Their minimum distance to the target
is evaluated without approximating the target circle. A multipart object
contributes its weight at most once. All radii are in metres.

## Author

Martin Haringa

## Examples

``` r
targets <- data.frame(location = c("p1", "p2"),
                      lon = c(6.561561, 6.561398),
                      lat = c(53.21369, 53.21326))

reference <- data.frame(lon = c(6.5614, 6.5620, 6.5630),
                        lat = c(53.2132, 53.2140, 53.2150),
                        amount = c(10, 20, 15))

radius_sum(targets, reference, value = "amount", radius = 100,
           progress = FALSE)
#>   location      lon      lat radius_sum
#> 1       p1 6.561561 53.21369         30
#> 2       p2 6.561398 53.21326         30

# Targets and reference points can use different input CRS definitions.
projected <- convert_crs_df(targets, 4326, 28992,
  x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
radius_sum(projected, reference, "amount", x_targets = "x",
  y_targets = "y", crs_targets = 28992, progress = FALSE)
#>   location        x        y radius_sum
#> 1       p1 233450.2 581424.6         45
#> 2       p2 233440.1 581376.6         30

points_sf <- sf::st_as_sf(reference, coords = c("lon", "lat"), crs = 4326)
radius_sum(points_sf, points_sf, "amount", progress = FALSE)
#> Simple feature collection with 3 features and 2 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 6.5614 ymin: 53.2132 xmax: 6.563 ymax: 53.215
#> Geodetic CRS:  WGS 84
#>   amount               geometry radius_sum
#> 1     10 POINT (6.5614 53.2132)         30
#> 2     20   POINT (6.562 53.214)         45
#> 3     15   POINT (6.563 53.215)         35

centres <- sf::st_transform(points_sf, 28992)
radius_sum(centres, centres, "amount", radius = 30,
           object_radius = c(5, 10, 4), progress = FALSE)
#> Simple feature collection with 3 features and 2 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 233440.3 ymin: 581369.9 xmax: 233543.9 ymax: 581572
#> Projected CRS: Amersfoort / RD New
#>   amount                  geometry radius_sum
#> 1     10 POINT (233440.3 581369.9)         10
#> 2     20   POINT (233479 581459.6)         20
#> 3     15   POINT (233543.9 581572)         15
```
