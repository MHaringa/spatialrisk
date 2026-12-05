# Assign exposure locations to risk zones

Add geographical zone identifiers without aggregating or duplicating
exposure records.

## Usage

``` r
add_risk_zone(
  exposure,
  zones,
  zone_id,
  output_col = "risk_zone",
  boundary_tolerance = 1e-07
)
```

## Arguments

- exposure:

  An `sf` object with non-empty XY POINT geometries and a known CRS.
  Insurance attributes are not required.

- zones:

  An `sf` POLYGON or MULTIPOLYGON object with valid, non-empty
  geometries and a known CRS.

- zone_id:

  Name of the zone identifier column. Character identifiers preserve
  leading zeros; numeric identifiers are converted to character without
  inferring missing zeros. Missing or blank identifiers are errors.

- output_col:

  Name of a new output column; existing columns cannot be overwritten.

- boundary_tolerance:

  Non-negative finite distance in metres used to recognise numerical
  boundary hits. The default `1e-7` guards against floating-point
  rounding: points this close to a boundary also intersect its zone. Set
  to zero to use only
  [`sf::st_intersects()`](https://r-spatial.github.io/sf/reference/geos_binary_pred.html).

## Value

The original `sf` exposure data with a character zone column. Unmatched
locations have `NA`. Row count, order, attributes, geometry and CRS are
preserved.

## Details

Exposure geometries are temporarily transformed to the zone CRS when
necessary. Boundaries count as intersections. Multiple intersecting
features with the same identifier give one assignment; intersections
with different identifiers, including shared boundaries, cause an error.
No precedence rule is applied to overlapping zones. Empty zone datasets
leave every exposure unmatched. No geographical classification is
bundled.

## See also

[`prepare_exposure`](https://mharinga.github.io/spatialrisk/reference/prepare_exposure.md),
[`summarise_points_by_polygon`](https://mharinga.github.io/spatialrisk/reference/summarise_points_by_polygon.md)

## Author

Martin Haringa

## Examples

``` r
exposure <- prepare_exposure(data.frame(lon = c(6.25, 7.25), lat = 53.5))
boundary <- sf::st_as_sfc(sf::st_bbox(
  c(xmin = 6, xmax = 7, ymin = 53, ymax = 54), crs = sf::st_crs(4326)))
zones <- sf::st_sf(code = "001", geometry = boundary)
add_risk_zone(exposure, zones, zone_id = "code")
#> Simple feature collection with 2 features and 4 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 6.25 ymin: 53.5 xmax: 7.25 ymax: 53.5
#> Geodetic CRS:  WGS 84
#>    lon  lat          geometry exposure_id risk_zone
#> 1 6.25 53.5 POINT (6.25 53.5)           1       001
#> 2 7.25 53.5 POINT (7.25 53.5)           2      <NA>
```
