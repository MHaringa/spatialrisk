# Convert polygons and multipolygons to minimum enclosing disks

Convert each polygon or multipolygon into its minimum enclosing disk,
represented by a centre point and a radius. All non-geometry attributes
are retained.

## Usage

``` r
polygon_to_disk(x)
```

## Arguments

- x:

  An sf object of valid, non-empty two-dimensional POLYGON or
  MULTIPOLYGON geometries in a suitable projected CRS.

## Value

An sf POINT object with the input CRS and feature order and an
\`object_radius\` column in metres. An existing column of that name is
not overwritten. A multipolygon is treated as one object.

## Details

GEOS constructs the minimum bounding circle. Its symmetric polygonal
rendering is used only to recover its centre; the radius is recomputed
from all original vertices with a small outward rounding guard. The
result is a numerical enclosure, not an area-equivalent disk. Its centre
need not belong to the polygon. Requires the GEOS minimum bounding
circle operation (GEOS 3.8 or later).

## Examples

``` r
p <- sf::st_as_sfc(c("POLYGON ((0 0, 20 0, 20 10, 0 10, 0 0))",
                    "POLYGON ((40 0, 50 0, 50 10, 40 10, 40 0))"), crs = 3857)
objects <- sf::st_sf(weight = c(3, 5), geometry = p)
if (utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") >= 0) {
  disks <- polygon_to_disk(objects)
  upper <- concentration_hotspot(disks, "weight", radius = 15,
                                 object_radius = "object_radius", progress = FALSE)
  lower <- radius_sum(upper$hotspots, objects, "weight", radius = 15,
                      progress = FALSE)$radius_sum
  c(lower = lower, upper = upper$hotspots$weight_sum)
}
#> lower upper 
#>     0     8 
```
