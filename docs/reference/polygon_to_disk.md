# Convert polygons and multipolygons to minimum enclosing disks

Convert each polygon or multipolygon into one minimum enclosing disk.
Read footprints in batches from an sf object or a GeoPackage and return
their centres and radii, or write them to disk.

## Usage

``` r
polygon_to_disk(
  x,
  layer = NULL,
  output = c("data.frame", "sf", "gpkg"),
  filename = NULL,
  batch_size = 100000L,
  progress = TRUE
)
```

## Arguments

- x:

  An sf object or a path to a GeoPackage. Features must be valid,
  non-empty, two-dimensional POLYGON or MULTIPOLYGON geometries in a
  suitable projected CRS with linear units convertible to metres.

- layer:

  Input GeoPackage layer name. Omit for an sf object or if there is just
  one suitable polygon layer.

- output:

  Return a `"data.frame"` (default), return `"sf"` points, or write a
  `"gpkg"` file. Use `output = "sf"` for the previous behaviour.

- filename:

  Path to a new .gpkg file, required only for `output = "gpkg"`.
  Existing files are not overwritten.

- batch_size:

  Positive integer number of features per batch. This controls temporary
  storage, not the number of rows returned.

- progress:

  If TRUE, print the feature count, percentage complete, elapsed time
  and estimated remaining time after each batch.

## Value

All formats retain the non-geometry attributes and add `object_radius`
in metres. The centre coordinates remain in the input CRS and its
original units.

- `"data.frame"`: one ordinary data frame with additional columns `x`
  and `y`. Retrieve the CRS with `attr(disks, "crs")`.

- `"sf"`: one sf object with POINT geometries in the input CRS.

- `"gpkg"`: the output path, invisibly. The layer `disks` contains POINT
  geometries in the input CRS.

An existing `object_radius` column, or `x` or `y` for data frame output,
causes an error rather than being overwritten. Missing attribute values
are retained. A missing, empty or invalid polygon stops conversion; no
feature is silently discarded.

## Details

Rows follow the input sf order or increasing GeoPackage feature ID.
GeoPackage reads use the indexed primary key, including non-consecutive
IDs. In memory, this key is retained as a character column under its
original name to preserve 64-bit IDs. In a new GeoPackage it remains the
feature ID; use `fid_column_name` in
[`sf::st_read()`](https://r-spatial.github.io/sf/reference/st_read.html)
to expose it as a column.

In-memory results contain all features. To limit memory for both input
and output, supply a GeoPackage path and use `output = "gpkg"`. Batches
are appended to a temporary file in the destination directory.

GEOS (3.8 or later) constructs the minimum bounding circle. Its
symmetric polygonal rendering is used only to recover its centre. The
radius is recomputed from all original vertices with a small outward
rounding guard. This is a numerical enclosure, not an area-equivalent
disk. Its centre need not belong to the polygon.

## Examples

``` r
p <- sf::st_as_sfc(c("POLYGON ((0 0, 20 0, 20 10, 0 10, 0 0))",
                     "POLYGON ((40 0, 50 0, 50 10, 40 10, 40 0))"), crs = 3857)
objects <- sf::st_sf(weight = c(3, 5), geometry = p)
if (utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") >= 0) {
  disks <- polygon_to_disk(objects, progress = FALSE)
  upper <- concentration_hotspot(
    disks, "weight", x = "x", y = "y", crs = attr(disks, "crs"),
    radius = 15, object_radius = "object_radius", progress = FALSE
  )
  lower <- radius_sum(
    upper$hotspots, objects, "weight", radius = 15, x_targets = "x",
    y_targets = "y", crs_targets = attr(disks, "crs"), progress = FALSE
  )$radius_sum
  c(lower = lower, upper = upper$hotspots$weight_sum)
  points <- polygon_to_disk(objects, output = "sf", progress = FALSE)
}
if (FALSE) { # \dontrun{
# Read just one polygon batch at a time; return a single data frame.
disks <- polygon_to_disk("bag.gpkg")
# For larger collections, stream both the input and the output.
polygon_to_disk("bag.gpkg", layer = "buildings", output = "gpkg",
                filename = "building-disks.gpkg")
} # }
```
