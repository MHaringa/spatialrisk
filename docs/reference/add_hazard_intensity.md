# Add hazard intensity at exposure locations

Extract one raster layer at point exposures without changing their
geometry, CRS, attributes or order.

## Usage

``` r
add_hazard_intensity(
  exposure,
  hazard,
  output_col = "hazard_intensity",
  method = "simple",
  layer = NULL
)
```

## Arguments

- exposure:

  An `sf` object with non-empty XY POINT geometries and a valid CRS, for
  example the output of
  [`prepare_exposure()`](https://mharinga.github.io/spatialrisk/reference/prepare_exposure.md).

- hazard:

  A `spatialrisk_hazard` object or a
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html).
  Metadata are not required for direct raster input.

- output_col:

  Name of a new output column. Existing columns cannot be overwritten.

- method:

  `"simple"` (default), the containing raster cell's value, or
  `"bilinear"` for interpolation of suitable continuous data.
  Categorical hazard metadata or raster category tables prohibit
  bilinear interpolation.

- layer:

  A single layer name or positive integer index. Required when the
  raster has multiple layers. Duplicate layer names require an index.

## Value

A regular `sf` object with one added intensity column, preserving the
original exposure row count, order, geometry, CRS and other attributes.

## Details

Only exposure geometries are temporarily transformed when CRS differ.
The hazard raster is not reprojected or resampled. Extraction is
vectorised with
[`terra::extract()`](https://rspatial.github.io/terra/reference/extract.html)
and can use file-backed rasters. Zero remains a measured zero; missing
raster values and locations outside the raster extent remain `NA`, never
zero. Interpolation and missing neighbour handling follow terra.
Categorical extraction retains terra's labels or codes. No damage, loss
or event probability is calculated. For a
[`hazard_layer()`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md),
the new column carries descriptive hazard metadata used by
[`add_damage_ratio`](https://mharinga.github.io/spatialrisk/reference/add_damage_ratio.md)
to check compatibility. Some table operations can drop this column
attribute; it does not contain the raster itself. Direct raster input
has no supplied hazard metadata.

## See also

[`prepare_exposure`](https://mharinga.github.io/spatialrisk/reference/prepare_exposure.md),
[`hazard_layer`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md),
[`read_hazard`](https://mharinga.github.io/spatialrisk/reference/read_hazard.md)

## Author

Martin Haringa

## Examples

``` r
r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
                 ymin = 53, ymax = 54, crs = "EPSG:4326")
terra::values(r) <- c(0, 0.5, 1, 2)
portfolio <- data.frame(exposure_id = 1:4,
  lon = c(6.25, 6.75, 6.25, 6.75), lat = c(53.75, 53.75, 53.25, 53.25),
  sum_insured = rep(100000, 4), currency = "EUR")
flood <- hazard_layer(r, "flood", "depth", "m", return_period = 200)
result <- portfolio |> prepare_exposure() |>
  add_hazard_intensity(flood, output_col = "flood_depth")
result$flood_depth
#> [1] 0.0 0.5 1.0 2.0
#> attr(,"spatialrisk_hazard_metadata")
#> attr(,"spatialrisk_hazard_metadata")$peril
#> [1] "flood"
#> 
#> attr(,"spatialrisk_hazard_metadata")$intensity_measure
#> [1] "depth"
#> 
#> attr(,"spatialrisk_hazard_metadata")$unit
#> [1] "m"
#> 
#> attr(,"spatialrisk_hazard_metadata")$scenario_id
#> NULL
#> 
#> attr(,"spatialrisk_hazard_metadata")$return_period
#> [1] 200
#> 
#> attr(,"spatialrisk_hazard_metadata")$source
#> NULL
#> 
#> attr(,"spatialrisk_hazard_metadata")$date
#> NULL
#> 
#> attr(,"spatialrisk_hazard_metadata")$data_type
#> [1] "continuous"
#> 
sum(result$sum_insured)
#> [1] 4e+05
```
