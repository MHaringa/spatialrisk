# Read a raster hazard layer

Read user-supplied raster data with
[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
and attach metadata using
[`hazard_layer()`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md).

## Usage

``` r
read_hazard(file, peril, intensity_measure, unit, ..., layer = NULL)
```

## Arguments

- file:

  A single non-empty raster filename or GDAL dataset string. Formats
  supported by the local terra/GDAL installation, including GeoTIFF and
  NetCDF, can be used. No data catalogue or download is provided.

- peril, intensity_measure, unit:

  Required hazard metadata; see
  [`hazard_layer`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md).

- ...:

  Optional metadata arguments passed to
  [`hazard_layer()`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md).

- layer:

  Optional single layer name or positive integer index to read from the
  opened raster. If omitted, all layers are retained; use `layer` in
  [`add_hazard_intensity()`](https://mharinga.github.io/spatialrisk/reference/add_hazard_intensity.md)
  to choose one for extraction. For NetCDF with multiple subdatasets,
  use a GDAL dataset string or select the intended raster with terra
  before calling
  [`hazard_layer()`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md).

## Value

A `spatialrisk_hazard` object. Reading retains terra's file-backed
behaviour rather than loading the entire raster into memory.

## See also

[`hazard_layer`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md),
[`add_hazard_intensity`](https://mharinga.github.io/spatialrisk/reference/add_hazard_intensity.md)

## Author

Martin Haringa

## Examples

``` r
r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
                 ymin = 53, ymax = 54, crs = "EPSG:4326")
terra::values(r) <- c(0, 0.5, 1, 2)
file <- tempfile(fileext = ".tif")
terra::writeRaster(r, file)
flood <- read_hazard(file, "flood", "depth", "m", return_period = 200)
print(flood)
#> <spatialrisk_hazard>
#>   peril: flood
#>   intensity_measure: depth
#>   unit: m
#>   return_period: 200
#>   data_type: continuous
#>   dimensions: 2 rows x 2 columns x 1 layers
#>   extent (xmin, xmax, ymin, ymax): 6, 7, 53, 54
#>   resolution: 0.5 x 0.5
#>   CRS: EPSG:4326 WGS 84
unlink(file)
```
