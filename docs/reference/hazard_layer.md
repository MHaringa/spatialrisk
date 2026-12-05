# Construct a hazard layer with metadata

Combine a raster and descriptive metadata without reading all raster
values into memory. No event or loss model is implied.

## Usage

``` r
hazard_layer(
  data,
  peril,
  intensity_measure,
  unit,
  scenario_id = NULL,
  return_period = NULL,
  source = NULL,
  date = NULL,
  data_type = "continuous"
)

# S3 method for class 'spatialrisk_hazard'
print(x, ...)
```

## Arguments

- data:

  A
  [`terra::SpatRaster`](https://rspatial.github.io/terra/reference/SpatRaster-class.html)
  with a valid CRS. File-backed rasters remain file-backed. Raster
  stacks are allowed, but extraction requires an explicit layer choice.

- peril:

  Non-empty character scalar describing the peril.

- intensity_measure:

  Non-empty character scalar naming the intensity.

- unit:

  Non-empty character scalar naming its measurement unit.

- scenario_id:

  Optional non-empty character scenario identifier.

- return_period:

  Optional finite, strictly positive numeric scalar, expressed in years.
  This describes the supplied hazard map; it is not automatically an
  annual occurrence probability for a spatially coherent catastrophe
  event.

- source:

  Optional non-empty character description of the data source.

- date:

  Optional reference date as a `Date` or YYYY-MM-DD string.

- data_type:

  Either `"continuous"` or `"categorical"`. Rasters with category tables
  must be declared categorical.

- x:

  A `spatialrisk_hazard` object.

- ...:

  Unused; included for generic compatibility.

## Value

A lightweight S3 `spatialrisk_hazard` list containing the original
raster in `data` and descriptive fields in `metadata`. Metadata apply to
all layers. No values, units or probabilities are converted
automatically. Printing invisibly returns its input.

## See also

[`read_hazard`](https://mharinga.github.io/spatialrisk/reference/read_hazard.md),
[`add_hazard_intensity`](https://mharinga.github.io/spatialrisk/reference/add_hazard_intensity.md)

## Author

Martin Haringa

## Examples

``` r
r <- terra::rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
                 ymin = 53, ymax = 54, crs = "EPSG:4326")
terra::values(r) <- c(0, 0.5, 1, 2)
flood <- hazard_layer(r, peril = "flood", intensity_measure = "depth",
                      unit = "m", return_period = 200)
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
```
