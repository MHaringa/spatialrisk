# Exposure and hazard modelling

## Independent building blocks

Exposure preparation, hazard metadata and spatial extraction answer
different questions. `spatialrisk` keeps them separate: an exposure
remains an ordinary `sf` object, while a hazard layer combines a `terra`
raster with metadata. Neither object is a catastrophe event or loss
model. This example uses only small synthetic data and needs no internet
access.

``` r

library(spatialrisk)
library(sf)
library(terra)
```

## Prepare a portfolio

The four locations below carry EUR 400,000 of total sum insured.
Coordinates in a data frame use EPSG:4326 unless another input `crs` is
specified. The `lon` and `lat` arguments can also name projected x/y
columns.

``` r

portfolio <- data.frame(
  exposure_id = 1:4,
  location_id = paste0("location-", 1:4),
  lon = c(6.25, 6.75, 6.25, 6.75),
  lat = c(53.75, 53.75, 53.25, 53.25),
  sum_insured = rep(100000, 4),
  currency = "EUR",
  occupancy = c("residential", "office", "retail", "residential")
)
exposure <- prepare_exposure(portfolio)
exposure
#> Simple feature collection with 4 features and 7 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 6.25 ymin: 53.25 xmax: 6.75 ymax: 53.75
#> Geodetic CRS:  WGS 84
#>   exposure_id location_id  lon   lat sum_insured currency   occupancy
#> 1           1  location-1 6.25 53.75       1e+05      EUR residential
#> 2           2  location-2 6.75 53.75       1e+05      EUR      office
#> 3           3  location-3 6.25 53.25       1e+05      EUR      retail
#> 4           4  location-4 6.75 53.25       1e+05      EUR residential
#>             geometry
#> 1 POINT (6.25 53.75)
#> 2 POINT (6.75 53.75)
#> 3 POINT (6.25 53.25)
#> 4 POINT (6.75 53.25)
```

All original attributes and rows are retained. `exposure_id` must be
unique when supplied; otherwise it is generated in row order. Multiple
exposures can share a location or policy. No insurance attributes are
mandatory for spatial extraction, so a minimal table of coordinates is
also sufficient.

## Assess data quality

[`check_exposure()`](https://mharinga.github.io/spatialrisk/reference/check_exposure.md)
returns a data frame, making it suitable for automated quality checks as
well as manual inspection.

``` r

report <- check_exposure(exposure)
report[, c("check", "severity", "n_affected", "passed")]
#>                     check severity n_affected passed
#> 1            column_names    error          0   TRUE
#> 2                     crs    error          0   TRUE
#> 3           geometry_type    error          0   TRUE
#> 4          geometry_empty    error          0   TRUE
#> 5    coordinate_dimension    error          0   TRUE
#> 6     coordinates_missing    error          0   TRUE
#> 7  coordinates_non_finite    error          0   TRUE
#> 8        coordinate_range    error          0   TRUE
#> 9    exposure_id_presence     info          0   TRUE
#> 10       exposure_id_type    error          0   TRUE
#> 11    exposure_id_missing    error          0   TRUE
#> 12  exposure_id_duplicate    error          0   TRUE
#> 13       sum_insured_type    error          0   TRUE
#> 14    sum_insured_missing  warning          0   TRUE
#> 15   sum_insured_negative    error          0   TRUE
#> 16 sum_insured_non_finite    error          0   TRUE
#> 17       currency_missing  warning          0   TRUE

incomplete <- portfolio
incomplete$sum_insured[1] <- NA_real_
report <- check_exposure(incomplete)
report[!report$passed, ]
#>                  check severity n_affected passed
#> 13 sum_insured_missing  warning          1  FALSE
#>                                                         message
#> 13 sum_insured contains missing amounts; these are not imputed.
```

Missing monetary amounts or currency information are warnings, not a
reason to discard a location. Invalid coordinates, duplicated
identifiers, negative amounts and inconsistent supplied validity dates
are errors.
[`prepare_exposure()`](https://mharinga.github.io/spatialrisk/reference/prepare_exposure.md)
stops on errors but does not remove or impute records. Missing validity
endpoints are treated as open-ended intervals.

## Construct a synthetic flood hazard

The raster values are inundation depths in metres. A measured zero means
no inundation at that cell; `NA` would mean unknown or missing
intensity.

``` r

r <- rast(nrows = 2, ncols = 2, xmin = 6, xmax = 7,
          ymin = 53, ymax = 54, crs = "EPSG:4326")
values(r) <- c(0, 0.5, 1, 2)
names(r) <- "depth"

flood <- hazard_layer(
  r, peril = "flood", intensity_measure = "depth", unit = "m",
  scenario_id = "synthetic_flood_rp200", return_period = 200,
  source = "Synthetic illustration"
)
print(flood)
#> <spatialrisk_hazard>
#>   peril: flood
#>   intensity_measure: depth
#>   unit: m
#>   scenario_id: synthetic_flood_rp200
#>   return_period: 200
#>   source: Synthetic illustration
#>   data_type: continuous
#>   dimensions: 2 rows x 2 columns x 1 layers
#>   extent (xmin, xmax, ymin, ymax): 6, 7, 53, 54
#>   resolution: 0.5 x 0.5
#>   CRS: EPSG:4326 WGS 84
```

The return period describes the supplied hazard map. It does not by
itself define the annual probability of a spatially coherent catastrophe
event. Units and intensity measures are descriptive metadata, not
automatic conversion rules. The same constructor can describe hail
diameter, wind gust speed or other user-supplied intensity measures.

For real applications,
[`read_hazard()`](https://mharinga.github.io/spatialrisk/reference/read_hazard.md)
opens a file through
[`terra::rast()`](https://rspatial.github.io/terra/reference/rast.html)
without reading its entire contents into memory:

``` r

flood <- read_hazard(
  "flood_depth_rp200.tif", peril = "flood", intensity_measure = "depth",
  unit = "m", return_period = 200
)
```

GeoTIFF and NetCDF support depends on the local terra/GDAL installation.
For NetCDF with multiple subdatasets, select the intended dataset in
terra or use a GDAL dataset string. No data provider, catalogue or
download is required.

## Extract hazard intensity

``` r

result <- exposure |>
  add_hazard_intensity(flood, output_col = "flood_depth")

st_drop_geometry(result)[, c("exposure_id", "sum_insured", "flood_depth")]
#>   exposure_id sum_insured flood_depth
#> 1           1       1e+05         0.0
#> 2           2       1e+05         0.5
#> 3           3       1e+05         1.0
#> 4           4       1e+05         2.0
stopifnot(identical(as.numeric(result$flood_depth), c(0, 0.5, 1, 2)))
stopifnot(sum(result$sum_insured) == 400000)
```

The default `method = "simple"` takes the value of the containing cell.
`method = "bilinear"` interpolates suitable continuous rasters using
terra’s interpolation rules. Bilinear interpolation is rejected for
categorical hazard layers or rasters with category tables. Missing
values and locations outside the raster remain `NA`; they are never
replaced by zero.

A plain `SpatRaster` can be passed directly when metadata are
unnecessary. For multiple layers, select one explicitly by name or
index:

``` r

stack <- c(r, r * 10)
names(stack) <- c("depth", "alternative")
alternative <- add_hazard_intensity(exposure, stack,
                                    output_col = "alternative_depth",
                                    layer = "alternative")
alternative$alternative_depth
#> [1]  0  5 10 20
```

### Coordinate reference systems

`sf` input carries its own CRS; it must not be overwritten with the
default EPSG:4326 argument. Extraction temporarily transforms only the
point geometry when needed, not the raster. The returned exposure stays
in its original CRS.

``` r

projected <- st_transform(exposure, 28992)
projected_result <- projected |>
  prepare_exposure() |>
  add_hazard_intensity(flood, output_col = "flood_depth")
stopifnot(st_crs(projected_result) == st_crs(projected))
projected_result$flood_depth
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
#> [1] "synthetic_flood_rp200"
#> 
#> attr(,"spatialrisk_hazard_metadata")$return_period
#> [1] 200
#> 
#> attr(,"spatialrisk_hazard_metadata")$source
#> [1] "Synthetic illustration"
#> 
#> attr(,"spatialrisk_hazard_metadata")$date
#> NULL
#> 
#> attr(,"spatialrisk_hazard_metadata")$data_type
#> [1] "continuous"
```

## Assign geographical risk zones

These synthetic zones could be replaced by user-supplied administrative,
postcode or other reporting polygons. No proprietary boundaries are
bundled.

``` r

zone_rectangle <- function(xmin, xmax) {
  st_as_sfc(st_bbox(c(xmin = xmin, xmax = xmax, ymin = 53, ymax = 54),
                     crs = st_crs(4326)))
}
zones <- st_sf(code = c("001", "002"),
               geometry = c(zone_rectangle(6, 6.5), zone_rectangle(6.5, 7)))
result <- result |>
  add_risk_zone(zones, zone_id = "code", output_col = "reporting_zone")
result$reporting_zone
#> [1] "001" "002" "001" "002"
```

Zone identifiers are character values, preserving supplied leading
zeros. Unmatched points receive `NA`. A point intersecting different
zone identifiers causes an error, including on shared boundaries: the
function never duplicates exposures or chooses a zone silently. Features
with the same identifier can represent parts of a single zone. A default
boundary tolerance of `1e-7` metres protects against numerical rounding
at polygon edges. Set `boundary_tolerance = 0` to use only the
underlying `sf` intersection predicate.

## Visualise hazard and exposure

The map shows the synthetic raster, the reporting-zone division and the
four insured locations. The locations remain in the same order as the
portfolio.

``` r

plot(r, col = hcl.colors(20, "Blues 3", rev = TRUE),
     main = "Flood hazard and exposure locations")
plot(st_geometry(zones), add = TRUE, border = "grey40", lwd = 1)
plot(st_geometry(result), add = TRUE, pch = 21, bg = "white", cex = 1.2)
text(result$lon, result$lat, labels = result$exposure_id, pos = 3, cex = 0.8,
     col = ifelse(result$flood_depth >= 1, "white", "black"))
```

![Synthetic flood depth in metres and exposure
locations.](exposure-hazard-modelling_files/figure-html/hazard-map-1.png)

Synthetic flood depth in metres and exposure locations.

The result works with existing `spatialrisk` reporting functions:

``` r

zone_totals <- summarise_points_by_polygon(zones, result, "sum_insured",
                                           outside = "ignore")
st_drop_geometry(zone_totals)
#>   code sum_insured_sum
#> 1  001           2e+05
#> 2  002           2e+05
```

An interactive exposure map is also available when `mapview` is
installed:

``` r

map_points(result, value = "flood_depth")
```

## Multiple hazards and further analysis

Functions can be chained with different output names while keeping a
normal `sf` dataset:

``` r

hail <- hazard_layer(r * 10, "hail", "diameter", "mm",
                      source = "Synthetic illustration")
windstorm <- hazard_layer(r * 20, "windstorm", "gust", "m/s",
                           source = "Synthetic illustration")
multi_hazard <- result |>
  add_hazard_intensity(hail, output_col = "hail_diameter") |>
  add_hazard_intensity(windstorm, output_col = "wind_speed")
st_drop_geometry(multi_hazard)[, c("exposure_id", "flood_depth", "hail_diameter", "wind_speed")]
#>   exposure_id flood_depth hail_diameter wind_speed
#> 1           1         0.0             0          0
#> 2           2         0.5             5         10
#> 3           3         1.0            10         20
#> 4           4         2.0            20         40
```

Hazard intensity is not damage or insured loss. Vulnerability, policy
terms, event dependence and reinsurance require additional modelling
choices and are outside these building blocks. Large file-backed rasters
can be queried without converting the raster to a table or resampling
it; extraction is vectorised across the exposure locations.
