# spatialrisk

`spatialrisk` provides tools for fixed-radius spatial aggregation and
concentration analysis in R. The package supports efficient calculations
on spatial point data, including local aggregation, hotspot detection,
and polygon-based summaries. Applications include insurance exposure
analysis and other settings where spatial concentrations of weighted
observations are of interest.

A central problem is to determine where the largest total value can be
captured within a circle of a given radius. Mathematically, this is a
weighted fixed-radius circle-placement problem from computational
geometry. The package provides tools both for evaluating concentrations
around specified locations and for identifying locations of maximum
concentration.

## Main operations

The package focuses on four main operations:

1.  **Fixed-radius aggregation:** identify points and calculate weighted
    sums within a specified radius.
2.  **Hotspot detection:** identify locations with maximum spatial
    concentration.
3.  **Polygon-based aggregation:** summarise point-level values within
    geographic reporting areas.
4.  **Spatial utilities:** support efficient and reproducible spatial
    analysis workflows.

These operations can be combined to support different analytical
workflows without imposing a particular application or modelling
framework. Core distance and aggregation routines are implemented in C++
via Rcpp.

## Quick start

``` r

install.packages("spatialrisk")

# Development version
remotes::install_github("MHaringa/spatialrisk")
```

The package includes an example dataset of spatial point observations in
Groningen, the Netherlands. Each observation has geographic coordinates
and an associated value (`amount`). The dataset is used throughout the
examples to demonstrate spatial aggregation and concentration analysis.

``` r

library(spatialrisk)

points <- Groningen
head(points[, c("lon", "lat", "amount")])
#> # A tibble: 6 × 3
#>     lon   lat amount
#>   <dbl> <dbl>  <dbl>
#> 1  6.57  53.2     24
#> 2  6.55  53.2     33
#> 3  6.57  53.2     48
#> 4  6.56  53.2      7
#> 5  6.57  53.2     16
#> 6  6.56  53.2     28
```

## Find the largest concentration

[`concentration_hotspot()`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md)
searches for the centre of a fixed-radius circle that maximises the sum
of values contained within it. By default, the centre is not restricted
to the observed point locations.

``` r

hotspot <- concentration_hotspot(
  points,
  value = "amount",
  radius = 200,
  progress = FALSE
)

hotspot
#> <hotspot>
#> Number of hotspots: 1 
#> Radius: 200 meters
#> Value: amount 
#> 
#>   id      lon      lat amount_sum
#> 1  1 6.547318 53.23659      64438
```

`hotspot$hotspots` gives the centre coordinates and the sum of the
selected values (`amount_sum` here). For large local subsets, the search
can fall back to a grid, which does not guarantee a global optimum.

## Inspect and evaluate local concentrations

Beyond identifying the largest concentration, `spatialrisk` provides
functions for inspecting contributing observations and evaluating local
concentrations at specified locations.

### Inspect contributing observations

The hotspot result contains the observations contributing to the
identified concentration.

``` r

head(hotspot$contributing_points[, c("id", "data_row", "lon", "lat",
                                     "amount", "amount_sum")])
#>   id data_row      lon      lat amount amount_sum
#> 1  1     1492 6.545297 53.23569    148      64438
#> 2  1     4703 6.545482 53.23547    132      64438
#> 3  1    18287 6.545429 53.23546    130      64438
#> 4  1    19958 6.545392 53.23543    138      64438
#> 5  1    22587 6.545493 53.23545    142      64438
#> 6  1       19 6.544724 53.23646    411      64438
sum(hotspot$contributing_points$amount)
#> [1] 64438
```

### Retrieve points within a radius

[`points_within_radius()`](https://mharinga.github.io/spatialrisk/reference/points_within_radius.md)
retrieves the observations within a specified distance of a given
location, allowing their individual values and attributes to be
inspected.

``` r

known_centre_points <- points_within_radius(
  points,
  x_center = 6.5549,
  y_center = 53.1942,
  radius = 200
)

nrow(known_centre_points)
#> [1] 110
sum(known_centre_points$amount)
#> [1] 25668
```

### Calculate local sums

[`radius_sum()`](https://mharinga.github.io/spatialrisk/reference/radius_sum.md)
calculates the sum of values within a specified radius for one or more
target locations, without returning the individual contributing
observations.

``` r

targets <- points[1:5, c("lon", "lat")]

radius_sum(
  targets = targets,
  reference = points,
  value = "amount",
  radius = 200,
  progress = FALSE,
  result_col = "amount_200m"
)
#> # A tibble: 5 × 3
#>     lon   lat amount_200m
#>   <dbl> <dbl>       <dbl>
#> 1  6.57  53.2        8612
#> 2  6.55  53.2       16704
#> 3  6.57  53.2        9120
#> 4  6.56  53.2        7970
#> 5  6.57  53.2        8633
```

For more advanced applications, the hotspot search can be decomposed
into separate preparation, candidate-selection, and optimisation steps.
This allows greater control over the search procedure. See the
[fixed-radius concentration
vignette](https://mharinga.github.io/spatialrisk/articles/fixed-radius-concentration.html)
for implementation details, validation methods, and computational
limitations.

## Continuous versus observed centres

The default continuous method allows the circle centre to be positioned
independently of the observed point locations. In contrast,
`method = "observed"` restricts candidate centres to observed locations,
providing a simpler alternative for comparison.

``` r

observed_hotspot <- concentration_hotspot(
  points,
  value = "amount",
  radius = 200,
  method = "observed",
  progress = FALSE
)

rbind(
  continuous = hotspot$hotspots,
  observed = observed_hotspot$hotspots
)
#>            id      lon      lat amount_sum
#> continuous  1 6.547318 53.23659      64438
#> observed    1 6.547288 53.23664      64172
```

This comparison illustrates that the maximum fixed-radius concentration
does not necessarily occur at an observed point location.

## Coordinate systems and sf input

Use `x` and `y` to select longitude and latitude for geographic data or
Cartesian coordinates for projected data. Data frames default to
EPSG:4326. Radii and returned distances are in metres. For accurate
local distances, choose a projection suited to the study area. For
hotspot searches, specify a metre-based `crs_metric` if the projected
input uses other units or the default projection is unsuitable.

For example, use Dutch RD New coordinates (EPSG:28992):

``` r

projected <- data.frame(
  x = c(230000, 230030, 230060),
  y = c(580000, 580040, 580080),
  amount = c(100, 200, 150)
)
hotspot_rd <- concentration_hotspot(projected, "amount",
  x = "x", y = "y", crs = 28992, radius = 200, progress = FALSE)
```

For `sf` POINT objects, the geometry and CRS are detected automatically:

``` r

points_sf <- sf::st_as_sf(projected, coords = c("x", "y"), crs = 28992)
hotspot_sf <- concentration_hotspot(points_sf, "amount", radius = 200, progress = FALSE)
```

## Exposure and hazard data

`spatialrisk` also provides utilities for preparing spatial exposure
data, checking data quality, and combining point observations with
hazard rasters and geographic zones. The [exposure and hazard modelling
vignette](https://mharinga.github.io/spatialrisk/articles/exposure-hazard-modelling.html)
gives a self-contained example.

## Polygon-based aggregation

[`summarise_points_by_polygon()`](https://mharinga.github.io/spatialrisk/reference/summarise_points_by_polygon.md)
aggregates point-level values within geographic boundaries, supporting
spatial summaries at different reporting levels. The resulting `sf`
object can be visualised using
[`choropleth()`](https://mharinga.github.io/spatialrisk/reference/choropleth.md).

The package includes Dutch provincial boundaries (`nl_provincie`) and
sample point observations (`insurance`). Here we sum `amount` by
province:

``` r

province_summary <- summarise_points_by_polygon(
  polygons = nl_provincie,
  points = insurance,
  value = "amount",
  fun = sum,
  outside = "ignore"
)

head(sf::st_drop_geometry(province_summary)[, c("areaname", "amount_sum")])
#>     areaname amount_sum
#> 1    Drenthe   56766689
#> 2  Flevoland   55795037
#> 3  Friesland   78581984
#> 4 Gelderland  269468412
#> 5  Groningen  106580080
#> 6    Limburg  140680821
```

The map requires the optional `tmap` package.

``` r

choropleth(
  province_summary,
  value = "amount_sum",
  id = "areaname",
  legend_title = "Aggregated value"
)
```

![Aggregated value by Dutch
province.](reference/figures/README-unnamed-chunk-10-1.png)

## What does spatialrisk help with?

| Spatial analysis task | Key functions |
|----|----|
| Find points and sum values within a radius | [`points_within_radius()`](https://mharinga.github.io/spatialrisk/reference/points_within_radius.md), [`radius_sum()`](https://mharinga.github.io/spatialrisk/reference/radius_sum.md) |
| Identify concentration hotspots | [`concentration_hotspot()`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md) |
| Approximate building footprints with enclosing disks | [`polygon_to_disk()`](https://mharinga.github.io/spatialrisk/reference/polygon_to_disk.md) |
| Summarise point values by area | [`summarise_points_by_polygon()`](https://mharinga.github.io/spatialrisk/reference/summarise_points_by_polygon.md) |
| Assign hazard intensities and risk zones to locations | [`add_hazard_intensity()`](https://mharinga.github.io/spatialrisk/reference/add_hazard_intensity.md), [`add_risk_zone()`](https://mharinga.github.io/spatialrisk/reference/add_risk_zone.md) |
| Estimate damage ratios and scenario losses | [`add_damage_ratio()`](https://mharinga.github.io/spatialrisk/reference/add_damage_ratio.md), [`add_scenario_loss()`](https://mharinga.github.io/spatialrisk/reference/add_scenario_loss.md) |
| Map points, hotspots and area totals | [`map_points()`](https://mharinga.github.io/spatialrisk/reference/map_points.md), `plot(hotspot)`, [`choropleth()`](https://mharinga.github.io/spatialrisk/reference/choropleth.md) |

## Where to go next

- [Fixed-radius concentration
  analysis](https://mharinga.github.io/spatialrisk/articles/fixed-radius-concentration.html):
  [`vignette("fixed-radius-concentration", package = "spatialrisk")`](https://mharinga.github.io/spatialrisk/articles/fixed-radius-concentration.md)
- [Exposure preparation and hazard
  extraction](https://mharinga.github.io/spatialrisk/articles/exposure-hazard-modelling.html):
  [`vignette("exposure-hazard-modelling", package = "spatialrisk")`](https://mharinga.github.io/spatialrisk/articles/exposure-hazard-modelling.md)
- [Polygon aggregation and
  maps](https://mharinga.github.io/spatialrisk/articles/visualisation.html):
  [`vignette("visualisation", package = "spatialrisk")`](https://mharinga.github.io/spatialrisk/articles/visualisation.md)
- [Function
  reference](https://mharinga.github.io/spatialrisk/reference/)

## Scope

`spatialrisk` provides deterministic methods for spatial aggregation and
concentration analysis. It does not estimate statistical models or
assign probability distributions to observed values. Interpretation of
the results depends on the application.

## References

- Chazelle, B. M. and Lee, D. T. (1986). [On a circle placement
  problem](https://doi.org/10.1007/BF02238188). *Computing*, 36(1–2),
  1–16.
- Church, R. and ReVelle, C. (1974). [The maximal covering location
  problem](https://doi.org/10.1007/BF01942293). *Papers of the Regional
  Science Association*, 32(1), 101–118.

Use `citation("spatialrisk")` for the citation of the installed package
version.
