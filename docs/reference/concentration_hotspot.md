# Find fixed-radius concentration hotspots

Finds fixed-radius concentration hotspots in weighted point-level data.
This is a computational building block for weighted circle-placement
problems: given point locations and a fixed radius, find a centre whose
surrounding circle contains a large aggregated value. In insurance
applications, the weights may represent insured values or another
exposure measure. This function is a wrapper around the decomposed
workflow
[`prepare_spatialrisk`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md),
[`select_candidates`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md),
and
[`optimize_hotspot`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md).

## Usage

``` r
concentration_hotspot(
  data,
  value,
  n_hotspots = 1,
  radius = 200,
  cell_size = 100,
  grid_spacing = 1,
  max_refinement_points = 1500,
  x = "lon",
  y = "lat",
  crs_metric = 3035,
  progress = TRUE,
  method = c("continuous", "observed", "grid"),
  top_n = lifecycle::deprecated(),
  grid_precision = lifecycle::deprecated(),
  crs = 4326,
  object_radius = NULL,
  max_relative_gap = 0,
  time_limit = Inf,
  lon = lifecycle::deprecated(),
  lat = lifecycle::deprecated()
)
```

## Arguments

- data:

  A data.frame containing point-level exposures. Must include columns
  for two coordinates in `crs` and the value of interest. The
  coordinates are projected internally to `crs_metric`. Alternatively,
  supply an `sf` object with non-empty XY POINT geometry; its
  coordinates and CRS are read from the geometry.

- value:

  A string giving the name of the numeric column in `data` to aggregate
  within each radius.

- n_hotspots:

  Positive integer greater or equal to 1. Number of sequential
  non-overlapping hotspots to return. Default is `1`.

- radius:

  Numeric. Radius of the circle in meters. This is typically the
  application-specific radius of interest. Default is `200`.

- cell_size:

  Numeric. Size of the initial screening cells in meters. This is used
  by `method = "continuous"` and `method = "grid"`. Smaller values give
  a finer initial search but increase computation time.
  `method = "observed"` searches observed point locations and does not
  use this value as a search-grid resolution. Default is `100`.

- grid_spacing:

  Numeric. Spacing between candidate grid centres in the units of
  `crs_metric`; for the default metric CRS these units are meters. This
  is used by `method = "grid"` and by `method = "continuous"` only when
  the local subset is larger than `max_refinement_points` and the method
  falls back to grid refinement. It is not used by
  `method = "observed"`. Smaller values evaluate more candidate centres
  and increase computation time. Default is `1`.

- max_refinement_points:

  Positive integer. Maximum number of local points used for
  pair-intersection refinement. If the local subset contains more
  points, `method = "continuous"` automatically falls back to the grid
  refinement used by `method = "grid"`. Default is `1500`.

- x:

  A string giving the first coordinate column in `data` (longitude or
  projected x), interpreted in `crs`. Default is `"lon"`. Ignored for
  `sf` input.

- y:

  A string giving the second coordinate column in `data` (latitude or
  projected y), interpreted in `crs`. Default is `"lat"`. Ignored for
  `sf` input.

- crs_metric:

  Projected calculation CRS with meter units, used for distances,
  buffers, raster cells, and pair-intersection calculations. If omitted,
  projected meter-based input uses its own CRS; geographic input retains
  `3035` (ETRS89 / LAEA Europe), which is a suitable default for
  Europe-wide applications. For other regions, choose a metric CRS
  appropriate to the study area, for example a local UTM zone, `5070`
  for the conterminous United States, or `3577` for Australia. For Asian
  portfolios there is no single universal choice; use a national
  projected CRS or the relevant UTM zone. Default is `3035`.

- progress:

  Logical. Whether to print progress messages for the main hotspot
  search steps. This is useful for larger portfolios and for
  `n_hotspots > 1`. Default is `TRUE`.

- method:

  Hotspot search strategy. `"continuous"` is the default and searches
  for a centre that may lie between observed points. `"observed"`
  searches only observed point locations as candidate centres. `"grid"`
  uses projected grid refinement.

- top_n:

  Deprecated. Use `n_hotspots` instead.

- grid_precision:

  Deprecated. Use `grid_spacing` instead.

- crs:

  Input CRS as an EPSG code, character CRS definition, or
  [`sf::st_crs()`](https://r-spatial.github.io/sf/reference/st_crs.html)
  object. Default is `4326` (longitude/latitude in decimal degrees) for
  plain data frames. `sf` input uses its stored CRS automatically; an
  explicit conflicting CRS is an error. This describes the input, not
  the metric calculation CRS.

- object_radius:

  Disk radii in metres: one non-negative number, a vector in input row
  order, or the name of a numeric input column. `NULL` (default) or all
  zero preserves the original point search.

- max_relative_gap:

  Optional maximum proportional underestimation of the continuous
  optimum, from 0 to 1. For example, 0.01 allows stopping when the
  verified gap is at most 1 percent. The default does not request early
  stopping.

- time_limit:

  Optional best-effort wall-clock budget in seconds (default `Inf`). A
  finite budget includes preparation. Even a zero budget completes a
  first feasible evaluation. Projection and indivisible search steps can
  overrun the budget.

- lon, lat:

  Deprecated aliases for `x` and `y`. Supplying conflicting names for
  the same coordinate is an error.

## Value

An object of class `hotspot`. The main components are `hotspots`,
containing the selected centre coordinates and summed values, and
`contributing_points`, containing the contributing records. The summed
value column is named from `value`; for example, `value = "amount"`
creates an `amount_sum` column. In `contributing_points`, `data_row`
gives the row number of the contributing point in the original input
data. Centre coordinates are returned in the input `crs`, using the
input coordinate column names. Contributing-record coordinates are
preserved exactly. For non-EPSG:4326 input, the CRS is stored in the
`crs` attribute for plotting; its absence in existing objects means
EPSG:4326. `sf` input returns `sf` centre and contributing-point tables
in the original CRS, preserving contributing geometries and attributes.

## Details

Projected input is processed directly in the calculation CRS, without an
intermediate longitude/latitude conversion. All radii and distances
remain in meters. Choose a projected CRS suitable for distance
calculations in the study area. Non-metre input requires an explicit
metre-based `crs_metric`. As before, geographic hotspot optimisation
uses projected Euclidean geometry, not a geodesic circle optimiser.
Reserved hotspot output names must not be input attributes; for `sf`
input this also applies to `id`, `ix`, and `distance_m`.

With positive object radii, a record contributes its full weight when
its disk intersects the closed accumulation disk, so its centre need not
lie inside the accumulation disk shown on the map. The search uses the
sum of the two radii as the inclusion distance and keeps the physical
accumulation radius unchanged. Geographic disk input requires an
explicit projected `crs_metric`; projected disk input supports linear
units convertible to metres. The `refinement_methods` attribute
indicates whether pair-intersection or grid refinement was used. For
polygon input, use
[`polygon_to_disk`](https://mharinga.github.io/spatialrisk/reference/polygon_to_disk.md)
as an explicit upper-bound representation, then
[`radius_sum`](https://mharinga.github.io/spatialrisk/reference/radius_sum.md)
to evaluate actual footprints.

The default `method = "continuous"` first uses terra rasterisation and
focal sums to identify candidate areas above an automatically estimated
lower bound. It then refines all retained areas using observed local
points and the circle centres implied by local point pairs. Local
refinement subsets are retrieved from the raster cells that can affect
each candidate area, using a conservative margin based on `radius` and
`cell_size`. If more than `max_refinement_points` local points are
involved, it falls back to the grid refinement used by
`method = "grid"`. In that fallback case, `grid_spacing` controls the
local refinement grid; otherwise the pair-intersection step does not use
`grid_spacing`. With non-negative values and automatic screening, the
focal window includes base cells whose closed rectangles are within the
radius of the centre cell, including numerical boundary tolerance. For
disk objects the window uses each class's largest effective inclusion
radius. A second screening bound sums only active points within the
radius of the centre-cell rectangle, including numerical boundary
tolerance. Feasible trial centres in the most promising surviving cells
can improve the lower bound before further pruning. With the default
automatic lower bound, exact evaluation is consequently restricted to
observed or pair-intersection centres whose own raster cell passed
screening; the two centres generated by a point pair are tested
separately. For a single hotspot, Rcpp processes these centres as a
streaming angular sweep, using conservative interval totals to select
centres for point-level confirmation against the complete active
portfolio. It therefore avoids materialising all centres or running a
separate radius query for each one. A retained centre is never scored
only against the points used to generate it. This centre-level pruning
is disabled for a user-supplied threshold or negative values. Under
non-negative weights, the default automatic threshold, complete
pair-intersection refinement, and exact scoring with no grid fallback,
this screening is optimality-preserving for the single-disk problem: a
cell containing a strictly improving centre cannot be removed. The
`"observed"` method is fast and deterministic, but can miss a larger
hotspot when the optimal centre lies between observed points. The
`"grid"` method uses a grid-based search with local refinement; smaller
`grid_spacing` values generally increase search resolution and
computation time. Use
[`prepare_spatialrisk`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md),
[`select_candidates`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md),
and
[`optimize_hotspot`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md)
when these steps need to be run or inspected separately. The high-level
function uses the screened route for `method = "continuous"`.

All three methods, including grid fallback, evaluate distances in
`crs_metric` with the same closed-radius test and numerical boundary
tolerance. Grid refinement restricts the searched centres, not the
scoring portfolio. With automatic screening for non-negative weights,
grid fallback retains a previously evaluated trial centre if it scores
higher. The `refinement_methods` attribute identifies whether pair
refinement or grid fallback was used. A grid result is a feasible score,
not a certificate for the continuous optimum or an upper bound for
polygonal accumulation. Floating-point safeguards do not constitute a
formal numerical optimality certificate. The point scorer's
squared-distance allowance is relative to the squared radius. Reconcile
the reported value using the returned contributing rows. Re-evaluating
the centre with
[`radius_sum`](https://mharinga.github.io/spatialrisk/reference/radius_sum.md)
can use a different distance metric or boundary test even in the same
CRS. These checks do not prove that the ordinary result is feasible
under the exact projected closed-disk model.

A positive `max_relative_gap` or finite `time_limit` opts one continuous
or grid hotspot with non-negative weights into verified bounds. The
reported accumulation is a conservative sum for the listed, verified
contributors; numerically ambiguous boundary records can be omitted.
Verification concerns the stored, projected metre coordinates and input
weights, not projection error or the true location of an object. Read
`attr(result, "optimization")` for `upper_bound`, `relative_gap` (the
difference divided by the upper bound) and `termination`. Missing bounds
yield an unavailable gap. A search can stop with an unmet accuracy
request. The grid and screening stages check the budget between batches;
for a finite budget, the legacy continuous sweep is attempted only for
small portfolios. A result from that sweep still needs independent
verification.

The underlying continuous hotspot problem can be viewed as a
fixed-radius weighted circle placement problem. For point observations
with non-negative values in a projected metric coordinate system,
candidate centres formed by observed point locations and by
intersections of radius-\`r\` circles around pairs of observations are
sufficient to characterise the single-disk optimum. The practical
`method = "continuous"` implementation retains that optimum under the
screening conditions stated above. This guarantee does not apply to grid
fallback, a user-supplied threshold, negative values, or joint
optimisation of multiple circles.

Calling
[`optimize_hotspot()`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md)
directly on an object returned by
[`prepare_spatialrisk()`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md)
instead performs the complete geometric candidate search over the full
active portfolio. Calling it after
[`select_candidates()`](https://mharinga.github.io/spatialrisk/reference/prepare_spatialrisk.md)
restricts candidate generation to the screened search state. In both
routes, every retained centre is scored against the complete active
portfolio. The direct full route does not use grid fallback and is
principally intended for small validation or benchmark problems.

For `n_hotspots > 1`, hotspots are selected greedily: after each hotspot
is found, the covered observations are removed before the next hotspot
is computed. The resulting sequence is not necessarily globally optimal
as a joint multi-circle problem.

## References

Chazelle, B. M. and Lee, D. T. (1986). On a circle placement problem.
Computing, 36(1–2), 1–16.
[doi:10.1007/BF02238188](https://doi.org/10.1007/BF02238188) .

## Author

Martin Haringa

## Examples

``` r
portfolio <- Groningen[1:200, c("lon", "lat", "amount")]

hotspot <- concentration_hotspot(
  portfolio,
  value = "amount",
  radius = 200,
  n_hotspots = 2,
  cell_size = 100,
  progress = FALSE
)

hotspot$hotspots
#>   id      lon      lat amount_sum
#> 1  1 6.558472 53.19492       1315
#> 2  2 6.572691 53.21873       1147
head(hotspot$contributing_points)
#>   id data_row      lon      lat amount distance_m amount_sum
#> 1  1       60 6.557329 53.19326    110   200.0000       1315
#> 2  1       66 6.556074 53.19490    728   160.2410       1315
#> 3  1      130 6.557804 53.19414     36    98.2272       1315
#> 4  1      159 6.555898 53.19584    441   200.0000       1315
#> 5  2        1 6.570229 53.21846     24   167.1041       1147
#> 6  2      134 6.570342 53.21826     23   165.2818       1147

observed_hotspot <- concentration_hotspot(
  portfolio,
  value = "amount",
  radius = 200,
  method = "observed",
  progress = FALSE
)

rbind(
  continuous = hotspot$hotspots[1, ],
  observed = observed_hotspot$hotspots
)
#>            id      lon      lat amount_sum
#> continuous  1 6.558472 53.19492       1315
#> observed    1 6.556074 53.19490       1205

# Projected input and output, with the same optimisation geometry.
projected <- convert_crs_df(portfolio, 4326, 28992,
  x_from = "lon", y_from = "lat", x_to = "x", y_to = "y")
projected_hotspot <- concentration_hotspot(projected, "amount",
  x = "x", y = "y", crs = 28992, progress = FALSE)
projected_hotspot$hotspots
#>   id        x        y amount_sum
#> 1  1 233277.7 579333.1       1315

# A best-effort budget with a requested 1 percent maximum gap.
bounded <- concentration_hotspot(portfolio, "amount", max_relative_gap = .01,
                                 time_limit = .2, progress = FALSE)
attr(bounded, "optimization")
#> $upper_bound
#> [1] 1315
#> 
#> $relative_gap
#> [1] 0
#> 
#> $termination
#> [1] "exact"
#> 

points_sf <- sf::st_as_sf(projected, coords = c("x", "y"), crs = 28992)
concentration_hotspot(points_sf, "amount", progress = FALSE)$hotspots
#> Simple feature collection with 1 feature and 2 fields
#> Geometry type: POINT
#> Dimension:     XY
#> Bounding box:  xmin: 233277.7 ymin: 579333.1 xmax: 233277.7 ymax: 579333.1
#> Projected CRS: Amersfoort / RD New
#>   id amount_sum                  geometry
#> 1  1       1315 POINT (233277.7 579333.1)
```
