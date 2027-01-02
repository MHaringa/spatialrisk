# spatialrisk (development version)

* The deprecated geohash functions `highest_concentration()` and
  `neighborhood_gh_search()`, and their plot methods `plot.conc()` and
  `plot.neighborhood()`, are now defunct. For new analyses, use
  `concentration_hotspot()` on the original observations and plot its result.

* Coordinate selectors are now `x` and `y`, for longitude and latitude or
  for projected coordinates. Use `x_center` and `y_center` in
  `points_within_radius()`, and `x_targets`, `y_targets`, `x_reference` and
  `y_reference` in `radius_sum()`. The former argument names are deprecated:
  naming one explicitly warns, and conflicting old and new values are errors.
  Positional calls, default column names (`lon`, `lat`), output column names
  and CRS defaults are unchanged. `haversine()` remains geographic only.

* **Breaking change:** `polygon_to_disk()` now returns a data frame with
  `x`, `y` and `object_radius` (metres) by default. Retrieve the input CRS
  with `attr(disks, "crs")` or use `output = "sf"` for the previous POINT
  output. Polygon and multipolygon features can now be read from a GeoPackage
  in batches and written directly to a new GeoPackage with `output = "gpkg"`.

# spatialrisk 0.8.5

* Reduced source and installed package sizes through lossless data
  compression. The README-only figure remains in the repository but is
  excluded from source builds.

* Clarified the boundary and distance conventions used by
  `radius_sum()` and `concentration_hotspot()`. Their reported scores
  at the same centre can differ; this documentation does not change scoring.

* Single-hotspot searches can opt into verified optimality bounds with
  `max_relative_gap` and `time_limit`. The usual point and disk workflows
  are unchanged. The result retains its existing spatial tables, plus
  upper bound, relative gap and termination reason in an attribute.

* The point hotspot scorer now scales its squared-distance tolerance
  with the squared radius. This prevents a fixed squared-metre allowance
  from counting clearly out-of-range records at very small radii.

* Continuous hotspot searches that fall back to a grid now retain a
  previously evaluated trial centre if it scores higher. The result
  remains marked as grid refinement, not a completed continuous search.

* Automatic continuous hotspot screening now uses minimum distances
  between raster-cell rectangles, including class-specific windows for
  disk objects. Cells at the distance boundary remain eligible. The
  public arguments, continuous scoring and grid search strategy are unchanged.

* Added optional object radii to `concentration_hotspot()` and `radius_sum()`.
  `radius_sum()` also evaluates polygon footprints directly.
  `polygon_to_disk()` converts polygons and multipolygons into minimum
  enclosing disks for bounding polygonal accumulation.

* Fixed `plot.hotspot()` placing geographic data.frame results incorrectly
  when the stored calculation CRS was mistaken for the input CRS.

* Added piecewise-linear vulnerability curves with `damage_curve()` and
  `predict_damage_ratio()`, including explicit extrapolation policies and
  curve plotting. `shift_damage_curve()`, `scale_damage_curve()` and
  `restrict_damage_curve()` support alternative assumptions while preserving
  the curve shape between bound crossings.
* `add_damage_ratio()` applies one curve or named curves by vulnerability
  class. `add_scenario_loss()` applies the selected valuation basis to obtain
  conditional expected monetary losses, without applying financial terms.
  Extracted hazard columns retain descriptive metadata for checking curve
  compatibility. See the "Vulnerability and damage modelling" vignette.

* Added modular exposure and hazard building blocks without new dependencies:
  `prepare_exposure()` preserves point attributes and CRS and generates
  identifiers when needed; `check_exposure()` returns a structured quality
  report for tabular or sf input; and `add_risk_zone()` assigns polygon zones
  without duplicating exposures or silently resolving ambiguous boundaries.
* `hazard_layer()` combines a SpatRaster with descriptive metadata, and
  `read_hazard()` opens user-supplied raster files. `add_hazard_intensity()`
  extracts a selected layer at sf exposure locations using simple or bilinear
  extraction. Categorical hazards cannot be interpolated; missing intensities
  remain NA rather than zero. File-backed rasters are retained, and only point
  geometries are transformed when CRS differ. Added the self-contained
  "Exposure and hazard modelling" vignette.

* `convert_crs_df()` now uses generic `x_from`, `y_from`, `x_to` and `y_to`
  argument names for coordinate columns. The previous `lon_from`, `lat_from`,
  `lon_to` and `lat_to` names remain as softly deprecated aliases. Supplying
  conflicting values for an alias and its preferred argument raises an error.
  Positional calls, default column names and numerical transformations are
  unchanged.

* `concentration_hotspot()`, `prepare_spatialrisk()`, and
  `points_within_radius()` accept an input `crs`; `radius_sum()` accepts
  separate `crs_targets` and `crs_reference`, with a shared `crs` option.
  Defaults for plain data frames remain EPSG:4326. Direct `sf` POINT input is
  supported, detecting its geometry CRS and preserving spatial output.
  Original record coordinates are preserved, and hotspot centres are returned
  in the input CRS. Hotspot plots use the stored CRS automatically. Input CRS
  handling preserves existing EPSG:4326 results. Geographic radius queries
  retain Haversine distances; projected queries now use Euclidean distances
  directly, with known linear units converted to metres. This replaces the
  earlier development-only conversion of projected inputs to EPSG:4326.
  Hotspots use the input metre-based projected CRS by default, keeping the
  EPSG:3035 default for geographic input; explicit `crs_metric` still overrides
  this choice. Non-metre hotspot inputs require an explicit metre-based
  calculation CRS. Missing/conflicting sf CRS, unsupported geometries and
  reserved output-name conflicts produce informative errors.
  Use the full name `crs_metric` for the calculation CRS: an old `crs = ...`
  partial match in hotspot preparation or optimisation now names the new input
  CRS argument instead. All previous positional arguments retain their order.

* `convert_crs_df()` validates coordinates, CRS definitions and column names,
  rejects `sf` input and prevents duplicate output columns. Empty data frames
  retain their schema with the transformed coordinate names; `NULL` is still
  returned unchanged. Added runnable examples for `convert_crs_df()` and
  `points_within_radius()`.

* Hotspot-circle hover labels now identify the rank explicitly, for example
  `Hotspot rank: 2`, instead of showing only the rank number.

* `plot.hotspot()` defaults to `highlight_top = 0` (no highlighting).
  Optional `highlight_top = "auto"` uses a deterministic two-class
  natural-break split to identify a potential high-value group per
  hotspot. It is marked only when its mean is at least twice the lower mean,
  the means are separated by at least four pooled within-class standard
  deviations, and it contributes at least 10% of the total. If no such group
  qualifies, no records are highlighted; there is no forced largest-record
  fallback. This is a visual heuristic, not a statistical outlier test.
  Fixed counts (`1`, `3`, ...) and
  `0` to disable highlighting remain supported.

* Hotspot records use circular markers only, with a contrasting double ring
  for highlighted records. Ordinary dots are slightly larger,
  with `point_size = 3.5` in both `plot.hotspot()` and `map_points()`.
  Numeric `highlight_top` values such as `1` mark the largest individual value
  within each hotspot. Set it to `3` to
  highlight the top three or `0` to turn highlighting off; ties at the cutoff
  are included. Hover labels now show both individual-value rank and value.
  Within-hotspot highlighting is exclusive to hotspot plots.

* `plot.hotspot()` and `map_points()` add a thin white marker outline
  while `OpenStreetMap` or `Esri.WorldImagery` is selected, restoring the
  original style on other basemaps.
  Concentration plots use a compatible Leaflet renderer even when mapview's
  FlatGeobuf or WebGL backend is selected, and restore the original settings
  afterwards. This prevents missing contributing points.
  `map_points()` now does the same, using Leaflet canvas rendering by default
  so basemap-dependent outlines remain available for large point portfolios.
  Hotspot popups now lead with the hotspot total, record
  count and radius; contributing-record popups show the individual value and
  within-hotspot rank, with original attributes under expandable details.

* Hotspot plots use viridis for hotspot rank, with matching point, buffer and
  legend colours. The final 10% at the yellow end is omitted, ending in
  yellow-green instead; `map_points()` retains the full palette. Smaller
  points have no outline and 0.65 opacity. New
  `point_size`, `point_alpha`, and `size_by` arguments control their appearance;
  the default sizes reflect individual-value rank within each hotspot and are
  bounded between 1.75 and 3.5 pixels. Constant and amount-based sizing remain
  available. Popups include within-hotspot rank, while geographic hotspot
  circles retain the search radius. `max.rad` remains an alias for `point_size`.
  Custom `color1` colours also apply when several hotspots are shown.

* `map_points()` now exposes `point_size`, `point_alpha`, and `palette`.
  Defaults use a 3.5-pixel point radius, 0.65 fill opacity, the viridis palette,
  and no point outlines. Existing mapview styling overrides through `...`
  remain supported.

# spatialrisk 0.8.4

* Interactive maps now use `Esri.WorldGrayCanvas` by default, with
  `OpenStreetMap` and `Esri.WorldImagery` available in the basemap selector.
  CARTO basemaps are no longer included by default because they now require
  an API key (see [mapview issue #520](https://github.com/r-spatial/mapview/issues/520)).
  Basemaps can be set through `basemaps` in mapview-based plots and
  `choropleth()`, and `providers` in the legacy Leaflet plot methods.
* Interactive `choropleth()` examples are now wrapped in `\dontrun{}` to
  avoid opening interactive maps when running package examples.

# spatialrisk 0.8.3

* Grid hotspot refinement and continuous-to-grid fallback now generate and
  score centres in `crs_metric`, using the same tolerance-aware closed-radius
  test as continuous search. Contributing records use that same projected
  test. Grid results can consequently differ from earlier longitude/latitude
  calculations; grid fallback remains an approximation, not a global optimum.
* Fixed continuous sweep preselection near radius boundaries. Conservative
  scoring intervals include the point scorer's distance slack without moving
  the geometric candidate centres. Near-equal angular events retain their own
  pair-derived coordinates, using the same construction as the full reference
  search. Accumulation guards account for sweep updates; signed weights bypass
  this upper-bound preselection.
* Protected indexed radius queries when the boundary tolerance crosses an
  index-cell edge. The additional cell is retrieved, but only points passing
  the existing distance test contribute. Added numerical-boundary, grid,
  fallback, and active-portfolio regression tests.

# spatialrisk 0.8.2

* Tightened automatic continuous screening with a point-to-cell distance bound.
  Boundary points remain protected by numerical tolerances, without counting
  entire neighbouring raster cells. Additional feasible trial centres improve
  the lower bound. Both steps reuse the active portfolio and stored terra cell
  assignments; the full geometric route and user-supplied thresholds are unchanged.

* Accelerated the single-hotspot continuous refinement with a streaming Rcpp
  angular sweep. Nearby pair intersections are processed once over the union
  of the screened candidate regions, exact active-portfolio totals are updated
  at angular events, and only competitive centres require a confirming indexed
  radius query. Terra remains responsible for raster-cell assignment and safe
  candidate-cell screening. Optional internal profiling is available through
  `options(spatialrisk.profile = TRUE)` without changing the standard result.
* Made the default continuous screening bounds geometrically consistent. The
  focal window now spans the radius plus the full raster-cell diagonal, also
  for non-square cells, and the automatic feasible lower bound is evaluated in
  the same projected Euclidean coordinates as pair refinement. Added direct
  tests of the upper bound, feasible lower bound, safe cell pruning, and an
  optimum at a pair intersection near a raster-cell edge.
* Expanded the screening raster in whole-cell steps to cover the portfolio
  bounding box plus at least the search radius. This retains pair-intersection
  centres that lie just outside the point extent while preserving the existing
  raster alignment.
* Increased the default `max_refinement_points` from 1,000 to 1,500. This
  allows continuous pair-intersection refinement for moderately larger local
  candidate sets while retaining grid fallback for denser searches.
* Extended the decomposed hotspot workflow so
  `optimize_hotspot(prepare_spatialrisk(...))` performs a full geometric
  candidate search over the active portfolio, while optimisation after
  `select_candidates()` uses the screened candidate search state. Candidate
  generation and scoring are now explicitly separated: every candidate centre
  is scored against the complete active portfolio. The high-level
  `concentration_hotspot()` continues to use the screened continuous search
  for normal use.
* Reused the prepared terra raster-cell membership during continuous
  refinement. Local candidate points are now retrieved from nearby raster
  cells, and all candidate regions in one greedy step share a single Rcpp
  evaluation index instead of rebuilding it for every focal candidate cell.
  Point pairs shared by overlapping focal candidate regions are processed once
  for a single hotspot and cached between overlapping regions in the sequential
  multi-hotspot route. With non-negative values and the default automatic lower bound,
  exact radius sums are now calculated only for observed or pair-intersection
  centres whose own terra raster cell passed focal screening. Both centres from
  a point pair are screened separately. This preserves full-portfolio scoring
  while substantially reducing the number of exact candidate evaluations.

# spatialrisk 0.8.1

* Added a decomposed hotspot workflow with `prepare_spatialrisk()`,
  `select_candidates()`, and `optimize_hotspot()`. These functions expose the
  preparation, candidate-selection, and optimisation steps used by
  `concentration_hotspot()`, while keeping `concentration_hotspot()` available
  as the main wrapper for the complete workflow.
* Improved `concentration_hotspot(method = "continuous")` and
  `optimize_hotspot()` so pair-intersection refinement is evaluated over all
  focal candidate cells above the lower bound, rather than only around the top
  focal cell. Candidate centres are now scored against the full remaining
  portfolio before the best hotspot is selected. This avoids cases where a
  later `n_hotspots` hotspot could have a higher concentration than the first
  reported hotspot.
* Improved `n_hotspots > 1` performance for the continuous hotspot method by
  caching pair-intersection refinements per focal candidate cell. After each
  greedy step, only cache entries affected by removed contributing points or
  changed focal cells are recomputed.
* Added a regression test to check that continuous `n_hotspots` hotspot
  concentrations are non-increasing after contributing points are removed
  between iterations.
* `concentration_hotspot()` and `optimize_hotspot()` now prefer `n_hotspots`
  instead of `top_n`, and `concentration_hotspot()` and `select_candidates()`
  now prefer `grid_spacing` instead of `grid_precision`. The old argument names
  remain temporarily supported with lifecycle deprecation warnings.

# spatialrisk 0.8.0

## Main API changes

* Added `concentration_hotspot()` as the main function for fixed-radius
  concentration hotspot detection. The function returns a `hotspot` object with
  `hotspots` and `contributing_points` components.
* Added `method = "continuous"` as the default method for
  `concentration_hotspot()`. It searches for hotspot centres that may lie
  between observed points, using spatial screening followed by Rcpp
  pair-intersection refinement. If the local subset exceeds
  `max_refinement_points`, it falls back to `method = "grid"`.
* Added `method = "observed"` to `concentration_hotspot()`, an experimental
  Rcpp spatial-indexing alternative that searches observed point locations
  only.
* Deprecated `find_highest_concentration()` in favour of
  `concentration_hotspot()`. The deprecated function remains available for
  existing code.
* Renamed the `concentration()` workflow to `radius_sum()`, with clearer
  `targets` and `reference` arguments. The old `concentration()` function
  remains available as a deprecated compatibility wrapper.
* Renamed `radius_sum(display_progress = )` to `radius_sum(progress = )` for
  consistency with `concentration_hotspot()`.
* Renamed `points_in_circle()` to `points_within_radius()`. The old function
  remains available as a deprecated compatibility wrapper.
* Replaced `points_to_polygon()` with `summarise_points_by_polygon()`, which
  more clearly describes joining point data to polygons and summarising a
  numeric point attribute. The old function remains available as a deprecated
  compatibility wrapper.
* Renamed `plot_points()` to `map_points()`. The old function remains available
  as a deprecated compatibility wrapper.

## Function improvements

* Improved `haversine()` and the underlying C++ distance calculation by reducing
  unnecessary operations and adding stricter input checks.
* Improved `points_within_radius()` validation and handling of multiple centre
  coordinates.
* Improved `radius_sum()` validation, output column handling, and C++ prefiltering
  of incomplete reference rows.
* Updated `concentration_hotspot()` documentation to clarify that the function
  uses a grid-based search with local refinement. The search resolution is
  controlled by `cell_size` and `grid_spacing`.
* `concentration_hotspot()` now uses `progress` instead of `print_progress`.
  Since this is a new public API, the old argument is not retained there; older
  deprecated functions still translate their legacy progress arguments.
* Deprecated `interpolate_spline()` because spline interpolation is outside the
  main scope of the package. The function remains available for compatibility.

## Mapping and visualisation

* Consolidated choropleth mapping around `choropleth()`, using `tmap` for both
  static and interactive output.
* Deprecated `choropleth_ggplot2()` in favour of `choropleth()`.
* Moved optional visualisation packages such as `mapview`, `tmap`, `ggplot2`,
  and `classInt` to `Suggests`.

## Data and documentation

* Reorganised dataset documentation by topic: Dutch spatial boundary data,
  KNMI stations, insurance example data, and Groningen example addresses.
* Moved `knmi_historic_data()` to its own function documentation file and
  improved validation for years, station IDs, progress handling, failed
  downloads, and temporary-file cleanup.
* Added tests for package dataset schemas and `knmi_historic_data()` input
  validation.
* Added a main vignette on fixed-radius concentration analysis in an applied
  insurance setting.
* Updated the visualisation vignette to use the current `choropleth()` API.
* Rewrote the README in a more applied, method-oriented style suitable for use
  alongside an actuarial paper.
* Updated `DESCRIPTION` with a more specific title and broader package
  description.
* Centralised small deprecated compatibility wrappers in one file.

# spatialrisk 0.7.3

* Updated and improved all function documentation (roxygen2).

# spatialrisk 0.7.2

* Introduced `find_highest_concentration()`: a faster and more accurate alternative to `highest_concentration()`, leveraging focal statistics for optimal results.
* Deprecated `highest_concentration()` in favor of the new, improved function.
* Updated `plot_points()` to utilize `mapview::mapview()` for enhanced interactive map visualizations.
* Revised the README to reflect these new features and updates.

# spatialrisk 0.7.1

* `plot_points()` now returns a warning when a specific provider tile is not available.

# spatialrisk 0.7.0

* `neighborhood_gh_search()` now returns a more precise outcome when the radius of the circle is not equal to 200m.
* `sf::st_crs()` is used for `sf` objects to not show the message that old crs is detected anymore.

# spatialrisk 0.6.9

* `highest_concentration()` now returns correct highest concentration when the circle of the highest concentration overlaps more than one geohash.
* `plot.concentration()` now handles many lon/lat pairs better.

# spatialrisk 0.6.8

* `highest_concentration()` is added to do a fast search for the coordinates of the highest concentration.
* `neighborhood_gh_search()` is added to look for even higher concentrations in the neighborhood of the coordinates found by `highest_concentration()`.

# spatialrisk 0.6.7

* A package website is added using pkgdown.
* `concentration()` and `points_in_circle()` now return error messages when the data does not contain columns for `lon` and `lat`.
* `concentration()` and `points_in_circle()` have updated documentation.
* `haversine()` now returns NA when coordinates are missing.

# spatialrisk 0.6.6

* `points_to_polygon()` is updated to keep spatialrisk and a new version of dplyr working together smoothly.

# spatialrisk 0.6.5

* `knmi_historic_data()` and `knmi_stations()` are added to retrieve data from weather stations in the Netherlands.

# spatialrisk 0.6.4

* `interpolate_krige()` and `interpolate_spline()` are added for interpolation and smoothing on the sphere. 

# spatialrisk 0.6.3

* Data sets `nl_corop()`, `nl_gemeente()`, `nl_postcode1()`, `nl_postcode2()`, `nl_postcode3()`, `nl_postcode4()`, and `nl_provincie()` now contain columns `longitude` and `latitude` for the centroid of the polygons. 

# spatialrisk 0.6.2

* Non UTF-8 character removed from column `areaname` in data set `nl_gemeente()`.
* In `choropleth()`, `n` specifies the number of clusters in a map.
* In data sets `nl_corop()`, `nl_gemeente()`, `nl_postcode1()`, `nl_postcode2()`, `nl_postcode3()`, `nl_postcode4()`, and `nl_provincie`, column `areaname` now refers to the region. 

# spatialrisk 0.6.1

* In `points_to_polygon()`, `outside_print` shows the points that are not within any polygon. 

# spatialrisk 0.6.0

* `points_to_polygon()` is added.
* Data sets `europe_countries()` and `world_countries()` are added.

# spatialrisk 0.5.1

* In `concentration()` the algorithm for testing if a point is inside a circle is updated by testing whether the point is inside a square diamond inside the square. 

# spatialrisk 0.3.1

* `NEWS.md` is added to track changes to the package.
