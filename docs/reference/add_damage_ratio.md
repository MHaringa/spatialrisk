# Add expected damage ratios to exposure records

Predict a conditional expected damage ratio at each supplied hazard
intensity. No spatial operations are performed.

## Usage

``` r
add_damage_ratio(
  exposure,
  curve,
  intensity = "hazard_intensity",
  output_col = "damage_ratio",
  unit = NULL,
  by = NULL
)
```

## Arguments

- exposure:

  A data.frame, tibble or `sf` object.

- curve:

  A `damage_curve`, or a non-empty named list of curves with distinct,
  non-blank names when `by` is supplied.

- intensity:

  Name of the numeric hazard intensity column.

- output_col:

  Name of the new column. Existing columns cannot be overwritten.

- unit:

  Optional intensity unit. If supplied, it must agree with any known
  curve and extracted hazard units. No unit conversion is performed.

- by:

  Optional name of the exposure class column for a named curve list.
  Class values are matched exactly to list names. Missing or unmatched
  classes are errors, even for rows with missing intensity.

## Value

The exposure object with one numeric column appended, preserving its
class, existing columns, row count, order and any geometry and CRS.
Missing intensities yield missing damage ratios.

## Details

When the intensity column comes from a
[`hazard_layer()`](https://mharinga.github.io/spatialrisk/reference/hazard_layer.md)
and has retained its metadata, known peril, intensity measure and unit
must match the curve. Categorical hazards are not supported. Curves in a
list must also agree on shared metadata where specified, even without
hazard metadata. The list names determine assignment; the curve's
optional `vulnerability_class` field is descriptive. Nothing is inferred
from column names. Supply `unit` explicitly for unlabelled intensity
data or if a table operation has stripped the column metadata. If you
change the intensity values to another unit yourself, remove the old
metadata (for example with
[`as.numeric()`](https://rdrr.io/r/base/numeric.html)) and supply the
new unit.

## See also

[`damage_curve`](https://mharinga.github.io/spatialrisk/reference/damage_curve.md),
[`predict_damage_ratio`](https://mharinga.github.io/spatialrisk/reference/predict_damage_ratio.md),
[`add_hazard_intensity`](https://mharinga.github.io/spatialrisk/reference/add_hazard_intensity.md),
[`add_scenario_loss`](https://mharinga.github.io/spatialrisk/reference/add_scenario_loss.md)

## Author

Martin Haringa

## Examples

``` r
portfolio <- data.frame(occupancy = c("residential", "commercial"),
                        flood_depth = c(0.5, 1), asset_value = c(1e5, 2e5))
curves <- list(
  residential = damage_curve(c(0, 1), c(0, 0.25), peril = "flood", unit = "m"),
  commercial = damage_curve(c(0, 1), c(0, 0.15), peril = "flood", unit = "m")
)
portfolio |>
  add_damage_ratio(curves, intensity = "flood_depth", by = "occupancy", unit = "m") |>
  add_scenario_loss(value = "asset_value")
#>     occupancy flood_depth asset_value damage_ratio scenario_loss
#> 1 residential         0.5       1e+05        0.125         12500
#> 2  commercial         1.0       2e+05        0.150         30000
```
