# Add conditional expected scenario loss

Calculate conditional expected loss for a given hazard scenario.
Multiply the chosen value by the expected damage ratio at the supplied
hazard intensity. This is a conditional scenario result, not annual
expected loss, event probability, or regulatory capital.

## Usage

``` r
add_scenario_loss(
  exposure,
  value = "sum_insured",
  damage_ratio = "damage_ratio",
  output_col = "scenario_loss"
)
```

## Arguments

- exposure:

  A data.frame, tibble or `sf` object.

- value:

  Name of a real numeric valuation column, for example `"asset_value"`
  or `"sum_insured"`. Non-missing values must be finite and
  non-negative.

- damage_ratio:

  Name of a real numeric ratio column. Non-missing values must lie
  between zero and one, inclusive.

- output_col:

  Name of the new column. Defaults to `"scenario_loss"`. Existing
  columns cannot be overwritten.

## Value

The exposure object with one numeric output column appended, preserving
its class, attributes, row count, order and any geometry and CRS. If
either input is `NA`, the output is `NA`, even when the other input is
zero. Infinite and `NaN` inputs are rejected.

## Details

For a compatible asset value and physical damage curve, the result
estimates expected physical damage conditional on the given hazard
intensity and valuation. With sum insured it is an estimate on that
valuation basis, not necessarily the expected contractual payout. No
deductibles, limits, exclusions, coinsurance or reinsurance are applied.
Applying financial terms to a mean generally does not give the expected
net loss; this can require the conditional damage distribution. Values
are not converted between currencies or aggregated.

## See also

[`add_damage_ratio`](https://mharinga.github.io/spatialrisk/reference/add_damage_ratio.md),
[`prepare_exposure`](https://mharinga.github.io/spatialrisk/reference/prepare_exposure.md)

## Author

Martin Haringa

## Examples

``` r
exposure <- data.frame(asset_value = c(1e5, 2e5), damage_ratio = c(0.25, 0.5))
add_scenario_loss(exposure, value = "asset_value")
#>   asset_value damage_ratio scenario_loss
#> 1       1e+05         0.25         25000
#> 2       2e+05         0.50        100000
```
