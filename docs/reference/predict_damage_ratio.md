# Predict expected damage ratios

Predict expected damage ratios

## Usage

``` r
predict_damage_ratio(curve, intensity, unit = NULL)
```

## Arguments

- curve:

  A `damage_curve` object.

- intensity:

  Real numeric vector of hazard intensities. Missing values (including
  `NaN`) give `NA`; infinite values are errors.

- unit:

  Optional intensity unit. If the curve has a unit, both must agree
  exactly. No units are inferred or converted.

## Value

A numeric vector in input order, with non-missing ratios in \[0, 1\].

## Details

Piecewise-linear interpolation reproduces the supplied knot ratios.
Outside the knot domain, the curve's extrapolation policy applies: use
the nearest endpoint, return `NA`, or raise an error.

## See also

[`damage_curve`](https://mharinga.github.io/spatialrisk/reference/damage_curve.md),
[`add_damage_ratio`](https://mharinga.github.io/spatialrisk/reference/add_damage_ratio.md)

## Author

Martin Haringa

## Examples

``` r
curve <- damage_curve(c(0, 1, 2, 3), c(0, 0.20, 0.50, 0.80), unit = "m")
predict_damage_ratio(curve, c(0, 0.5, 1, 1.5, 2), unit = "m")
#> [1] 0.00 0.10 0.20 0.35 0.50
```
