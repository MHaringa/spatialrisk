# Shift, scale or restrict a damage curve

Shift, scale or restrict a damage curve

## Usage

``` r
shift_damage_curve(curve, shift)

scale_damage_curve(curve, factor, cap = 1)

restrict_damage_curve(curve, min_ratio = 0, max_ratio = 1)
```

## Arguments

- curve:

  A `damage_curve` object.

- shift:

  Finite shift in the curve's intensity units. Positive values move the
  curve to the right: the new ratio at \\h\\ is the old ratio at \\h -
  shift\\. Negative values shift left; no knots are truncated.

- factor:

  Finite, non-negative multiplier applied to the damage ratios.

- cap:

  Maximum scaled ratio, between zero and one. The scaled curve equals
  `min(cap, factor * ratio)` at each intensity.

- min_ratio, max_ratio:

  Finite bounds satisfying `0 <= min_ratio <= max_ratio <= 1`. A
  positive minimum can imply damage even at zero hazard intensity.

## Value

A new `damage_curve` with the original metadata and extrapolation
policy. The supplied curve is not modified.

## Details

Scaling and restriction insert knots at bound crossings, retaining the
original intensity domain and the piecewise-linear prediction between
knots. Shift changes the domain but not the ratios. These are modelling
assumptions, not empirically validated effects of prevention measures.
No physical domain is imposed by peril. Operations are applied in the
order called when piped together.

## See also

[`damage_curve`](https://mharinga.github.io/spatialrisk/reference/damage_curve.md),
[`predict_damage_ratio`](https://mharinga.github.io/spatialrisk/reference/predict_damage_ratio.md)

## Author

Martin Haringa

## Examples

``` r
flood <- damage_curve(c(0, 1, 2), c(0, 0.25, 0.75), unit = "m")
alternative <- flood |>
  shift_damage_curve(shift = 0.30) |>
  scale_damage_curve(factor = 0.80) |>
  restrict_damage_curve(max_ratio = 0.50)
predict_damage_ratio(alternative, c(0.3, 1.3, 2.3))
#> [1] 0.0 0.2 0.5
```
