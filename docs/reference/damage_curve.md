# Construct a piecewise-linear damage curve

A damage curve gives the expected fraction of physical damage
conditional on a hazard intensity and, where relevant, a peril and
vulnerability class. The ratio is neither a probability of damage nor an
annual loss measure.

## Usage

``` r
damage_curve(
  intensity,
  damage_ratio,
  peril = NULL,
  unit = NULL,
  intensity_measure = NULL,
  extrapolation = "constant",
  vulnerability_class = NULL,
  source = NULL
)

# S3 method for class 'damage_curve'
as.data.frame(x, row.names = NULL, optional = FALSE, ...)

# S3 method for class 'damage_curve'
summary(object, ...)

# S3 method for class 'damage_curve'
print(x, ...)

# S3 method for class 'damage_curve'
plot(
  x,
  ...,
  xlab = damage_axis_label(x),
  ylab = "Expected damage ratio",
  ylim = c(0, 1),
  type = "o",
  yaxt = "s",
  yaxs = "i"
)

# S3 method for class 'damage_curve'
lines(x, ..., type = "l")
```

## Arguments

- intensity:

  Real numeric vector of at least two finite, strictly increasing hazard
  intensities. Duplicate knots are not allowed.

- damage_ratio:

  Real numeric vector of the same length, containing finite,
  non-decreasing expected damage ratios between zero and one
  (inclusive). The first ratio need not be zero and the last need not be
  one.

- peril, unit, intensity_measure, vulnerability_class, source:

  Optional non-empty character scalars describing the peril, intensity
  unit and measure, vulnerability class and provenance, respectively.

- extrapolation:

  Behaviour outside the knot domain: `"constant"` (default) uses the
  nearest endpoint ratio, `"NA"` returns a missing ratio, and `"error"`
  rejects out-of-domain predictions. Endpoint extension is a modelling
  assumption, not a physical claim.

- x, object:

  A `damage_curve` object to inspect or plot.

- row.names:

  Optional row names for the data frame of knots.

- optional:

  Logical; see
  [`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html).

- ...:

  Additional base graphics arguments for
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) and
  [`lines()`](https://rdrr.io/r/graphics/lines.html), such as `xlim`,
  `col` and `lwd`. Unused by the other methods.

- xlab, ylab:

  Axis labels. The default x label includes the intensity measure and
  unit, when known.

- ylim:

  Vertical axis limits, defaulting to zero and one.

- type:

  Plot type passed to base graphics. By default,
  [`plot()`](https://rdrr.io/r/graphics/plot.default.html) draws both
  knots and connecting lines;
  [`lines()`](https://rdrr.io/r/graphics/lines.html) draws lines only.

- yaxt:

  Y-axis type; use `"n"` to suppress the percentage axis.

- yaxs:

  Base graphics y-axis style; defaults to `"i"` (no padding).

## Value

`damage_curve()` returns an S3 list with the `intensity` and
`damage_ratio` knots, optional metadata fields and extrapolation policy.
[`summary()`](https://rdrr.io/r/base/summary.html) returns metadata,
knot count and ranges;
[`as.data.frame()`](https://rdrr.io/r/base/as.data.frame.html) returns
the two knot columns. [`print()`](https://rdrr.io/r/base/print.html)
invisibly returns the curve; the graphics methods draw on the current
device.

## Details

Knots are validated as supplied, without sorting, smoothing or inferring
a peril-specific intensity domain. Plots draw the curve only within its
knot domain; set a common `xlim` when comparing curves.

## See also

[`predict_damage_ratio`](https://mharinga.github.io/spatialrisk/reference/predict_damage_ratio.md),
[`shift_damage_curve`](https://mharinga.github.io/spatialrisk/reference/shift_damage_curve.md),
[`add_damage_ratio`](https://mharinga.github.io/spatialrisk/reference/add_damage_ratio.md),
[`add_scenario_loss`](https://mharinga.github.io/spatialrisk/reference/add_scenario_loss.md)

## Author

Martin Haringa

## Examples

``` r
flood <- damage_curve(c(0, 0.5, 1, 2), c(0, 0.10, 0.25, 0.50),
  peril = "flood", unit = "m", intensity_measure = "depth",
  vulnerability_class = "residential", source = "Synthetic illustration")
print(flood)
#> <damage_curve>
#>   peril: flood
#>   vulnerability_class: residential
#>   intensity_measure: depth
#>   unit: m
#>   extrapolation: constant
#>   knots: 4
#>   intensity range: 0 to 2
#>   damage ratio range: 0 to 0.5
summary(flood)
#> $peril
#> [1] "flood"
#> 
#> $vulnerability_class
#> [1] "residential"
#> 
#> $intensity_measure
#> [1] "depth"
#> 
#> $unit
#> [1] "m"
#> 
#> $source
#> [1] "Synthetic illustration"
#> 
#> $extrapolation
#> [1] "constant"
#> 
#> $n_knots
#> [1] 4
#> 
#> $intensity_range
#> [1] 0 2
#> 
#> $damage_ratio_range
#> [1] 0.0 0.5
#> 
as.data.frame(flood)
#>   intensity damage_ratio
#> 1       0.0         0.00
#> 2       0.5         0.10
#> 3       1.0         0.25
#> 4       2.0         0.50
shifted <- shift_damage_curve(flood, 0.3)
plot(flood, xlim = range(c(flood$intensity, shifted$intensity)))
lines(shifted, col = "steelblue", lty = 2)
```
