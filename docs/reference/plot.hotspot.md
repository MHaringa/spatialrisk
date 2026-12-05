# Plot concentration hotspot results

Visualise objects returned by
[`concentration_hotspot()`](https://mharinga.github.io/spatialrisk/reference/concentration_hotspot.md).
The default plot shows hotspot centres, fixed-radius buffers, and the
contributing points. For terra-based results, diagnostic raster layers
can also be plotted.

## Usage

``` r
# S3 method for class 'hotspot'
plot(
  x,
  type = c("concentration", "focal", "rasterized", "updated_focal"),
  color1 = NULL,
  max.rad = NULL,
  ...,
  basemaps = c("Esri.WorldGrayCanvas", "OpenStreetMap", "Esri.WorldImagery"),
  point_size = 3.5,
  point_alpha = 0.65,
  size_by = c("rank", "constant", "value"),
  highlight_top = 0
)
```

## Arguments

- x:

  An object of class `hotspot`.

- type:

  Plot type. `"concentration"` shows hotspot buffers and contributing
  points and works for all hotspot search methods. `"focal"`,
  `"rasterized"`, and `"updated_focal"` are diagnostic terra layers and
  are only available for terra-based results.

- color1:

  Optional colour or colours for hotspot buffers and points. If `NULL`,
  the sequential viridis palette is used, with hotspot rank 1 darkest.
  The final 10 percent at the yellow end is omitted, so the lightest
  colour is yellow-green. Supplied colours are interpolated to the
  number of hotspots without truncation.

- max.rad:

  Backward-compatible alias for `point_size`. Default is `NULL`. Do not
  supply conflicting values for both arguments.

- ...:

  Additional arguments passed to
  [`mapview::mapview()`](https://r-spatial.github.io/mapview/reference/mapView.html)
  for the contributing point layer when `type = "concentration"`, or to
  the raster mapview call for diagnostic raster layers. For circular
  markers, `cex` and `lwd` override the base sizing and outline
  defaults; `alpha.regions` overrides ordinary-record opacity. A
  supplied `label` overrides the rank-and-value hover labels. A supplied
  `popup` overrides the default point popups; `popup = FALSE` disables
  point and hotspot popups.

- basemaps:

  Character vector of basemap providers. The first provider is shown
  initially; the others are available in the layer control. Defaults to
  `"Esri.WorldGrayCanvas"`, `"OpenStreetMap"`, and
  `"Esri.WorldImagery"`. Applied to all map layers and plot types.

- point_size:

  Maximum point radius in screen pixels. Default is `3.5`. Scaled radii
  range from half this value to this value; `size_by = "constant"` uses
  this radius for every point.

- point_alpha:

  Point fill opacity between `0` and `1`. Default is `0.65` for ordinary
  records; highlighted records are fully opaque.

- size_by:

  Point sizing rule. `"rank"` (default) scales by the descending rank of
  the individual value within each hotspot; `"constant"` uses a fixed
  radius; `"value"` scales by square-root-transformed non-negative
  values across all contributing records. Tied values have equal radii.
  Single-record or constant-value groups use `point_size`.

- highlight_top:

  Highlighting rule. Default is `0` (no highlighting). Use `"auto"` to
  highlight a clearly separated upper group of individual values within
  each hotspot, provided it makes a substantial contribution to the
  total. Automatic highlighting may select no records. Alternatively,
  supply a non-negative integer: `1` for the largest or `3` for the
  three largest. Ties at a numeric cutoff are included.

## Value

A `mapview` object.

## Details

The observed-points hotspot method does not create terra raster or focal
objects. For observed-points results, use `type = "concentration"`.
Ordinary point markers have no outline. Highlighted records use a
contrasting double ring and are drawn on top of other records.
Highlighting is assessed within each hotspot, not from the hotspot's
rank in the portfolio.

Automatic highlighting is a descriptive visual heuristic, not an outlier
test. For each hotspot with non-negative, non-constant values, it finds
the two-class natural-break partition minimising within-class squared
deviations. The upper class is highlighted only if its mean is at least
twice the lower mean, the difference in means is at least four pooled
within-class standard deviations, and it accounts for at least 10
percent of the hotspot total. The pooled deviation is
`sqrt(WSS / max(n - 2, 1))`. Equal values are never split between
classes. If no upper class qualifies, no records are highlighted.
Single-record, constant-value and signed-value hotspots are not
automatically highlighted. The calculation is deterministic and does not
change the hotspot result. Numeric `highlight_top` settings remain
available when a fixed number of records is preferred.

On `"OpenStreetMap"` and `"Esri.WorldImagery"`, ordinary markers gain a
thin white outline; other basemaps restore their original style. The
geographic hotspot circles always retain the search radius, regardless
of the point sizing rule. Rank-based marker sizes compare positions
within hotspots, not absolute values between hotspots. Hotspot popups
show the total value, contributing-record count and radius. Point popups
show the record value, its within-hotspot rank and the hotspot total.
Original attributes remain available under expandable details; hover
labels show both within-hotspot rank and individual value. Values use
the units of the selected column, without assuming a currency. Plotting
does not modify the hotspot result. Concentration plots use Leaflet
rather than mapview's FlatGeobuf or WebGL backends so markers and popups
share a compatible renderer. Existing mapview options are restored after
constructing the plot.
