# Polygon-to-disk benchmark

Local measurements on macOS (arm64), R 4.6.2, sf 1.1.4, GEOS 3.13.0,
GDAL 3.8.5, spatialrisk 0.8.5.9000. The input consists of synthetic
building footprints in EPSG:28992: rectangles of different sizes, every
tenth with a courtyard and every seventh with a separate outbuilding.
The file contains a record number and a simulated amount, not observed
insurance data. Results depend on geometry complexity, attributes, file
system, cache state and available memory.

## Direct GeoPackage input

| Features | Batch size | Output | Elapsed (s) | Peak RSS (MiB) |
| ---: | ---: | :--- | ---: | ---: |
| 10,000 | 10,000 | data.frame | 0.515 | 305.8 |
| 10,000 | 10,000 | gpkg | 0.563 | 309.2 |
| 100,000 | 10,000 | data.frame | 5.355 | 391.9 |
| 100,000 | 10,000 | gpkg | 7.512 | 381.0 |
| 1,000,000 | 100,000 | data.frame | 66.105 | 1134.5 |
| 1,000,000 | 100,000 | gpkg | 74.840 | 940.9 |
| 1,000,000 | 10,000 | gpkg | 82.199 | 350.5 |

The tabular output retains all rows. For file output, smaller batches
reduced peak memory in the million-feature example. The last row was
measured after eliminating a redundant final empty read, with a package
build/check also running. These are individual runs, not a controlled
comparison of throughput or a prediction for a particular building register.

## Separate stages with sf input

| Features | Batch size | Read (s) | Compute (s) | Write (s) | Peak RSS (MiB) |
| ---: | ---: | ---: | ---: | ---: | ---: |
| 10,000 | 10,000 | 0.042 | 0.483 | 0.058 | 341.1 |
| 100,000 | 10,000 | 0.512 | 5.040 | 0.449 | 557.7 |

Here the benchmark first reads the complete file with `st_read()`, calls
`polygon_to_disk(..., output = "sf")` and writes the complete point layer
with `st_write()`. Compute includes validation and output assembly. These
are separate measurements, not a breakdown of the streaming times above.

## Comparison with the previous implementation

On the same 10,000 synthetic buildings already loaded in memory, the
original function and validation code from commit `0889ede` took 1.953,
2.050 and 2.067 seconds. With `output = "sf", progress = FALSE` and the
default batch size, the updated function took 0.611, 0.695 and 0.508
seconds. The complete sf results were identical in all three pairs
(`identical()`). This is about 3.4 times faster by median elapsed time
on this sample. File I/O is excluded. The previous function ran first
in each pair and the package check was running concurrently.

## Reproduction

Install the development package, then run each mode in a fresh process
from the repository root. For example, on macOS:

```sh
Rscript --vanilla dev/benchmarks/benchmark-polygon-to-disk.R prepare /tmp/buildings.gpkg 100000
/usr/bin/time -l Rscript --vanilla dev/benchmarks/benchmark-polygon-to-disk.R memory /tmp/buildings.gpkg 10000
/usr/bin/time -l Rscript --vanilla dev/benchmarks/benchmark-polygon-to-disk.R flat /tmp/buildings.gpkg 10000
/usr/bin/time -l Rscript --vanilla dev/benchmarks/benchmark-polygon-to-disk.R stream /tmp/buildings.gpkg 10000
```

Use a new input path for each dataset size. The last argument is the
feature count for `prepare` and the batch size for all other modes.
Preparation is excluded. Times are elapsed seconds from R's `system.time()`,
excluding startup and post-run checks. Peak RSS is the maximum resident
set size reported by macOS `time -l` in bytes divided by 2^20, including
the R runtime, loaded packages, native libraries and checks. It is not
the size of the result or a separate allocation estimate for each stage.
