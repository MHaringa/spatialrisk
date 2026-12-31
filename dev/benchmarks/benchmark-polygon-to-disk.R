# Use a local installation of the package being measured. From the package root:
# Rscript --vanilla dev/benchmarks/benchmark-polygon-to-disk.R prepare /tmp/buildings.gpkg 100000
# /usr/bin/time -l Rscript --vanilla dev/benchmarks/benchmark-polygon-to-disk.R stream /tmp/buildings.gpkg 25000
# Repeat with modes memory and flat, using a fresh R process for each measurement.
# On Linux use /usr/bin/time -v instead. Preparation is outside the measurement.
library(spatialrisk)

# A regular street grid of synthetic footprints, with courtyards and outbuildings.
buildings <- function(i) {
  x <- 120000 + (i %% 1000) * 30
  y <- 430000 + (i %/% 1000) * 30
  w <- 9 + i %% 7
  h <- 10 + i %% 9
  box <- function(x, y, w, h) {
    sprintf("(%d %d,%d %d,%d %d,%d %d,%d %d)",
            x, y, x + w, y, x + w, y + h, x, y + h, x, y)
  }
  outer <- box(x, y, w, h)
  rings <- ifelse(i %% 10 == 0, paste0(outer, ",", box(x + 2, y + 2, 4, 4)), outer)
  shed <- ifelse(i %% 7 == 0, paste0(",(", box(x + w + 2, y, 4, 3), ")"), "")
  wkt <- paste0("MULTIPOLYGON ((", rings, ")", shed, ")")
  sf::st_sf(record = i, amount = (i %% 97) * 1000,
            geometry = sf::st_as_sfc(wkt, crs = 28992))
}

benchmark <- function(mode, path, size) {
  stopifnot(is.finite(size), size > 0)
  if (mode == "prepare") {
    stopifnot(!file.exists(path))
    for (first in seq(1L, size, by = 10000L)) {
      p <- buildings(first:min(size, first + 9999L))
      sf::st_write(p, path, layer = "buildings", append = first > 1, quiet = TRUE)
    }
    return(invisible(NULL))
  }
  n <- sf::st_layers(path, do_count = TRUE)$features[[1]]
  out <- tempfile(fileext = ".gpkg")
  on.exit(unlink(out))
  elapsed <- function(code) unname(system.time(force(code))["elapsed"])
  result <- switch(mode,
    memory = {
      read <- elapsed(p <- sf::st_read(path, quiet = TRUE, fid_column_name = "fid"))
      compute <- elapsed(d <- polygon_to_disk(p, output = "sf", batch_size = size,
                                               progress = FALSE))
      stopifnot(nrow(d) == n, all(d$record == seq_len(n)), all(d$object_radius > 0))
      write <- elapsed(sf::st_write(d, out, layer = "disks", quiet = TRUE,
                                    layer_options = "FID=key_id"))
      c(read_s = read, compute_s = compute, write_s = write)
    },
    flat = {
      total <- elapsed(d <- polygon_to_disk(path, batch_size = size, progress = FALSE))
      stopifnot(nrow(d) == n, all(d$record == seq_len(n)), all(d$object_radius > 0))
      c(total_s = total)
    },
    stream = {
      total <- elapsed(polygon_to_disk(path, output = "gpkg", filename = out,
                                       batch_size = size, progress = FALSE))
      stopifnot(sf::st_layers(out, do_count = TRUE)$features[[1]] == n)
      c(total_s = total)
    },
    stop("Use prepare, memory, flat or stream.")
  )
  print(data.frame(mode = mode, features = n, batch_size = size, as.list(result)))
}

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) == 3L)
benchmark(args[1], args[2], as.integer(args[3]))
