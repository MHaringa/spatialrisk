# Run from the package root. Timings are machine- and configuration-specific.
# This synthetic benchmark is not run by CRAN.
library(spatialrisk)
if (requireNamespace("pkgload", quietly = TRUE)) pkgload::load_all(".", quiet = TRUE)

benchmark_hazard_extraction <- function(sizes = c(100000L, 1000000L)) {
  file <- tempfile(fileext = ".tif")
  on.exit(unlink(file), add = TRUE)
  raster <- terra::rast(nrows = 1000, ncols = 1000, xmin = 230000,
    xmax = 240000, ymin = 580000, ymax = 590000, crs = "EPSG:28992")
  terra::values(raster) <- 0.5
  terra::writeRaster(raster, file)
  hazard <- read_hazard(file, "flood", "depth", "m")
  for (n in sizes) {
    rows <- seq_len(n)
    data <- data.frame(x = 230000 + (rows %% 1000 + 0.5) * 10,
      y = 580000 + (rows %/% 1000 %% 1000 + 0.5) * 10,
      sum_insured = rep(100000, n), currency = "EUR")
    preparation <- system.time(exposure <- prepare_exposure(
      data, lon = "x", lat = "y", crs = 28992))["elapsed"]
    extraction <- system.time(result <- add_hazard_intensity(exposure, hazard))["elapsed"]
    stopifnot(nrow(result) == n, all(result$hazard_intensity == 0.5),
      sum(result$sum_insured) == n * 100000,
      identical(sf::st_geometry(result), sf::st_geometry(exposure)),
      !terra::inMemory(hazard$data))
    cat(n, "records: preparation", preparation, "s; extraction", extraction, "s\n")
    rm(data, exposure, result)
    gc()
  }
  invisible(NULL)
}

benchmark_hazard_extraction()
