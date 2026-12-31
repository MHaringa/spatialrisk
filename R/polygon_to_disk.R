#' Convert polygons and multipolygons to minimum enclosing disks
#'
#' @md
#' @description Convert each polygon or multipolygon into one minimum
#'   enclosing disk. Read footprints in batches from an sf object or a
#'   GeoPackage and return their centres and radii, or write them to disk.
#' @param x An sf object or a path to a GeoPackage. Features must be valid,
#'   non-empty, two-dimensional POLYGON or MULTIPOLYGON geometries in a
#'   suitable projected CRS with linear units convertible to metres.
#' @param layer Input GeoPackage layer name. Omit for an sf object or if
#'   there is just one suitable polygon layer.
#' @param output Return a `"data.frame"` (default), return `"sf"` points,
#'   or write a `"gpkg"` file. Use `output = "sf"` for the previous behaviour.
#' @param filename Path to a new .gpkg file, required only for `output = "gpkg"`.
#'   Existing files are not overwritten.
#' @param batch_size Positive integer number of features per batch. This
#'   controls temporary storage, not the number of rows returned.
#' @param progress If TRUE, print the feature count, percentage complete,
#'   elapsed time and estimated remaining time after each batch.
#' @return All formats retain the non-geometry attributes and add
#'   `object_radius` in metres. The centre coordinates remain in the
#'   input CRS and its original units.
#'
#'   * `"data.frame"`: one ordinary data frame with additional columns
#'     `x` and `y`. Retrieve the CRS with `attr(disks, "crs")`.
#'   * `"sf"`: one sf object with POINT geometries in the input CRS.
#'   * `"gpkg"`: the output path, invisibly. The layer `disks` contains
#'     POINT geometries in the input CRS.
#'
#'   An existing `object_radius` column, or `x` or `y` for data frame
#'   output, causes an error rather than being overwritten.
#'   Missing attribute values are retained. A missing, empty or invalid
#'   polygon stops conversion; no feature is silently discarded.
#' @details Rows follow the input sf order or increasing GeoPackage
#'   feature ID. GeoPackage reads use the indexed primary key, including
#'   non-consecutive IDs. In memory, this key is retained as a character
#'   column under its original name to preserve 64-bit IDs. In a new
#'   GeoPackage it remains the feature ID; use `fid_column_name` in
#'   [sf::st_read()] to expose it as a column.
#'
#'   In-memory results contain all features. To limit memory for both input
#'   and output, supply a GeoPackage path and use `output = "gpkg"`. Batches
#'   are appended to a temporary file in the destination directory.
#'
#'   GEOS (3.8 or later) constructs the minimum bounding circle. Its
#'   symmetric polygonal rendering is used only to recover its centre.
#'   The radius is recomputed from all original vertices with a small
#'   outward rounding guard. This is a numerical enclosure, not an
#'   area-equivalent disk. Its centre need not belong to the polygon.
#' @examples
#' p <- sf::st_as_sfc(c("POLYGON ((0 0, 20 0, 20 10, 0 10, 0 0))",
#'                      "POLYGON ((40 0, 50 0, 50 10, 40 10, 40 0))"), crs = 3857)
#' objects <- sf::st_sf(weight = c(3, 5), geometry = p)
#' if (utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") >= 0) {
#'   disks <- polygon_to_disk(objects, progress = FALSE)
#'   upper <- concentration_hotspot(
#'     disks, "weight", x = "x", y = "y", crs = attr(disks, "crs"),
#'     radius = 15, object_radius = "object_radius", progress = FALSE
#'   )
#'   lower <- radius_sum(
#'     upper$hotspots, objects, "weight", radius = 15, x_targets = "x",
#'     y_targets = "y", crs_targets = attr(disks, "crs"), progress = FALSE
#'   )$radius_sum
#'   c(lower = lower, upper = upper$hotspots$weight_sum)
#'   points <- polygon_to_disk(objects, output = "sf", progress = FALSE)
#' }
#' \dontrun{
#' # Read just one polygon batch at a time; return a single data frame.
#' disks <- polygon_to_disk("bag.gpkg")
#' # For larger collections, stream both the input and the output.
#' polygon_to_disk("bag.gpkg", layer = "buildings", output = "gpkg",
#'                 filename = "building-disks.gpkg")
#' }
#' @export
polygon_to_disk <- function(x, layer = NULL, output = c("data.frame", "sf", "gpkg"),
                            filename = NULL, batch_size = 100000L, progress = TRUE) {
  output <- match.arg(output)
  check_hotspot_progress(progress)
  if (!is.numeric(batch_size) || length(batch_size) != 1L ||
      !is.finite(batch_size) || batch_size < 1 || batch_size > .Machine$integer.max ||
      batch_size != floor(batch_size)) {
    stop("`batch_size` must be a positive integer.", call. = FALSE)
  }
  if (utils::compareVersion(sf::sf_extSoftVersion()[["GEOS"]], "3.8.0") < 0)
    stop("Minimum enclosing disks require GEOS 3.8 or later.", call. = FALSE)
  if (output == "gpkg") {
    check_disk_path(filename, writing = TRUE)
    tmp <- tempfile("disks-", tmpdir = dirname(filename), fileext = ".gpkg")
    on.exit(unlink(c(tmp, paste0(tmp, c("-wal", "-shm", "-journal")))), add = TRUE)
  } else if (!is.null(filename)) {
    stop("Supply `filename` only for GeoPackage output.", call. = FALSE)
  }

  started <- proc.time()[["elapsed"]]
  from_file <- !inherits(x, "sf")
  if (from_file) {
    source <- disk_layer(x, layer)
    total <- source$total
  } else {
    if (!is.null(layer)) stop("Use `layer` only with a GeoPackage.", call. = FALSE)
    total <- nrow(x)
  }

  batches <- max(1, ceiling(total / batch_size))
  if (output != "gpkg") parts <- vector("list", batches)
  done <- 0
  last <- NULL
  for (k in seq_len(batches)) {
    n <- min(batch_size, total - done)
    if (from_file) {
      batch <- read_disk_batch(source, last, batch_size)
      if (nrow(batch) != n)
        stop("GeoPackage feature count changed during conversion.", call. = FALSE)
      last <- batch[[source$fid]][n]
    } else if (batches == 1L) {
      batch <- x
    } else {
      # For in-memory results, attach the original attributes only once.
      rows <- done + seq_len(n)
      batch <- if (output == "gpkg") {
        x[rows, , drop = FALSE]
      } else {
        sf::st_sf(geometry = sf::st_geometry(x)[rows])
      }
    }
    if (k == 1L) {
      check_disk_columns(if (from_file) batch else x, output)
      crs <- sf::st_crs(batch)
    }
    disks <- disk_batch(batch, output == "data.frame", done)
    rm(batch)
    if (output == "gpkg") {
      write_disk_batch(disks, tmp, k > 1L, if (from_file) source$fid)
    } else {
      parts[[k]] <- disks
    }
    rm(disks)
    done <- done + n
    if (progress) disk_progress(done, total, started)
  }

  if (output == "gpkg") {
    # Publish only a complete file, without replacing an existing destination.
    if (!suppressWarnings(file.link(tmp, filename)) &&
        !file.copy(tmp, filename, overwrite = FALSE))
      stop("Could not create the output GeoPackage without overwriting a file.",
           call. = FALSE)
    return(invisible(filename))
  }
  assemble_disks(parts, if (!from_file) x, output, crs)
}

disk_batch <- function(batch, flat, offset) {
  metres <- check_accumulation_polygons(batch, offset)
  geometry <- sf::st_geometry(batch)
  if (nrow(batch)) {
    centres <- sf::st_centroid(sf::st_minimum_bounding_circle(geometry))
    xy <- sf::st_coordinates(centres)
    radii <- enclosing_radii_cpp(geometry, xy, metres)
  } else {
    centres <- sf::st_sfc(sf::st_point(), crs = sf::st_crs(batch))[0]
    xy <- matrix(numeric(), 0, 2)
    radii <- numeric()
  }
  if (flat) {
    batch <- as.data.frame(sf::st_drop_geometry(batch))
    batch$x <- xy[, 1]
    batch$y <- xy[, 2]
  } else {
    sf::st_geometry(batch) <- centres
  }
  batch$object_radius <- radii
  batch
}

assemble_disks <- function(parts, original, output, crs) {
  if (length(parts) == 1L) {
    result <- parts[[1L]]
  } else if (!is.null(original)) {
    # Keep the original attribute types, row names and sf metadata.
    if (output == "sf") {
      result <- original
      sf::st_geometry(result) <- do.call(c, lapply(parts, sf::st_geometry))
    } else {
      result <- as.data.frame(sf::st_drop_geometry(original))
      result$x <- unlist(lapply(parts, "[[", "x"), use.names = FALSE)
      result$y <- unlist(lapply(parts, "[[", "y"), use.names = FALSE)
    }
    result$object_radius <- unlist(lapply(parts, "[[", "object_radius"), use.names = FALSE)
  } else if (output == "sf") {
    points <- do.call(c, lapply(parts, sf::st_geometry))
    attrs <- data.table::rbindlist(lapply(parts, sf::st_drop_geometry))
    result <- data.table::setDF(attrs)
    result[[attr(parts[[1L]], "sf_column")]] <- points
    result <- sf::st_as_sf(result)[names(parts[[1L]])]
  } else {
    result <- data.table::setDF(data.table::rbindlist(parts))
  }
  if (output == "data.frame") attr(result, "crs") <- crs
  result
}

disk_progress <- function(done, total, started) {
  elapsed <- proc.time()[["elapsed"]] - started
  fraction <- if (total) done / total else 1
  remaining <- elapsed * (1 - fraction) / fraction
  hotspot_progress(TRUE, sprintf(
    "Processed %.0f/%.0f features (%.1f%%); elapsed %.1f s; remaining ~%.1f s",
    done, total, 100 * fraction, elapsed, remaining
  ))
}

check_disk_path <- function(path, writing) {
  if (!is.character(path) || length(path) != 1L || is.na(path) ||
      !endsWith(tolower(path), ".gpkg") || dir.exists(path)) {
    stop(if (writing) "Supply a .gpkg path in `filename`." else
           "Supply an sf polygon object or a GeoPackage (.gpkg) path in `x`.",
         call. = FALSE)
  }
  if (writing && file.exists(path))
    stop("Output file already exists; choose a new `filename`.", call. = FALSE)
  if (writing && !dir.exists(dirname(path)))
    stop("Output directory does not exist.", call. = FALSE)
  if (!writing && !file.exists(path))
    stop("Input GeoPackage does not exist.", call. = FALSE)
}

check_disk_columns <- function(x, output) {
  if (anyDuplicated(names(x)) || sum(vapply(x, inherits, logical(1), "sfc")) != 1L)
    stop("Supply unique column names and one geometry column.", call. = FALSE)
  if (!nrow(x) && !inherits(sf::st_geometry(x),
                            c("sfc_POLYGON", "sfc_MULTIPOLYGON", "sfc_GEOMETRY")))
    stop("Expected a POLYGON or MULTIPOLYGON layer.", call. = FALSE)
  reserved <- c("object_radius", if (output == "data.frame") c("x", "y"))
  columns <- if (output == "gpkg") tolower(names(x)) else names(x)
  conflict <- intersect(reserved, columns)
  if (length(conflict))
    stop("Output column(s) already exist: ", paste(conflict, collapse = ", "),
         ".", call. = FALSE)
}

disk_identifier <- function(name) {
  paste0('"', gsub('"', '""', name, fixed = TRUE), '"')
}

disk_query <- function(path, sql, fid = character()) {
  sf::st_read(path, query = sql, drivers = "GPKG", quiet = TRUE,
              optional = TRUE, int64_as_string = TRUE, fid_column_name = fid,
              promote_to_multi = FALSE)
}

disk_layer <- function(path, layer) {
  check_disk_path(path, writing = FALSE)
  layers <- disk_query(path, "SELECT * FROM gpkg_geometry_columns")
  if (!is.null(layer)) {
    if (!is.character(layer) || length(layer) != 1L || is.na(layer) ||
        !layer %in% layers$table_name)
      stop("Select an existing GeoPackage `layer`.", call. = FALSE)
    layers <- layers[layers$table_name == layer, , drop = FALSE]
  }

  # Mixed POLYGON/MULTIPOLYGON layers are often declared as GEOMETRY.
  types <- toupper(layers$geometry_type_name)
  for (i in which(types == "GEOMETRY")) {
    geom <- disk_identifier(layers$column_name[i])
    sql <- sprintf("SELECT ST_GeometryType(%s) AS kind FROM %s WHERE %s IS NOT NULL LIMIT 1",
                   geom, disk_identifier(layers$table_name[i]), geom)
    kind <- disk_query(path, sql)$kind
    if (length(kind)) types[i] <- toupper(kind)
  }
  candidates <- layers$table_name[types %in% c("POLYGON", "MULTIPOLYGON") &
                                    layers$z != 1 & layers$m != 1]
  if (length(candidates) > 1L) {
    info <- sf::st_layers(path)
    projected <- vapply(info$crs[match(candidates, info$name)], function(crs) {
      tryCatch(is.finite(metres_in_planar_crs(crs)), error = function(e) FALSE)
    }, logical(1))
    candidates <- candidates[projected]
  }
  if (!length(candidates))
    stop("No suitable two-dimensional POLYGON or MULTIPOLYGON layer.", call. = FALSE)
  if (length(candidates) != 1L)
    stop("Multiple polygon layers; specify `layer`: ",
         paste(candidates, collapse = ", "), ".", call. = FALSE)

  table <- disk_identifier(candidates)
  literal <- gsub("'", "''", candidates, fixed = TRUE)
  sql <- sprintf("SELECT name FROM pragma_table_info('%s') WHERE pk = 1", literal)
  fid <- disk_query(path, sql)$name
  if (length(fid) != 1L)
    stop("The GeoPackage layer needs an integer feature identifier.", call. = FALSE)
  total <- disk_query(path, paste("SELECT COUNT(*) AS n FROM", table))$n
  list(path = path, table = table, fid = fid, total = as.numeric(total))
}

read_disk_batch <- function(source, last, size) {
  key <- disk_identifier(source$fid)
  # Seek on the indexed integer primary key. Never round a 64-bit FID via double.
  where <- ""
  if (!is.null(last)) {
    if (length(last) != 1L || !grepl("^-?[0-9]+$", last))
      stop("Invalid GeoPackage feature identifier.", call. = FALSE)
    where <- paste("WHERE", key, ">", last)
  }
  sql <- sprintf("SELECT * FROM %s %s ORDER BY %s LIMIT %d",
                 source$table, where, key, size)
  disk_query(source$path, sql, source$fid)
}

write_disk_batch <- function(disks, path, append, fid) {
  # Keep ordinary attributes named fid or geom distinct from driver fields.
  used <- tolower(setdiff(names(disks), attr(disks, "sf_column")))
  if (!is.null(fid)) {
    # sf determines field types before removing the FID column.
    disks <- disks[c(setdiff(names(disks), fid), fid)]
  }
  key <- if (is.null(fid)) utils::tail(make.unique(c(used, "fid"), sep = "_"), 1) else fid
  geom <- utils::tail(make.unique(c(used, "geom"), sep = "_"), 1)
  options <- if (!append) c(paste0("FID=", key), paste0("GEOMETRY_NAME=", geom))
  sf::st_write(disks, path, layer = "disks", driver = "GPKG",
               fid_column_name = fid, layer_options = options,
               append = append, quiet = TRUE)
}
