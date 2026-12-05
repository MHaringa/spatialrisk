check_hotspot_highlight_top <- function(x) {
  if (identical(x, "auto")) return(invisible(NULL))
  if (!is.numeric(x) || length(x) != 1L || !is.finite(x) ||
      x < 0 || x != floor(x)) {
    stop("`highlight_top` must be \"auto\" or a single non-negative integer.",
         call. = FALSE)
  }
  invisible(NULL)
}

hotspot_plot_highlights <- function(value, id, highlight_top, ranks) {
  if (!identical(highlight_top, "auto")) return(ranks <= highlight_top)
  highlighted <- rep(FALSE, length(value))
  for (rows in split(seq_along(value), id)) {
    highlighted[rows] <- hotspot_auto_highlights(value[rows])
  }
  highlighted
}

hotspot_two_class_split <- function(sorted) {
  n <- length(sorted)
  positions <- which(diff(sorted) > 0)
  sums <- cumsum(sorted)
  lower <- sums[positions] / positions
  upper <- (sums[n] - sums[positions]) / (n - positions)
  # Maximising between-class variation minimises the two-class WSS.
  between <- (upper - lower)^2 * (positions / n) * (n - positions)
  positions[which.max(between)]
}

hotspot_auto_highlights <- function(value) {
  highlighted <- rep(FALSE, length(value))
  if (length(value) < 2L || any(value < 0) || min(value) == max(value)) {
    return(highlighted)
  }
  # Scaling prevents overflow in sums and preserves relative contributions.
  scaled <- value / max(value)
  sorted <- sort(scaled)
  cut <- hotspot_two_class_split(sorted)
  lower <- sorted[seq_len(cut)]
  upper <- sorted[seq.int(cut + 1L, length(sorted))]
  lower_mean <- mean(lower)
  upper_mean <- mean(upper)
  wss <- sum((lower - lower_mean)^2) + sum((upper - upper_mean)^2)
  pooled_sd <- sqrt(wss / max(length(sorted) - 2L, 1L))
  share <- sum(upper) / sum(sorted)
  if (upper_mean >= 2 * lower_mean &&
      upper_mean - lower_mean >= 4 * pooled_sd && share >= 0.1) {
    highlighted <- scaled >= min(upper)
  }
  highlighted
}

spatialrisk_leaflet_map <- function(point_args, buffer_args = NULL) {
  # These backends do not share marker styling or popup implementations.
  # Restore raw options, including unset values, even if rendering fails.
  previous <- options("mapviewPlatform", "mapviewFgb")
  on.exit(options(previous), add = TRUE)
  options(mapviewPlatform = "leaflet", mapviewFgb = FALSE)
  map <- do.call(mapview::mapview, point_args)
  if (!is.null(buffer_args)) {
    map <- map + do.call(mapview::mapview, buffer_args)
  }
  map
}

style_spatialrisk_map <- function(map, basemaps, highlighted = logical()) {
  calls <- Filter(function(x) identical(x$method, "addCircleMarkers"),
                    map@map$x$calls)
  groups <- unique(unlist(lapply(calls, function(x) x$args[[5]])))
  if (!length(groups)) return(map)
  directory <- system.file("htmlwidgets", package = "spatialrisk")
  script <- paste(readLines(file.path(directory, "map-style.js")), collapse = "\n")
  css <- paste(readLines(file.path(directory, "map-style.css")), collapse = "\n")
  map@map <- htmlwidgets::prependContent(map@map, htmltools::tags$style(css))
  map@map <- htmlwidgets::onRender(map@map, script,
    data = list(groups = as.list(groups), highlighted = as.list(highlighted),
                initialBasemap = basemaps[1]))
  map
}

map_popup_number <- function(x) {
  format(x, big.mark = ",", decimal.mark = ".", trim = TRUE,
          scientific = FALSE, digits = 15)
}

hotspot_point_labels <- function(points, value, ranks) {
  counts <- table(points$id)
  paste0("Rank ", ranks, " of ", unname(counts[as.character(points$id)]),
         " \u00b7 ", value, ": ",
         vapply(points[[value]], map_popup_number, character(1)))
}

map_popup_details <- function(data, row) {
  if (inherits(data, "sf")) data <- sf::st_drop_geometry(data)
  # Use the original data rather than sf plotting columns or projected geometry.
  rows <- lapply(names(data), function(name) {
    value <- data[[name]][row]
    text <- if (is.numeric(value) && !inherits(value, c("Date", "POSIXt"))) {
      map_popup_number(value)
    } else {
      paste(as.character(value), collapse = ", ")
    }
    htmltools::tags$tr(htmltools::tags$th(name, scope = "row"),
                       htmltools::tags$td(text))
  })
  htmltools::tags$details(class = "spatialrisk-popup-details",
    htmltools::tags$summary("Underlying data"),
    htmltools::tags$table(htmltools::tags$tbody(rows)))
}

map_popup_stat <- function(label, value) {
  htmltools::tags$div(class = "spatialrisk-popup-stat",
    htmltools::tags$span(class = "spatialrisk-popup-label", label),
    htmltools::tags$strong(value))
}

map_popup <- function(title, label, value, field, stats, details) {
  as.character(htmltools::tags$section(class = "spatialrisk-popup",
    htmltools::tags$div(class = "spatialrisk-popup-heading", title),
    htmltools::tags$div(class = "spatialrisk-popup-label", label),
    htmltools::tags$div(class = "spatialrisk-popup-value", map_popup_number(value)),
    htmltools::tags$div(class = "spatialrisk-popup-field", field),
    htmltools::tags$div(class = "spatialrisk-popup-stats", stats), details))
}

hotspot_circle_popups <- function(hotspots, points, value, radius) {
  total <- hotspot_sum_column(value)
  vapply(seq_len(nrow(hotspots)), function(i) {
    count <- sum(points$id == hotspots$id[i])
    map_popup(paste("Hotspot", hotspots$id[i]), "Hotspot value",
      hotspots[[total]][i], paste(value, "(sum)"),
      list(map_popup_stat("Contributing records", map_popup_number(count)),
           map_popup_stat("Radius", paste(map_popup_number(radius), "m"))),
      map_popup_details(hotspots, i))
  }, character(1))
}

hotspot_point_popups <- function(points, hotspots, value, ranks) {
  total <- hotspot_sum_column(value)
  counts <- table(points$id)
  indices <- match(points$id, hotspots$id)
  vapply(seq_len(nrow(points)), function(i) {
    map_popup(paste("Hotspot", points$id[i], "\u00b7 contributing record"),
      "Record value", points[[value]][i], value,
      list(map_popup_stat("Hotspot value",
                          map_popup_number(hotspots[[total]][indices[i]])),
           map_popup_stat("Value rank", paste(map_popup_number(ranks[i]), "of",
             map_popup_number(unname(counts[as.character(points$id[i])]))))),
      map_popup_details(points, i))
  }, character(1))
}
