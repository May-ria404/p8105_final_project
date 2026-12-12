# NYC diabetes and fitness access | interactive census tract map

# Use build_gap_map(gap_geo) with the analysis object, or build_gap_map()
# from the project to reproduce the map from the two shared RDS files.

prepare_gap_data <- function() {
  d <- readRDS(here::here("data_import", "diabetes", "tract_fitness_access.rds"))
  tracts <- readRDS(here::here("descriptive_gym_analysis", "tract_geo.rds"))
  stopifnot(!anyDuplicated(d$GEOID), !anyDuplicated(tracts$GEOID),
            all(d$GEOID %in% tracts$GEOID))

  # Rank all analyzed tracts before joining the full set of polygons.

  ranked <- d |>
    dplyr::ungroup() |>
    dplyr::mutate(
      diabetes_q = dplyr::ntile(diabetes_prev, 4),
      distance_q = dplyr::ntile(nearest_any_km, 4),
      remaining_gap = diabetes_q == 4 & distance_q == 4,
      improved = distance_saved_km > 0
    )
  # Preserve the sf geometry even when the script is sourced in a fresh R session.
  tracts[, c("GEOID", "boroname", "ntaname")] |>
    dplyr::left_join(ranked, by = "GEOID")
}

# Make a small standalone drawing of each tract for the hover label.
# Each outline gets its own scale. Distances and the map layer stay unchanged.
tract_preview <- function(shape, color, place, id) {
  # A multipolygon can contain islands and holes. Draw each ring separately.
  rings <- do.call(c, shape)
  xy <- do.call(rbind, rings)
  x <- xy[, 1] - min(xy[, 1])
  y <- max(xy[, 2]) - xy[, 2]
  scale <- 124 / max(x, y)
  x <- round(68 + (x - max(x) / 2) * scale)
  y <- round(68 + (y - max(y) / 2) * scale)
  groups <- rep(seq_along(rings), vapply(rings, nrow, integer(1)))
  paths <- vapply(split(paste(x, y), groups), paste, character(1), collapse = " ")
  outline <- paste0("M", paths, "Z", collapse = " ")

  htmltools::HTML(paste0(
    "<svg width='136' height='136' viewBox='0 0 136 136' aria-hidden='true'>",
    "<path d='", outline, "' fill='", color, "' fill-rule='evenodd' ",
    "stroke='#233e50' stroke-width='1.6' stroke-linejoin='round'/></svg>",
    "<strong>", place, "</strong><br>Tract ", id
  ))
}

build_gap_map <- function(gap_geo = prepare_gap_data()) {
  library(leaflet)

  # Keep the original geometry for analysis and exclude empty shapes only here.

  g <- sf::st_transform(gap_geo[!sf::st_is_empty(gap_geo), ], 4326)
  group <- with(g, dplyr::case_when(
    is.na(remaining_gap) ~ 4L,
    remaining_gap & improved ~ 2L,
    remaining_gap ~ 1L,
    TRUE ~ 3L
  ))
  colors <- c("#B63C0C", "#FFA51D", "#CFD6DC", "#F5F5F3")
  labels <- c("Gap, no distance change", "Gap, shorter distance",
              "Other analyzed tracts", "No prevalence estimate")
  place <- htmltools::htmlEscape(paste(g$ntaname, g$boroname, sep = ", "))
  center <- htmltools::htmlEscape(g$nearest_public_name)
  row <- function(label, value) {
    paste0("<div style='display:flex;justify-content:space-between;gap:10px'>",
           "<span>", label, "</span><b>", value, "</b></div>")
  }
  km <- function(x) sprintf("%.2f km", x)
  saved <- ifelse(g$distance_saved_km > 0 & g$distance_saved_km < 0.0005,
                  "&lt;1 m", sprintf("%.0f m", 1000 * g$distance_saved_km))
  popup <- paste0(
    "<div style='width:235px;font:13px/1.65 Arial,sans-serif;color:#203244'>",
    "<strong style='font-size:15px'>", place, "</strong><br>",
    "<span style='color:#576678'>Tract ", g$GEOID, "</span>",
    "<div style='border-top:3px solid ", colors[group], ";margin:6px 0'></div>",
    "<strong>", labels[group], "</strong>",
    ifelse(group == 4L, "", paste0(
      row("Adult diabetes prevalence", sprintf("%.1f%%", g$diabetes_prev)),
      row("Nearest commercial gym", km(g$nearest_commercial_km)),
      row("Nearest public center", km(g$nearest_public_km)),
      row("Nearest of either type", km(g$nearest_any_km)),
      row("Distance saved", saved),
      "<div style='font-size:12px;color:#526372;margin-top:7px'>",
      "Closest public center<br><b>", center, "</b><br>",
      "Straight-line distances from the tract population center.</div>"
    )), "</div>"
  )

  # Draw the previews in projected coordinates, separate from the live map.
  previews <- Map(tract_preview, sf::st_geometry(sf::st_transform(g, 32618)),
                  colors[group], place, g$GEOID)

  # Draw the tract layer directly so the page works without a basemap API key.

  leaflet(g, width = "100%", height = 650, options = leafletOptions(
    zoomSnap = 0.25, zoomDelta = 0.5, preferCanvas = FALSE,
    scrollWheelZoom = FALSE, attributionControl = TRUE
  )) |>
    addPolygons(
      layerId = ~GEOID, fillColor = colors[group],
      fillOpacity = ifelse(group <= 2L, 0.96, 0.88),
      color = ifelse(group <= 2L, colors[group], "#FFFFFF"),
      weight = ifelse(group <= 2L, 0.85, 0.3), smoothFactor = 0.3,
      label = previews,
      labelOptions = labelOptions(
        className = "tract-preview", textsize = "13px", direction = "auto",
        style = list("white-space" = "normal", "width" = "170px",
                     "text-align" = "center", "padding" = "9px",
                     "pointer-events" = "none")
      ),
      popup = popup, popupOptions = popupOptions(maxWidth = 255, offset = c(0, -18)),
      highlightOptions = highlightOptions(color = "#18354A", weight = 1.8,
                                          opacity = 1, bringToFront = FALSE)
    ) |>
    addLegend(position = "bottomleft", colors = colors, labels = labels,
              opacity = 1, title = "Fitness access gaps")
}
