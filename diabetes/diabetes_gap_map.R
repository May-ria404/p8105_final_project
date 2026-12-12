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
  tracts |>
    dplyr::select(GEOID, boroname, ntaname) |>
    dplyr::left_join(ranked, by = "GEOID")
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
  colors <- c("#A63603", "#FE9929", "#D1D5DB", "#F5F5F5")
  labels <- c("Gap with no distance change", "Gap despite shorter distance",
              "Other tracts", "No estimate")

  leaflet(g) |>
    addProviderTiles("CartoDB.Positron") |>
    addPolygons(
      fillColor = unname(colors[group]), fillOpacity = 0.8,
      color = "white", weight = 0.4,
      label = paste(g$boroname, g$GEOID, labels[group], sep = " | ")
    ) |>
    addLegend(position = "bottomright", colors = colors, labels = labels,
              opacity = 0.8, title = "Diabetes and fitness access")
}
