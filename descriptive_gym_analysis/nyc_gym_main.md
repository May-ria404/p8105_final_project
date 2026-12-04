nyc_gym_main
================
Xieyu Liu
2026-11-19

``` r
library(tidyverse)
```

    ## ── Attaching core tidyverse packages ──────────────────────── tidyverse 2.0.0 ──
    ## ✔ dplyr     1.2.1     ✔ readr     2.2.0
    ## ✔ forcats   1.0.1     ✔ stringr   1.6.0
    ## ✔ ggplot2   4.0.3     ✔ tibble    3.3.1
    ## ✔ lubridate 1.9.5     ✔ tidyr     1.3.2
    ## ✔ purrr     1.2.2     
    ## ── Conflicts ────────────────────────────────────────── tidyverse_conflicts() ──
    ## ✖ dplyr::filter() masks stats::filter()
    ## ✖ dplyr::lag()    masks stats::lag()
    ## ℹ Use the conflicted package (<http://conflicted.r-lib.org/>) to force all conflicts to become errors

``` r
library(jsonlite)
```

    ## 
    ## Attaching package: 'jsonlite'
    ## 
    ## The following object is masked from 'package:purrr':
    ## 
    ##     flatten

``` r
library(sf)
```

    ## Linking to GEOS 3.13.0, GDAL 3.8.5, PROJ 9.5.1; sf_use_s2() is TRUE

``` r
library(tidycensus)
```

## Data cleaning: OSM fitness facilities

``` r
data = fromJSON("data_import/nyc_fitness_facilities_main.json") # Extract the elements from the orginal JSON data

gym_data = data[["elements"]]|>
  unnest_wider(tags, names_sep = "_")|>
  unnest_wider(center, names_sep = "_")# expand the nested tags and center columns into separate columns

unnamed_no_sport <- gym_data |>
  filter(
    (is.na(tags_name) | tags_name == ""),
    (is.na(tags_sport) | tags_sport == "")
  ) # identify records with missing name or sport information

# search for these locations on OpenStreetMap and Google Maps to verify their purpose

exclude_ids = c(2555126598,
                2863260454,
                7093921940,
                7177579536,
                9668871087,
                13101010260) # exclude records identified as shops, restaurants, or other unrelated businesses

gym_clean = gym_data |>
  filter(!id %in% exclude_ids)|>
  select(type,
         id,
         lat,
         lon,
         center_lat,
         center_lon,
         tags_name,
         tags_leisure,
         tags_sport
         )|> # select relavant variables
  rename_with(~ str_remove(.x, "^tags_"))|>
  rename_with(~ str_remove(.x, "^addr:")) # Rename columns to remove the "tags_" and "addr:" prefixes
```

``` r
gym_clean = gym_clean|>
  mutate(
    lat = coalesce(lat, center_lat),
    lon = coalesce(lon, center_lon)
  )|>
  select(-center_lat, -center_lon)
# Nodes have their own latitude and longitude
# For ways and relations, use the center coordinates (center_lat and center_lon) to represent their locations
```

``` r
saveRDS(gym_clean, "descriptive_gym_analysis/gym_clean.rds")
```

## Spatial distribution

``` r
tract_geo = readRDS("descriptive_gym_analysis/tract_geo.rds")
boro_sf = st_read("data_import/Borough_Boundaries_20261204.geojson")
```

    ## Reading layer `Borough_Boundaries_20261204' from data source 
    ##   `/Users/lxy/Desktop/p8105_R/p8105_final_project_1/data_import/Borough_Boundaries_20261204.geojson' 
    ##   using driver `GeoJSON'
    ## Simple feature collection with 5 features and 8 fields
    ## Geometry type: MULTIPOLYGON
    ## Dimension:     XY
    ## Bounding box:  xmin: -74.25559 ymin: 40.49613 xmax: -73.70001 ymax: 40.91553
    ## Geodetic CRS:  WGS 84

``` r
nta_sf = st_read("data_import/2020_Neighborhood_Tabulation_Areas_(NTAs)_20261126.geojson")
```

    ## Reading layer `2020_Neighborhood_Tabulation_Areas_(NTAs)_20261126' from data source `/Users/lxy/Desktop/p8105_R/p8105_final_project_1/data_import/2020_Neighborhood_Tabulation_Areas_(NTAs)_20261126.geojson' 
    ##   using driver `GeoJSON'
    ## Simple feature collection with 262 features and 15 fields
    ## Geometry type: MULTIPOLYGON
    ## Dimension:     XY
    ## Bounding box:  xmin: -74.25559 ymin: 40.49613 xmax: -73.70001 ymax: 40.91553
    ## Geodetic CRS:  WGS 84

``` r
population_by_age = readRDS("descriptive_gym_analysis/population_by_age.rds")
```

``` r
# Spatially join gym facilities with census tracts
gym_sf = st_as_sf(gym_clean, 
                  coords = c("lon","lat"), 
                  crs = 4326,
                  remove = F) # Convert gym coordinates into spatial points


ggplot()+
  geom_sf(
    data = boro_sf,
    aes(fill = boroname),
    color = "black",
    linewidth = .4
  )+
  scale_fill_manual(
    name = "Borough",
    values = c(
      "Bronx" = "#8DB7D8",
      "Brooklyn" = "#547FA8",
      "Manhattan" = "#B5A5D5",
      "Queens" = "#78B9B9",
      "Staten Island" = "#E1ABB2"
    )
  )+
  geom_sf(
    data = nta_sf,
    fill = NA,
    color = "gray40",
    linewidth = .2
  )+
  geom_sf(
    data = gym_sf,
    aes(color = "Fitness facilities"),
    size = .5,
    alpha = .7
  )+
  scale_color_manual(
    name = "",
    values = c("Fitness facilities" = "red4")
  )+
  labs(
    title = "Fitness facilities across NYC boroughs",
    x = "Longitude",
    y = "Latitude",
    fill = "Borough"
  )+
  theme_minimal()+
  theme(
    legend.position = "right",
    panel.grid = element_blank()
  )
```

![](nyc_gym_main_files/figure-gfm/unnamed-chunk-6-1.png)<!-- -->

``` r
st_crs(tract_geo)
```

    ## Coordinate Reference System:
    ##   User input: EPSG:2263 
    ##   wkt:
    ## PROJCRS["NAD83 / New York Long Island (ftUS)",
    ##     BASEGEOGCRS["NAD83",
    ##         DATUM["North American Datum 1983",
    ##             ELLIPSOID["GRS 1980",6378137,298.257222101,
    ##                 LENGTHUNIT["metre",1]]],
    ##         PRIMEM["Greenwich",0,
    ##             ANGLEUNIT["degree",0.0174532925199433]],
    ##         ID["EPSG",4269]],
    ##     CONVERSION["SPCS83 New York Long Island zone (US survey foot)",
    ##         METHOD["Lambert Conic Conformal (2SP)",
    ##             ID["EPSG",9802]],
    ##         PARAMETER["Latitude of false origin",40.1666666666667,
    ##             ANGLEUNIT["degree",0.0174532925199433],
    ##             ID["EPSG",8821]],
    ##         PARAMETER["Longitude of false origin",-74,
    ##             ANGLEUNIT["degree",0.0174532925199433],
    ##             ID["EPSG",8822]],
    ##         PARAMETER["Latitude of 1st standard parallel",41.0333333333333,
    ##             ANGLEUNIT["degree",0.0174532925199433],
    ##             ID["EPSG",8823]],
    ##         PARAMETER["Latitude of 2nd standard parallel",40.6666666666667,
    ##             ANGLEUNIT["degree",0.0174532925199433],
    ##             ID["EPSG",8824]],
    ##         PARAMETER["Easting at false origin",984250,
    ##             LENGTHUNIT["US survey foot",0.304800609601219],
    ##             ID["EPSG",8826]],
    ##         PARAMETER["Northing at false origin",0,
    ##             LENGTHUNIT["US survey foot",0.304800609601219],
    ##             ID["EPSG",8827]]],
    ##     CS[Cartesian,2],
    ##         AXIS["easting (X)",east,
    ##             ORDER[1],
    ##             LENGTHUNIT["US survey foot",0.304800609601219]],
    ##         AXIS["northing (Y)",north,
    ##             ORDER[2],
    ##             LENGTHUNIT["US survey foot",0.304800609601219]],
    ##     USAGE[
    ##         SCOPE["Engineering survey, topographic mapping."],
    ##         AREA["United States (USA) - New York - counties of Bronx; Kings; Nassau; New York; Queens; Richmond; Suffolk."],
    ##         BBOX[40.47,-74.26,41.3,-71.8]],
    ##     ID["EPSG",2263]]

``` r
tract_geo = st_transform(tract_geo, crs = 4326) # Transform census tract geometry to WGS84

gym_tract = st_join(
  gym_sf,
  tract_geo,
  join = st_within,
  left = T
) # Assign each gym facility to its corresponding census tract and NTA


# Count gym facilities by neighborhood
gym_count = gym_tract|>
  st_drop_geometry()|>
  filter(!is.na(ntaname))|>
  count(ntaname, name = "n_facilities")

# Calculate population by NTA
nta_pop = tract_geo|>
  left_join(population_by_age |> filter(category == "total"),
            by = "GEOID")|>
  filter(!is.na(ntaname))|>
  group_by(ntaname)|>
  summarise(
    borough = first(boroname),
    population = sum(estimate),
    moe = moe_sum(moe, estimate),
    .groups = "drop"
  )

# calculate gym rate
nta_gym_rate = nta_pop|>
  left_join(gym_count, by = "ntaname")|>
  mutate(
    n_facilities = replace_na(n_facilities, 0),
    gym_rate = if_else(
      population == 0, 
      NA_real_,
      n_facilities / population * 10000
    ),
    low_population = population < 1000
  )
```
