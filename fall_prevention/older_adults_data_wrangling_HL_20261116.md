Fall Prevention and Fitness Resources in NYC
================
Hongtong Lin

## Fall hospitalization data

``` r
fall_df <- 
  read_csv(here("data_import", 
                "fall_prevention",
                "NYC EH Data Portal - Fall-related hospitalizations (age 65) (filtered).csv"))

dim(fall_df)                 # rows x columns
```

    ## [1] 325  11

``` r
glimpse(fall_df)             # column names, types, first values
```

    ## Rows: 325
    ## Columns: 11
    ## $ TimePeriod                   <dbl> 2023, 2023, 2023, 2023, 2023, 2023, 2023, 2023, 2…
    ## $ GeoTypePretty                <chr> "Citywide", "Borough", "Borough", "Borough", "Bor…
    ## $ GeoTypeDesc                  <chr> "Citywide", "Borough", "Borough", "Borough", "Bor…
    ## $ GeoID                        <dbl> 1, 1, 2, 3, 4, 5, 201, 202, 203, 204, 205, 206, 2…
    ## $ GeoRank                      <dbl> 0, 1, 1, 1, 1, 1, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6, 6…
    ## $ BoroID                       <chr> "-", "1", "2", "3", "4", "5", "1", "1", "1", "1",…
    ## $ Borough                      <chr> "-", "Bronx", "Brooklyn", "Manhattan", "Queens", …
    ## $ Geography                    <chr> "New York City", "Bronx", "Brooklyn", "Manhattan"…
    ## $ Area                         <chr> "New York City", "Bronx", "Brooklyn", "Manhattan"…
    ## $ Number                       <dbl> 21098, 3803, 5020, 4799, 5047, 1951, 231, 107, 15…
    ## $ `Rate per 100,000 (age 65+)` <dbl> 1475.1, 1836.1, 1219.1, 1534.1, 1211.6, 2386.0, 1…

``` r
fall_df |> slice_head(n = 3) # a few real rows
```

    ## # A tibble: 3 × 11
    ##   TimePeriod GeoTypePretty GeoTypeDesc GeoID GeoRank BoroID Borough  Geography     Area 
    ##        <dbl> <chr>         <chr>       <dbl>   <dbl> <chr>  <chr>    <chr>         <chr>
    ## 1       2023 Citywide      Citywide        1       0 -      -        New York City New …
    ## 2       2023 Borough       Borough         1       1 1      Bronx    Bronx         Bronx
    ## 3       2023 Borough       Borough         2       1 2      Brooklyn Brooklyn      Broo…
    ## # ℹ 2 more variables: Number <dbl>, `Rate per 100,000 (age 65+)` <dbl>

### tidy up fall data

``` r
fall_df |> 
  count(TimePeriod, GeoTypePretty) # confirm the overall structure
```

    ## # A tibble: 15 × 3
    ##    TimePeriod GeoTypePretty     n
    ##         <dbl> <chr>         <int>
    ##  1       2019 Borough           5
    ##  2       2019 CD               59
    ##  3       2019 Citywide          1
    ##  4       2020 Borough           5
    ##  5       2020 CD               59
    ##  6       2020 Citywide          1
    ##  7       2021 Borough           5
    ##  8       2021 CD               59
    ##  9       2021 Citywide          1
    ## 10       2022 Borough           5
    ## 11       2022 CD               59
    ## 12       2022 Citywide          1
    ## 13       2023 Borough           5
    ## 14       2023 CD               59
    ## 15       2023 Citywide          1

``` r
fall_clean <- 
  fall_df |>
  janitor::clean_names() |>              
  rename(falls_n    = number,
         falls_rate = rate_per_100_000_age_65,
         year       = time_period) |>
  mutate(pop65 = falls_n / falls_rate * 1e5) # 65+ older adults population
```

### yearly trend table checked

``` r
fall_trend <- 
  fall_clean |>
  filter(geo_type_pretty %in% c("Citywide", "Borough")) |>
  select(year, geography, falls_n, falls_rate)

# during covid (2020-2021), there might be dips in hospitalizations because people avoided going to hospitals that time.
# confirm the dips:

fall_trend |>
  ggplot(aes(x = year, y = falls_rate, color = geography)) +
  geom_line() + 
  geom_point()
```

![](older_adults_data_wrangling_HL_20261116_files/figure-gfm/yearly%20trend%20table%20checked-1.png)<!-- -->

### Community District data pooled

``` r
fall_cd <- 
  fall_clean |>
  filter(geo_type_pretty == "CD") |>
  group_by(
    boro_cd = as.integer(geo_id), 
    cd_name = geography, 
    borough) |>
  summarise(
    falls_n    = sum(falls_n),
    pop65_yrs  = sum(pop65),                     # person-years at risk
    falls_rate = falls_n / pop65_yrs * 1e5,      # pooled 2019–2023 rate
    pop65      = pop65_yrs / n_distinct(year),   # average yearly 65+ population
    .groups = "drop"
  )
```

### check if covid period affects hospitalization rate

``` r
fall_cd_nocovid <- 
  fall_clean |>
  filter(
    geo_type_pretty == "CD", 
    !year %in% c(2020, 2021)) |>
  group_by(boro_cd = as.integer(geo_id)) |>
  summarise(rate_nocovid = sum(falls_n) / sum(pop65) * 1e5, 
            .groups = "drop")


# #Because fall-related hospitalizations dipped in 2020–2021, 
# we recomputed district rates excluding those years; 
# rankings were nearly identical (Spearman ρ = 0.986), so we report pooled 2019–2023 rates.

fall_cd |>
  left_join(fall_cd_nocovid, by = "boro_cd") |>
  summarise(spearman = cor(falls_rate, rate_nocovid, method = "spearman")) 
```

    ## # A tibble: 1 × 1
    ##   spearman
    ##      <dbl>
    ## 1    0.986

### polish the final plot

``` r
# --- boroughs and citywide benchmark ---
boro_trend <- 
  fall_trend |> 
  filter(geography != "New York City")

nyc_trend  <- 
  fall_trend |> 
  filter(geography == "New York City")

nyc_2023 <- 
  nyc_trend |> 
  filter(year == 2023) |> 
  pull(falls_rate)


# --- colorbind friendly colors assignment ---
oi <- palette.colors(palette = "Okabe-Ito", names = TRUE)

boro_colors <- c(
  "Bronx"         = oi[["vermillion"]],
  "Brooklyn"      = oi[["bluishgreen"]],
  "Manhattan"     = oi[["blue"]],
  "Queens"        = oi[["reddishpurple"]],
  "Staten Island" = oi[["skyblue"]]
)




nyc_label_y <-
  nyc_trend |> 
  filter(year %in% 2022:2023) |> pull(falls_rate) |> mean()


boro_trend |> 
  ggplot(aes(x = year, y = falls_rate,
             color = geography, shape = geography)) +

  # shaded COVID years (drawn first so it sits behind the lines)
  annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
           fill = "grey90") +
  annotate("text", x = 2020.5, y = Inf, label = "COVID-19 years\n(2020–2021)",
         vjust = 1.3, size = 3.2, color = "grey40") +
  
  # borough lines + points (in the legend)
  geom_line(linewidth = 0.8) +
  geom_point(size = 2) +

  # NYC benchmark: separate layer, black dashed, not in the legend
  geom_line(data = nyc_trend, aes(x = year, y = falls_rate),
            inherit.aes = FALSE,
            color = "black", linetype = "dashed", linewidth = 0.9) +
  annotate("text", x = 2022.5, y = nyc_label_y - 30,
         label = "NYC overall", size = 3.3, vjust = 1, fontface = "italic") +


  # scales
  scale_color_manual(values = boro_colors) +
  scale_shape_manual(values = c(16, 17, 15, 18, 8)) +
  scale_x_continuous(breaks = 2019:2023) +
  scale_y_continuous(labels = comma) +

  labs(
    title    = "Fall-related hospitalizations among older adults, 2019–2023",
    subtitle = "Rate per 100,000 residents aged 65+, by borough",
    x = NULL, y = "Falls per 100,000 (65+)",
    color = "Borough", shape = "Borough",
    caption  = "Shaded area: 2020–2021 (COVID-19). Each point is an annual rate.\nSource: NYC Environment & Health Data Portal"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title         = element_text(face = "bold"),
    plot.caption       = element_text(size = 8.5, color = "grey45", hjust = 0),
    panel.grid.minor   = element_blank(),
    legend.position    = "right"
  )
```

![](older_adults_data_wrangling_HL_20261116_files/figure-gfm/falls-trend-1.png)<!-- -->

## NYC Aging All Contracted Providers data: give me senior center data only with a real cd code

### check raw data

``` r
aging_df <- 
  read_csv(here("data_import", 
                "fall_prevention",
                "Department_for_the_Aging_(NYC_Aging)_-_All_Contracted_Providers_20261116.csv")) |> 
  janitor::clean_names()

dim(aging_df)
```

    ## [1] 452  34

``` r
names(aging_df)
```

    ##  [1] "provider_type"    "dfta_id"          "program_name"     "sponsor_name"    
    ##  [5] "program_address"  "program_city"     "program_state"    "postcode"        
    ##  [9] "borough"          "program_phone"    "dfta_funded"      "mon_hour_open"   
    ## [13] "mon_hour_close"   "tue_hour_open"    "tue_hour_close"   "wed_hour_open"   
    ## [17] "wed_hour_close"   "thu_hour_open"    "thu_hour_close"   "fri_hour_open"   
    ## [21] "fri_hour_close"   "sat_hour_open"    "sat_hour_close"   "sun_hour_open"   
    ## [25] "sun_hour_close"   "latitude"         "longitude"        "community_board" 
    ## [29] "council_district" "census_tract"     "bin"              "bbl"             
    ## [33] "nta"              "location_1"

``` r
count(aging_df, provider_type, sort = TRUE)
```

    ## # A tibble: 12 × 2
    ##    provider_type                                          n
    ##    <chr>                                              <int>
    ##  1 OLDER ADULT CENTER CONTRACTS                         316
    ##  2 NATURALLY OCCURRING RETIREMENT COMMUNITY CONTRACTS    37
    ##  3 CASE MANAGEMENT SERVICES CONTRACTS                    21
    ##  4 HOME DELIVERED MEAL SERVICE CONTRACTS                 17
    ##  5 TRANSPORTATION SERVICES CONTRACTS                     16
    ##  6 CAREGIVER SERVICES CONTRACTS                           9
    ##  7 FRIENDLY VISITING CONTRACTS                            9
    ##  8 ELDER ABUSE SERVICES CONTRACTS                         7
    ##  9 GERIATRIC MENTAL HEALTH SERVICES CONTRACTS             7
    ## 10 HOMECARE SERVICES CONTRACTS                            5
    ## 11 NEW YORK CONNECTS CONTRACTS                            5
    ## 12 LEGAL SERVICES CONTRACTS                               3

``` r
glimpse(aging_df)
```

    ## Rows: 452
    ## Columns: 34
    ## $ provider_type    <chr> "NATURALLY OCCURRING RETIREMENT COMMUNITY CONTRACTS", "NATURA…
    ## $ dfta_id          <chr> "M5202", "M6801", "M7101", "M7001", "M6803", "D6201", "K1504"…
    ## $ program_name     <chr> "GODDARD RIVERSIDE WEST SIDE NORC", "JASA CO OP CITY NORC", "…
    ## $ sponsor_name     <chr> "GODDARD-RIVERSIDE COMMUNITY CENTER", "THE JEWISH ASSOCIATION…
    ## $ program_address  <chr> "689 Columbus Avenue", "2049 Bartow Avenue", "75 Columbia Str…
    ## $ program_city     <chr> "NEW YORK", "BRONX", "NEW YORK", "NEW YORK", "BROOKLYN", "NEW…
    ## $ program_state    <chr> "NY", "NY", "NY", "NY", "NY", "NY", "NY", "NY", "NY", "NY", "…
    ## $ postcode         <dbl> 10024, 10475, 10002, 10029, 11224, 10032, 10014, 11372, 10469…
    ## $ borough          <chr> "MANHATTAN", "BRONX", "MANHATTAN", "MANHATTAN", "BROOKLYN", "…
    ## $ program_phone    <chr> "212-665-3853", "718-320-2066", "212-301-8995", "646-545-5211…
    ## $ dfta_funded      <chr> "Y", "Y", "Y", "Y", "Y", "Y", "Y", "Y", "Y", "Y", "Y", "Y", "…
    ## $ mon_hour_open    <time> 09:00:00, 09:00:00, 09:00:00, 09:00:00, 09:00:00, 08:30:00, …
    ## $ mon_hour_close   <chr> "05:00", "05:00", "05:00", "05:00", "05:00", "04:30", "05:00"…
    ## $ tue_hour_open    <time> 09:00:00, 09:00:00, 09:00:00, 09:00:00, 09:00:00, 08:30:00, …
    ## $ tue_hour_close   <chr> "05:00", "05:00", "05:00", "05:00", "05:00", "04:30", "05:00"…
    ## $ wed_hour_open    <time> 09:00:00, 09:00:00, 09:00:00, 09:00:00, 09:00:00, 08:30:00, …
    ## $ wed_hour_close   <chr> "05:00", "05:00", "05:00", "05:00", "05:00", "04:30", "05:00"…
    ## $ thu_hour_open    <time> 09:00:00, 09:00:00, 09:00:00, 09:00:00, 09:00:00, 08:30:00, …
    ## $ thu_hour_close   <chr> "05:00", "05:00", "05:00", "05:00", "05:00", "04:30", "05:00"…
    ## $ fri_hour_open    <time> 09:00:00, 09:00:00, 09:00:00, 09:00:00, 09:00:00, 08:30:00, …
    ## $ fri_hour_close   <chr> "05:00", "05:00", "05:00", "05:00", "05:00", "04:30", "05:00"…
    ## $ sat_hour_open    <time> 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, …
    ## $ sat_hour_close   <time> 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, …
    ## $ sun_hour_open    <time> 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, …
    ## $ sun_hour_close   <time> 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, 00:00:00, …
    ## $ latitude         <dbl> 40.79117, 40.86942, 40.71757, 40.79104, 40.57384, 40.83851, 4…
    ## $ longitude        <dbl> -73.96874, -73.82903, -73.97999, -73.94212, -74.00049, -73.94…
    ## $ community_board  <dbl> 107, 210, 103, 111, 313, 112, 102, 403, 211, 301, 407, 301, 4…
    ## $ council_district <chr> "06", "12", "02", "08", "47", "10", "03", "25", "13", "34", "…
    ## $ census_tract     <dbl> 177, 46201, 2201, 170, 342, 247, 67, 277, 324, 489, 1017, 491…
    ## $ bin              <dbl> 1079516, 2097466, 1082666, 1081082, 3189511, 1063346, 1010159…
    ## $ bbl              <dbl> 1012070001, 2051410100, 1003330001, 1016780001, 3070460022, 1…
    ## $ nta              <chr> "Upper West Side", "Co-op City", "Lower East Side", "East Har…
    ## $ location_1       <chr> "POINT (-73.96874 40.791173)", "POINT (-73.829027 40.86942)",…

### tidy up data

``` r
center_df <- 
  aging_df |> 
  filter(str_detect(provider_type, "OLDER ADULT CENTER | RETIREMENT COMMUNITY")) |> 
  mutate(site_type = 
    if_else(
      str_detect(provider_type, "OLDER ADULT"), "older_adult_center",
      "norc"
    )
  )

count(center_df, site_type)
```

    ## # A tibble: 2 × 2
    ##   site_type              n
    ##   <chr>              <int>
    ## 1 norc                  37
    ## 2 older_adult_center   316

``` r
sum(is.na(center_df$bin)) # only 2 missing, so BIN can be taken as the key
```

    ## [1] 2

### filter out distinct physical sites

``` r
# NYC uses these placeholder BINs when the real building number is unknown
placeholder_bins <- c(1000000, 2000000, 3000000, 4000000, 5000000)

# handle these missing values
center_df <- 
  center_df |>
  mutate(bin_clean = if_else(bin %in% placeholder_bins, NA, bin))

# check sites with no real Bin
center_df |>
  filter(is.na(bin_clean)) |>
  select(site_type, program_name, program_address, borough, bin) 
```

    ## # A tibble: 4 × 5
    ##   site_type          program_name                          program_address borough   bin
    ##   <chr>              <chr>                                 <chr>           <chr>   <dbl>
    ## 1 older_adult_center CCNS Gail P. Duke OAC                 350 Livonia Ave BROOKL…   3e6
    ## 2 older_adult_center SAGE Ctr at Stonewall House (Brookly… 271 Myrtle Ave  BROOKL…  NA  
    ## 3 older_adult_center St. Gabriel's Episcopal Church OAC    331 Hawthorne … BROOKL…   3e6
    ## 4 older_adult_center RAICES Astoria Social Club            temp. site- 30… QUEENS   NA

``` r
# show me the duplicated sites: 6 rows, 3 sites in total
center_df |>
  filter(!is.na(bin_clean)) |>
  group_by(site_type, bin_clean) |>
  filter(n() > 1) |>
  select(site_type, bin_clean, program_name, program_address) |>
  arrange(bin_clean) # sorts by BIN
```

    ## # A tibble: 6 × 4
    ## # Groups:   site_type, bin_clean [3]
    ##   site_type          bin_clean program_name                          program_address    
    ##   <chr>                  <dbl> <chr>                                 <chr>              
    ## 1 older_adult_center   2096674 RAIN Parkchester One Stop             1380 Metropolitan …
    ## 2 older_adult_center   2096674 RAIN Parkchester OAC                  1380 Metropolitan …
    ## 3 older_adult_center   3000937 Times Plaza Center OAC                460 Atlantic Avenue
    ## 4 older_adult_center   3000937 RAICES Social Services                460 Atlantic Avenue
    ## 5 older_adult_center   3144947 Bay Ridge Ctr for Health and Wellness 15 Bay Ridge Ave.  
    ## 6 older_adult_center   3144947 Bay Ridge Ctr for Life Long Learning  15 Bay Ridge Avenue

``` r
# show me only the distinctive sites
center_df <- 
  bind_rows(
    center_df |>
      filter(!is.na(bin_clean)) |>
      distinct(site_type, bin_clean, .keep_all = TRUE),
    center_df |>
      filter(is.na(bin_clean))
)

count(center_df, site_type)
```

    ## # A tibble: 2 × 2
    ##   site_type              n
    ##   <chr>              <int>
    ## 1 norc                  37
    ## 2 older_adult_center   313

### check district codes really match the real districts

``` r
# what codes are there in this data set 
center_df |>
  count(community_board) |>
  print(n = Inf)
```

    ## # A tibble: 61 × 2
    ##    community_board     n
    ##              <dbl> <int>
    ##  1             101     2
    ##  2             102     6
    ##  3             103    20
    ##  4             104     7
    ##  5             105     3
    ##  6             106     2
    ##  7             107     9
    ##  8             108     6
    ##  9             109     4
    ## 10             110    11
    ## 11             111    12
    ## 12             112    10
    ## 13             201     8
    ## 14             202     2
    ## 15             203     4
    ## 16             204     6
    ## 17             205     5
    ## 18             206     3
    ## 19             207     2
    ## 20             208     5
    ## 21             209     9
    ## 22             210     8
    ## 23             211     6
    ## 24             212     5
    ## 25             301    12
    ## 26             302     6
    ## 27             303     8
    ## 28             304     5
    ## 29             305     7
    ## 30             306     5
    ## 31             307     4
    ## 32             308     4
    ## 33             309     3
    ## 34             310     3
    ## 35             311     5
    ## 36             312     7
    ## 37             313     8
    ## 38             314     8
    ## 39             315     8
    ## 40             316    10
    ## 41             317     1
    ## 42             318     6
    ## 43             401     8
    ## 44             402     2
    ## 45             403     8
    ## 46             404     4
    ## 47             405     4
    ## 48             406     5
    ## 49             407     9
    ## 50             408     5
    ## 51             409     2
    ## 52             410     1
    ## 53             411     3
    ## 54             412    12
    ## 55             413     3
    ## 56             414     6
    ## 57             501     5
    ## 58             502     3
    ## 59             503     3
    ## 60             595     1
    ## 61              NA     1

``` r
# which centers would fail to match a real district?  
center_df |>
  filter(is.na(community_board) | !community_board %in% fall_cd$boro_cd) |>
  select(site_type, program_name, program_address, borough, community_board)
```

    ## # A tibble: 2 × 5
    ##   site_type          program_name               program_address  borough community_board
    ##   <chr>              <chr>                      <chr>            <chr>             <dbl>
    ## 1 older_adult_center New Dorp Beach OAC         128 Cedar Grove… STATEN…             595
    ## 2 older_adult_center RAICES Astoria Social Club temp. site- 30-… QUEENS               NA

``` r
# from NYC Boundaries Map, find the real CD code for these two sites
center_df <- 
  center_df |>
  mutate(community_board = case_when(
    program_name == "New Dorp Beach OAC"         ~ 502,  # Staten Island 2
    program_name == "RAICES Astoria Social Club" ~ 401,  # Queens 1
    .default = community_board                           # every other row keeps its original code
  ))
```

### Attach site data to the falls data

``` r
# convert to a reading friendly table
center_counts <- 
  center_df |>
  count(community_board, site_type) |>
  pivot_wider(
    names_from = site_type, 
    values_from = n,
    names_prefix = "n_", values_fill = 0) |>
  rename(boro_cd = community_board)

# left join to the fall_cd data 
cd_df <- 
  fall_cd |>
  left_join(center_counts, by = "boro_cd") |>
  
  # anonymous function to replace any x with NA value to 0
  mutate(across(starts_with("n_"), \(x) replace_na(x, 0))) 
```

## Merged table analysis

### turn counts into rates

``` r
cd_df <- 
  cd_df |>
  mutate(
    oac_per_10k      = n_older_adult_center / pop65 * 1e4,
    oac_norc_per_10k = (n_older_adult_center + n_norc) / pop65 * 1e4,
    cd_label = str_c(cd_name, ", ", borough)
  ) |> 
  relocate(cd_label)
```

### flag YMCA/JCC gyms that might be counted twice in OpenStreetMap data

``` r
center_df <- 
  center_df |>
  mutate(ymca_jcc = str_detect(str_c(program_name, " ", sponsor_name),
                               regex("YMCA|Y\\.M\\.C\\.A|JCC|Jewish Community",
                                     ignore_case = TRUE)))

count(center_df, ymca_jcc)
```

    ## # A tibble: 2 × 2
    ##   ymca_jcc     n
    ##   <lgl>    <int>
    ## 1 FALSE      337
    ## 2 TRUE        13
