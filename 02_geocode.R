## 02_geocode.R
## geocode FARS accidents using sf::st_join with tigris places 
## then validate with simple spot-check against known cities

# output: fars_accidents_geocoded.csv

# set up ----
library(dplyr)
library(purrr)
library(readr)
library(janitor)
library(sf)
library(tigris)

# paths ----
data_path <- 'data'

# read accidents ----
fars_accidents <- read_csv(file.path(data_path, 'fars_accidents_combined.csv'),
                           show_col_types = FALSE)

dim(fars_accidents)

# keep only valid coordinates ----
accidents_with_coords <- fars_accidents %>%
  filter(!is.na(LATITUDE), !is.na(LONGITUD))

nrow(accidents_with_coords)
# check 
nrow(fars_accidents) - nrow(accidents_with_coords)

# convert to sf ----
# note: using 4326 because it is the most common crs
accidents_sf <- accidents_with_coords %>%
  st_as_sf(coords = c('LONGITUD', 'LATITUDE'), crs = 4326, remove = FALSE)

# tigris ----
states_needed <- fars_accidents %>%
  distinct(STATE) %>%
  pull(STATE) %>%
  as.character()

# download places for each state and combine
us_places_list <- map(states_needed, function(st) {
  tigris::places(state = st, cb = FALSE, year = 2020) 
})

us_places <- do.call(rbind, us_places_list)
# convert to same crs as fars
us_places <- us_places %>% st_transform(st_crs(accidents_sf))

# check
nrow(us_places)
names(us_places)

# intersect ----
# merge city names to accident lat/lon
matches <- st_intersects(accidents_sf, us_places, sparse = TRUE)

# convert to data frame of (accident_idx, place_idx) pairs
match_df <- tibble::tibble(
  accident_idx = rep(seq_along(matches), lengths(matches)),
  place_idx = unlist(matches)
)

# take first match per accident
first_match <- match_df %>%
  dplyr::group_by(accident_idx) %>%
  dplyr::slice(1) %>%
  dplyr::ungroup()

# # check how many accidents matched at least one place
# n_matched <- length(unique(first_match$accident_idx))
# cat(sprintf('Matched %d of %d accidents to places (%.1f%%)\n', 
#             n_matched, nrow(accidents_sf), 
#             n_matched / nrow(accidents_sf) * 100))

# add row index to accidents, then join to get place attributes
accidents_geocoded_df <- accidents_with_coords %>%
  dplyr::mutate(accident_idx = dplyr::row_number()) %>%
  dplyr::left_join(first_match, by = 'accident_idx') %>%
  dplyr::left_join(
    us_places %>% 
      sf::st_drop_geometry() %>%
      dplyr::mutate(place_idx = dplyr::row_number()) %>%
      dplyr::select(place_idx, STATEFP, PLACEFP, NAME, NAMELSAD),
    by = 'place_idx'
  ) %>%
  dplyr::select(-accident_idx, -place_idx) %>%
  dplyr::rename(
    PLACE_FIPS = PLACEFP,
    PLACE_NAME = NAME,
    PLACE_NAMELSAD = NAMELSAD
  ) %>%
  dplyr::mutate(
    STATE_FIPS = as.integer(STATEFP),
    PLACE_FIPS = as.integer(PLACE_FIPS)
  ) %>%
  dplyr::select(-STATEFP)

# rejoin to full accident file ----
fars_accidents_geocoded <- fars_accidents %>%
  left_join(accidents_geocoded_df %>% 
    select(STATE, ST_CASE, YEAR, 
      STATE_FIPS, PLACE_FIPS, PLACE_NAME, PLACE_NAMELSAD),
    by = c('STATE', 'ST_CASE', 'YEAR')
  )

# row check - should not have more records than original data
nrow(fars_accidents_geocoded) == nrow(fars_accidents)

# check
fars_accidents_geocoded %>%
  summarise(
    total = n(),
    geocoded_to_place = sum(!is.na(PLACE_FIPS)),
    pct_geocoded = mean(!is.na(PLACE_FIPS)) * 100
  )

# validation: spot-check a few known cities ----
# pick a few cities with known coordinates and check that nearby crashes
# get assigned to the correct state/place

validation_cities <- tibble::tribble(
  ~city_name, ~expected_state, ~expected_place, ~lat, ~lon,
  "New York City",  "New York",      "New York",          40.7128, -74.0060,
  "Los Angeles",    "California",    "Los Angeles",       34.0522, -118.2437,
  "Chicago",        "Illinois",      "Chicago",           41.8781, -87.6298,
  "Houston",        "Texas",         "Houston",           29.7604, -95.3698,
  "Phoenix",        "Arizona",       "Phoenix",           33.4484, -112.0740
)

for(i in 1:nrow(validation_cities)){
  city <- validation_cities$city_name[i]
  expected_state <- validation_cities$expected_state[i]
  expected_place <- validation_cities$expected_place[i]
  lat <- validation_cities$lat[i]
  lon <- validation_cities$lon[i]
  
  # find crashes within ~10km of the city center
  # (roughly 0.1 degrees lat/lon)
  nearby <- fars_accidents_geocoded %>%
    filter(
      !is.na(LATITUDE), !is.na(LONGITUD),
      !is.na(PLACE_FIPS),
      abs(LATITUDE - lat) < 0.1,
      abs(LONGITUD - lon) < 0.1
    )
  
  if(nrow(nearby) > 0){
    # check what states/places these crashes got assigned to
    place_check <- nearby %>%
      count(PLACE_NAME, PLACE_NAMELSAD) %>%
      arrange(desc(n)) %>%
      slice(1:5)
    
    cat(sprintf('\n%s (expected: %s, %s):\n', city, expected_state, expected_place))
    cat(sprintf('  Found %d nearby crashes with place assignment\n', nrow(nearby)))
    cat('  Top 5 place assignments:\n')
    print(place_check, n = 5)
  } else {
    cat(sprintf('\n%s: No nearby crashes with place assignment found\n', city))
  }
}

# validation: compare FARS RUR_URB against spatial join result ----
# FARS RUR_URB coding:
#   1 = Rural
#   2 = Urban
#   6 = Trafficway Not in State Inventory
#   8 = Not Reported
#   9 = Unknown
#   NA = not coded (pre-2015 years)
validation_rururb <- fars_accidents_geocoded %>%
  filter(!is.na(RUR_URB)) %>%  # drop pre-2015 unpopulated records
  mutate(
    fars_classification = case_when(
      RUR_URB == 1 ~ 'rural',
      RUR_URB == 2 ~ 'urban',
      RUR_URB %in% c(6, 8, 9) ~ 'edge_case',
      TRUE ~ 'other'
    ),
    spatial_classification = case_when(
      !is.na(PLACE_FIPS) ~ 'in_place',
      TRUE ~ 'outside_place'
    )
  )

# how many records in each category?
validation_rururb %>%
  count(fars_classification) %>%
  arrange(desc(n)) %>%
  print(n = Inf)

# cross-tabulation for the clean categories only
validation_rururb %>%
  filter(fars_classification %in% c('rural', 'urban')) %>%
  count(fars_classification, spatial_classification) %>%
  tidyr::pivot_wider(
    names_from = spatial_classification,
    values_from = n,
    values_fill = 0
  ) %>%
  mutate(
    total = in_place + outside_place,
    pct_in_place = round(100 * in_place / total, 1)
  ) %>%
  print(n = Inf)

# agreement rate (among clean rural/urban cases)
validation_clean <- validation_rururb %>%
  filter(fars_classification %in% c('rural', 'urban'))

validation_clean %>%
  mutate(
    agree = (fars_classification == 'urban' & spatial_classification == 'in_place') |
            (fars_classification == 'rural' & spatial_classification == 'outside_place')
  ) %>%
  summarise(
    total = n(),
    n_agree = sum(agree),
    pct_agree = round(100 * mean(agree), 1)
  )

# output ----
write_csv(fars_accidents_geocoded, file.path(data_path, 'fars_accidents_geocoded.csv'))
