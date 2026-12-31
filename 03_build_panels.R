## 03_build_panels.R
## build city-year and county-year panels with death counts
## outcomes: fatal collisions, total deaths, pedestrian deaths, cyclist deaths

# set up ----
library(dplyr)
library(readr)
library(janitor)
library(tidyr)

# paths ----
data_path <- 'data'

# read data ----
fars_accidents <- read_csv(file.path(data_path, 'fars_accidents_geocoded.csv'),
                           show_col_types = FALSE)

person_accident <- read_csv(file.path(data_path, 'person_accident_combined.csv'),
                            show_col_types = FALSE)

dim(fars_accidents)
dim(person_accident)

# merge geocoded place info onto person_accident ----
place_cols <- fars_accidents %>%
  select(STATE, ST_CASE, YEAR, 
         STATE_FIPS, PLACE_FIPS, PLACE_NAME, PLACE_NAMELSAD)

person_accident_geocoded <- person_accident %>%
  left_join(place_cols, by = c('STATE', 'ST_CASE', 'YEAR'))

# check: how many person records got a place assignment?
person_accident_geocoded %>%
  summarise(
    total = n(),
    with_place = sum(!is.na(PLACE_FIPS)),
    pct_with_place = mean(!is.na(PLACE_FIPS)) * 100
  )

# CITY-YEAR PANEL ----

# fatal collisions by city-year (count of accidents with >=1 death)
city_year_collisions <- fars_accidents %>%
  filter(!is.na(STATE_FIPS), !is.na(PLACE_FIPS)) %>%
  group_by(YEAR, STATE_FIPS, PLACE_FIPS, PLACE_NAME) %>%
  summarise(
    fatal_collisions = n(),
    total_deaths = sum(FATALS, na.rm = TRUE),
    .groups = 'drop'
  )

# check
city_year_collisions %>%
  summarise(
    n_city_years = n(),
    n_cities = n_distinct(PLACE_FIPS),
    total_collisions = sum(fatal_collisions),
    total_deaths = sum(total_deaths)
  )

# pedestrian and cyclist deaths by city-year
# filter to fatal injuries (INJ_SEV == 4) and vulnerable road users
city_vru_deaths <- person_accident_geocoded %>%
  filter(INJ_SEV == 4,
    PER_TYP %in% c(5, 6, 7),
    !is.na(STATE_FIPS), !is.na(PLACE_FIPS)) %>%
  mutate(mode = case_when(PER_TYP == 5 ~ 'pedestrian', 
    PER_TYP %in% c(6, 7) ~ 'cyclist')) %>%
  group_by(YEAR, STATE_FIPS, PLACE_FIPS, PLACE_NAME, mode) %>%
  summarise(n = n(),
    .groups = 'drop') %>%
  pivot_wider(names_from = mode, values_from = n, values_fill = 0) %>%
  rename(pedestrian_deaths = pedestrian, cyclist_deaths = cyclist)

# check mode counts
city_vru_deaths %>%
  summarise(
    total_pedestrian = sum(pedestrian_deaths, na.rm = TRUE),
    total_cyclist = sum(cyclist_deaths, na.rm = TRUE)
  )

# merge death counts
city_year_deaths <- city_year_collisions %>%
  left_join(city_vru_deaths, by = c('YEAR', 'STATE_FIPS', 'PLACE_FIPS', 'PLACE_NAME')) %>%
  mutate(
    pedestrian_deaths = coalesce(pedestrian_deaths, 0),
    cyclist_deaths = coalesce(cyclist_deaths, 0)
  )

# build complete city-year panel
cities <- fars_accidents %>%
  filter(!is.na(STATE_FIPS), !is.na(PLACE_FIPS)) %>%
  distinct(STATE_FIPS, PLACE_FIPS, PLACE_NAME)
# expand grid to keep 0-count cities
city_year_panel <- expand_grid(cities,
  YEAR = 2010:2024) %>%
  left_join(city_year_deaths, by = c('YEAR', 'STATE_FIPS', 'PLACE_FIPS', 'PLACE_NAME')) %>%
  mutate(
    fatal_collisions = coalesce(fatal_collisions, 0),
    total_deaths = coalesce(total_deaths, 0),
    pedestrian_deaths = coalesce(pedestrian_deaths, 0),
    cyclist_deaths = coalesce(cyclist_deaths, 0)
  ) %>%
  arrange(STATE_FIPS, PLACE_FIPS, YEAR)

# check
city_year_panel %>%
  summarise(
    n_cities = n_distinct(STATE_FIPS, PLACE_FIPS),
    n_years = n_distinct(YEAR),
    n_obs = n(),
    zero_collision_years = sum(fatal_collisions == 0),
    pct_zero = mean(fatal_collisions == 0) * 100,
    total_collisions = sum(fatal_collisions),
    total_deaths = sum(total_deaths),
    total_pedestrian_deaths = sum(pedestrian_deaths),
    total_cyclist_deaths = sum(cyclist_deaths)
  )

# sanity check: city totals should be <= overall totals
# (some crashes are outside incorporated places)
cat('\n=== City panel sanity checks ===\n')
cat(sprintf('City panel total collisions: %d\n', sum(city_year_panel$fatal_collisions)))
cat(sprintf('Geocoded accidents total: %d\n', 
            sum(!is.na(fars_accidents$PLACE_FIPS))))
cat(sprintf('Difference (should be 0): %d\n', 
            sum(city_year_panel$fatal_collisions) - sum(!is.na(fars_accidents$PLACE_FIPS))))

# COUNTY-YEAR PANEL ----

# fatal collisions by county-year
county_year_collisions <- fars_accidents %>%
  group_by(YEAR, STATE, COUNTY) %>%
  summarise(fatal_collisions = n(),
    total_deaths = sum(FATALS, na.rm = TRUE),
    .groups = 'drop'
  )

# check
county_year_collisions %>%
  summarise(n_county_years = n(),
    n_counties = n_distinct(COUNTY),
    total_collisions = sum(fatal_collisions),
    total_deaths = sum(total_deaths)
  )

# pedestrian and cyclist deaths by county-year
county_vru_deaths <- person_accident %>%
  filter(INJ_SEV == 4,
    PER_TYP %in% c(5, 6, 7)) %>%
  mutate(mode = case_when(PER_TYP == 5 ~ 'pedestrian',
    PER_TYP %in% c(6, 7) ~ 'cyclist')) %>%
  group_by(YEAR, STATE, COUNTY, mode) %>%
  summarise(n = n(),
    .groups = 'drop') %>%
  pivot_wider(names_from = mode,
    values_from = n,
    values_fill = 0) %>%
  rename(pedestrian_deaths = pedestrian,
    cyclist_deaths = cyclist
  )

# merge county death counts
county_year_deaths <- county_year_collisions %>%
  left_join(county_vru_deaths, by = c('YEAR', 'STATE', 'COUNTY')) %>%
  mutate(
    pedestrian_deaths = coalesce(pedestrian_deaths, 0),
    cyclist_deaths = coalesce(cyclist_deaths, 0)
  )

# build complete county-year panel
counties <- fars_accidents %>%
  distinct(STATE, COUNTY)

county_year_panel <- expand_grid(counties,
  YEAR = 2010:2024) %>%
  left_join(county_year_deaths, by = c('YEAR', 'STATE', 'COUNTY')) %>%
  mutate(fatal_collisions = coalesce(fatal_collisions, 0),
    total_deaths = coalesce(total_deaths, 0),
    pedestrian_deaths = coalesce(pedestrian_deaths, 0),
    cyclist_deaths = coalesce(cyclist_deaths, 0)) %>%
  arrange(STATE, COUNTY, YEAR)

# check
county_year_panel %>%
  summarise(
    n_counties = n_distinct(STATE, COUNTY),
    n_years = n_distinct(YEAR),
    n_obs = n(),
    zero_collision_years = sum(fatal_collisions == 0),
    pct_zero = mean(fatal_collisions == 0) * 100,
    total_collisions = sum(fatal_collisions),
    total_deaths = sum(total_deaths),
    total_pedestrian_deaths = sum(pedestrian_deaths),
    total_cyclist_deaths = sum(cyclist_deaths)
  )

# ----
# cross-panel sanity checks
# ----
cat('\n=== Cross-panel sanity checks ===\n')

# county panel total should equal total accidents (all crashes have STATE/COUNTY)
cat(sprintf('County panel total collisions: %d\n', 
            sum(county_year_panel$fatal_collisions)))
cat(sprintf('Total accidents in fars_accidents: %d\n', nrow(fars_accidents)))
cat(sprintf('Difference (should be 0): %d\n', 
            sum(county_year_panel$fatal_collisions) - nrow(fars_accidents)))

# city panel total should be less (crashes outside places)
cat(sprintf('City panel total collisions: %d\n', 
            sum(city_year_panel$fatal_collisions)))

# total deaths should match between panels
cat(sprintf('County panel total deaths: %d\n', 
            sum(county_year_panel$total_deaths)))
cat(sprintf('City panel total deaths: %d\n', 
            sum(city_year_panel$total_deaths)))
cat(sprintf('FARS total deaths: %d\n', 
            sum(fars_accidents$FATALS, na.rm = TRUE)))

# mode-specific deaths: city + county-outside-places should = county total
cat(sprintf('County panel pedestrian deaths: %d\n', 
            sum(county_year_panel$pedestrian_deaths)))
cat(sprintf('City panel pedestrian deaths: %d\n', 
            sum(city_year_panel$pedestrian_deaths)))

# ----
# write panels
# ----
write_csv(city_year_panel, file.path(data_path, 'city_year_panel.csv'))
write_csv(county_year_panel, file.path(data_path, 'county_year_panel.csv'))

cat('\n=== Done ===\n')
cat(sprintf('City panel: %d rows written to city_year_panel.csv\n', nrow(city_year_panel)))
cat(sprintf('County panel: %d rows written to county_year_panel.csv\n', nrow(county_year_panel)))
