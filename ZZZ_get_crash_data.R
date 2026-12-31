## download and explore FARS crash data

# set up ----
library(dplyr)
library(purrr)
library(readr)
library(janitor)
library(data.table)
library(tigris)

# paths ----
data_path <- 'data'

if(!dir.exists(data_path)){
  dir.create(data_path)
}

# download function ----
# downloads requested files from FARS national CSV zip
get_fars = function(year = 2019, files = c('accident', 'person'), path = 'data'){
  base_url = 'https://static.nhtsa.gov/nhtsa/downloads/FARS/'
  req = glue::glue('{base_url}{year}/National/FARS{year}NationalCSV.zip')
  print(req)
  zip_file = file.path(path, basename(req))
  download.file(url = req, destfile = zip_file, quiet = TRUE, mode = "wget")
  file_list = tibble(unzip(zip_file, list = T))
  
  for(file in files){
    target_file = file_list %>%
      filter(grepl(file, Name, ignore.case = T)) %>%
      pull(Name)
    
    if(length(target_file) == 0){
      warning(glue::glue('File matching "{file}" not found in {year}'))
      next
    }
    
    unzip(zip_file, files = target_file, exdir = path, junkpaths = TRUE)
    
    new_fname = glue::glue('{year}_{tolower(basename(target_file))}')
    file.rename(
      from = file.path(path, basename(target_file)), 
      to = file.path(path, new_fname)
    )
  }
  
  file.remove(zip_file)
  return(list.files(path))
}

# download files ----
# this pulls both the accident-level and person-level files
2010:2024 %>%
  map(~get_fars(year = ., files = c('accident', 'person'), path = data_path))

# check downloaded files
list.files(data_path)


# read accident data ----
accident_files <- list.files(path = data_path, pattern = '*accident.csv', full.names = T)

fars_accidents <- accident_files %>%
  set_names() %>%
  map(~read_csv(., guess_max = 100000, show_col_types = FALSE)) %>%
  rbindlist(fill = TRUE, idcol = 'path')

# check
dim(fars_accidents)
tabyl(fars_accidents$YEAR)
head(fars_accidents)

# check missing numeric columns
fars_accidents %>%
  summarise(across(where(is.numeric), ~sum(is.na(.))))



# read person data ----
person_files <- list.files(path = data_path, pattern = '*person.csv', full.names = T)
# add YEAR from file names 
person_years <- basename(person_files) %>% substr(1, 4) %>% as.integer()

fars_person <- person_files %>%
  set_names(person_years) %>%
  map(~read_csv(., guess_max = 100000, show_col_types = FALSE)) %>%
  rbindlist(fill = TRUE, idcol = "YEAR") %>%
  mutate(YEAR = as.integer(YEAR))

# check
dim(fars_person)
names(fars_person)
head(fars_person)
tabyl(fars_person$YEAR)

# check missingness
fars_person %>%
  summarise(across(where(is.numeric), ~sum(is.na(.))))

# ----
# explore person file variables
# ----
# check the key fields that identify a person within a crash
head(fars_person %>% select(STATE, ST_CASE, VEH_NO, PER_NO, YEAR))

# how many persons per crash?
fars_person %>%
  count(STATE, ST_CASE, YEAR) %>%
  pull(n) %>%
  summary()

# person type distribution
# 1 = Driver of a Motor Vehicle In-Transport
# 2 = Passenger of a Motor Vehicle In-Transport
# 3 = Occupant of a Motor Vehicle Not In-Transport
# 4 = Occupant of a Non-Motor Vehicle Transport Device
# 5 = Pedestrian
# 6 = Bicyclist
# 7 = Other Cyclist / Other Pedalcyclist
# 8 = Person on Personal Conveyances
# 9 = Unknown Occupant Type in a Motor Vehicle In-Transport
# 10 = Person In/On a Building
# 11-13 = Motorized/non-motorized personal conveyance variants
# 19 = Unknown Type of Non-Motorist
tabyl(fars_person$PER_TYP)

# check the actual labels
fars_person %>%
  group_by(PER_TYP, PER_TYPNAME) %>%
  summarise(n = n(), .groups = "drop") %>%
  print(n = Inf)

# how many records have PER_TYP outside 1:5 or NA?
fars_person %>%
  filter(!PER_TYP %in% 1:5 | is.na(PER_TYP)) %>%
  nrow()


# checks
# keys in each file
all(c('STATE', 'ST_CASE', 'YEAR') %in% names(fars_accidents))
all(c('STATE', 'ST_CASE', 'YEAR') %in% names(fars_person))

# is the accident file unique on these keys? (should be 1 row per crash)
acc_keys <- fars_accidents %>%
  count(STATE, ST_CASE, YEAR)
max(acc_keys$n)
sum(acc_keys$n > 1)

# crashes per year (accident-level)
fars_accidents %>%
  count(YEAR) 

# person-level records per crash
fars_person %>%
  count(STATE, ST_CASE, YEAR) %>%
  pull(n) %>%
  summary()

# merge ----
person_accident <- fars_person %>%
  left_join(fars_accidents, by = c('STATE', 'ST_CASE', 'YEAR'))

# did rows multiply? (should not, since accident is unique on keys)
nrow(person_accident)
nrow(fars_person)
nrow(person_accident) == nrow(fars_person)

# sample of merged data
person_accident %>%
  select(YEAR, STATE, ST_CASE, VEH_NO, PER_NO, PER_TYP, PER_TYPNAME, CITY, FATALS) %>%
  head(20)

# get city name crosswalk and merge onto accidents ----
us_places <- tigris::places(cb = TRUE, year = 2020)
names(us_places)
head(us_places)

place_crosswalk <- us_places %>%
  sf::st_drop_geometry() %>%
  select(STATEFP, STUSPS, PLACEFP,  STATE_NAME, NAME, NAMELSAD) %>%
  mutate(STATE_FIPS = as.integer(STATEFP),
    PLACE_FIPS = as.integer(PLACEFP),
    ) 

nrow(place_crosswalk)
head(place_crosswalk, 20)

write_csv(place_crosswalk, file.path(data_path, 'city_fips_crosswalk.csv'))

# merge names onto accidents
fars_with_names <- fars_accidents %>%
  left_join(place_crosswalk, by = c('STATE'="STATE_FIPS", 'CITY'='PLACE_FIPS'))

# check
fars_with_names %>%
  filter(!is.na(CITYNAME)) %>%
  select(YEAR, STATE, CITY, CITYNAME, STATENAME, FATALS) %>%
  head(20)

# merge rate
fars_with_names %>%
  filter(!CITY %in% c(0, 9999, 99999, NA)) %>%
  count(has_name = !is.na(CITYNAME)) %>%
  mutate(pct = n / sum(n))

# investigate coverage (now with city names) ----
key_cols = c('YEAR', 'STATE', 'COUNTY', 'CITY', 'CITYNAME', 'LATITUDE', 'LONGITUD', 'FATALS', 'STATENAME')
all(key_cols %in% names(fars_with_names))

fars_with_names %>%
  select(all_of(key_cols)) %>%
  head(20)

# city code distribution (raw codes, for reference)
tabyl(fars_with_names$CITY) %>%
  slice_max(n, n = 20)

# valid vs invalid city codes
fars_with_names %>%
  mutate(
    city_valid = !CITY %in% c(0, 9999, 99999, NA),
    city_valid = tidyr::replace_na(city_valid, FALSE)
  ) %>%
  count(city_valid) %>%
  mutate(pct = n / sum(n))

# state coverage
fars_with_names %>%
  count(STATE, STATENAME) %>%
  arrange(desc(n)) %>%
  print(n = 60)

fars_with_names %>%
  distinct(STATE) %>%
  nrow()

# city coverage (with names)
n_cities = fars_with_names %>%
  filter(!CITY %in% c(0, 9999, 99999, NA), !is.na(CITYNAME)) %>%
  distinct(STATE, CITY) %>%
  nrow()
n_cities

city_counts = fars_with_names %>%
  filter(!CITY %in% c(0, 9999, 99999, NA), !is.na(CITYNAME)) %>%
  count(STATE, CITY, CITYNAME) %>%
  arrange(desc(n))

summary(city_counts$n)

# cities with very few crashes
city_counts %>%
  filter(n < 5) %>%
  nrow()

# cities with at least 10 crashes total
city_counts %>%
  filter(n >= 10) %>%
  nrow()

# top 30 cities by total crashes
city_counts %>%
  slice_max(n, n = 30)

# city x year panel coverage
city_year = fars_with_names %>%
  filter(!CITY %in% c(0, 9999, 99999, NA), !is.na(CITYNAME)) %>%
  count(STATE, CITY, CITYNAME, YEAR)

nrow(city_year)

# distribution of years per city
city_year %>%
  count(CITY, CITYNAME, name = 'n_years') %>%
  arrange(desc(n_years)) %>%
  print(n = 30)

city_year %>%
  count(CITY, name = 'n_years') %>%
  summarise(
    mean_years = mean(n_years),
    median_years = median(n_years),
    min_years = min(n_years),
    max_years = max(n_years)
  )

# missingness in key variables
fars_with_names %>%
  select(YEAR, STATE, COUNTY, CITY, CITYNAME, LATITUDE, LONGITUD, FATALS) %>%
  summarise(across(everything(), ~sum(is.na(.))))

# ----
# output
# ----
write_csv(fars_accidents, file.path(data_path, 'fars_accidents_combined.csv'))
write_csv(fars_person, file.path(data_path, 'fars_person_combined.csv'))
write_csv(fars_with_names, file.path(data_path, 'fars_accidents_with_names.csv'))