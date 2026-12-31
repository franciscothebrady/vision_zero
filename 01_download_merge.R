## 01_download_merge.R
## download FARS data
## merge accident + person files

# input: fars data files from NHTSA
# output: fars_accidents_combined.csv, fars_person_combined.csv, person_accident_combined.csv

# set up ----
library(dplyr)
library(purrr)
library(readr)
library(janitor)
library(data.table)

source('helper_functions.R')

# paths ----
data_path <- 'data'
if(!dir.exists(data_path)){
  dir.create(data_path)
}

# download files ----
# pulls both accident-level and person-level files for 2010-2024
# skip if files already exist
existing <- list.files(data_path, pattern = 'accident.csv')
if(!any(grepl("2024_accident.csv", existing))){
  2010:2024 %>%
    map(~get_fars(year = ., files = c('accident', 'person'), path = data_path))
}
list.files(data_path)

# read accident data ----
accident_files <- list.files(path = data_path, pattern = '*accident.csv', full.names = TRUE)

fars_accidents <- accident_files %>%
  set_names() %>%
  map(~read_csv(., guess_max = 100000, show_col_types = FALSE)) %>%
  rbindlist(fill = TRUE, idcol = 'path')

dim(fars_accidents)
tabyl(fars_accidents$YEAR)

# clean coordinates ----
# FARS uses coded missing values for lat/lon that look like valid numbers
# set these to NA so they don't pollute spatial joins or maps
# latitude codes: 77.7777, 88.8888, 99.9999
# longitude codes: 777.7777, 888.8888, 999.9999
fars_accidents <- fars_accidents %>%
  mutate(LATITUDE = case_when(LATITUDE %in% c(77.7777, 88.8888, 99.9999) ~ NA_real_,
    TRUE ~ LATITUDE),
    LONGITUD = case_when(LONGITUD %in% c(777.7777, 888.8888, 999.9999) ~ NA_real_,
      TRUE ~ LONGITUD)
  )

# check how many coordinates were set to NA
fars_accidents %>%
  summarise(
    lat_na = sum(is.na(LATITUDE)),
    lon_na = sum(is.na(LONGITUD))
  )

# read person data ----
person_files <- list.files(path = data_path, pattern = '*person.csv', full.names = TRUE)
person_years <- basename(person_files) %>% substr(1, 4) %>% as.integer()

fars_person <- person_files %>%
  set_names(person_years) %>%
  map(~read_csv(., guess_max = 100000, show_col_types = FALSE)) %>%
  rbindlist(fill = TRUE, idcol = "YEAR") %>%
  mutate(YEAR = as.integer(YEAR))

dim(fars_person)
tabyl(fars_person$YEAR)

# checks before merge ----
# accident file unique on keys?
acc_keys <- fars_accidents %>%
  count(STATE, ST_CASE, YEAR)
max(acc_keys$n)  # should be 1
sum(acc_keys$n > 1)  # should be 0

# person records per crash
fars_person %>%
  count(STATE, ST_CASE, YEAR) %>%
  pull(n) %>%
  summary()

# merge ----
# the person file contains duplicate accident-level columns 
# drop the overlapping columns from the person file before merging,
# keeping only the person-specific columns plus the join keys.

# identify person-specific columns (everything not in accident file, plus join keys)
join_keys <- c('STATE', 'ST_CASE', 'YEAR')
person_only_cols <- setdiff(names(fars_person), names(fars_accidents))
person_cols_to_keep <- union(join_keys, person_only_cols)

fars_person_clean <- fars_person %>%
  select(all_of(person_cols_to_keep))

# check
names(fars_person_clean)

# now merge
person_accident <- fars_person_clean %>%
  left_join(fars_accidents, by = c('STATE', 'ST_CASE', 'YEAR'))

# row check
nrow(person_accident) == nrow(fars_person)

# sample
person_accident %>%
  select(YEAR, STATE, ST_CASE, VEH_NO, PER_NO, PER_TYP, COUNTY, CITY, FATALS) %>%
  head(20)

# ----
# write to disk
# ----
write_csv(fars_accidents, file.path(data_path, 'fars_accidents_combined.csv'))
write_csv(fars_person, file.path(data_path, 'fars_person_combined.csv'))
write_csv(person_accident, file.path(data_path, 'person_accident_combined.csv'))
