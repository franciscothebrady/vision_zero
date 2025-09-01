## explore crash data 

# set up 
library(readr)
library(dplyr)
library(ggplot2)
library(here)
library(purrr)
library(janitor)
library(sf)
library(tigris)

# read in csvs
accidents <- list.files(path = 'data', pattern = '*.csv', full.names = T) %>%
  set_names %>%
  map(~read_csv(.)) %>%
  data.table::rbindlist(fill = TRUE)

# filter to chicago 
tabyl(accidents$STATENAME)
tabyl(accidents$COUNTY)
chi_accidents <- accidents %>%
  filter(STATENAME == 'Illinois',
# cook county fips code: 031
COUNTY == 31)

tabyl(chi_accidents$YEAR)
names(chi_accidents)

# cook county
cook_sf <- tigris::counties(state = 'IL', cb = TRUE)  %>%
  filter(NAME == 'Cook')
# take chicago accidents as points on map, keep fatalities and lat/lon
head(chi_accidents %>% dplyr::select(LATITUDE, LATITUDENAME, LONGITUD))
chi_points <- chi_accidents %>%
  dplyr::select(YEAR, FATALS, LATITUDE, LONGITUD) %>%
  st_as_sf(coords = c("LONGITUD", "LATITUDE"), remove = FALSE, crs = st_crs(cook_sf))

bbox <- st_bbox(cook_sf)
# plot
ggplot() + 
  geom_sf(data = cook_sf, fill = 'lightgray') + 
  geom_point(data = chi_points, 
    aes(x = LONGITUD, y = LATITUDE,
      color = as.factor(FATALS))) + 
  coord_sf(xlim = bbox[c(1,3)], ylim = bbox[c(2,4)]) + 
  labs(title = 'Traffic Fatalities', subtitle = 'Cook County:',
color="Fatalities") + 
  ggthemes::theme_map() + 
  facet_wrap(~YEAR)
