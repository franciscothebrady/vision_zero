## explore crash data 

# set up 
library(readr)
library(dplyr)
library(ggplot2)
library(here)
library(purrr)

# read in csvs
accidents <- list.files(path = 'data', pattern = '*.csv') %>%
  set_names %>%
  map(~read_csv(.))