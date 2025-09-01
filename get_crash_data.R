## download crash data from NHTSA website 

# set up 
library(dplyr)
library(purrr)

# download data from ftp
# example url: https://static.nhtsa.gov/nhtsa/downloads/FARS/2016/National/FARS2016NationalCSV.zip
year = 2020
get_fars <- function(year = 2019, file = 'accident', path = 'data'){
  # build url
  base_url <- 'https://static.nhtsa.gov/nhtsa/downloads/FARS/'
  req <- glue::glue('{base_url}{year}/National/FARS{year}NationalCSV.zip')
  print(req)
  # download  
  zip_file <- file.path(path, basename(req))
  download.file(url = req, destfile = zip_file, quiet = TRUE, mode = "wget")
  # file list
  file_list <- tibble(unzip(zip_file, list = T))
  # if grep for file name
    target_file <- file_list %>%
      filter(grepl(file, Name, ignore.case = T)) %>%
      pull(Name)
  # unzip target file and rename 
  unzip(zip_file, files = target_file)
  # rename
  new_fname <- glue::glue('{year}_{tolower(basename(target_file))}')
  file.rename(from = target_file, to = file.path(path, new_fname))
  # remove zip file 
  file.remove(zip_file)
  # return ls of data folder
  return(list.files(path))
}

# create data folder
if(!dir.exists('data')){
  dir.create('data')
}
# download files
2015:2023 %>%
  map(
  ~get_fars(year = .)
  )