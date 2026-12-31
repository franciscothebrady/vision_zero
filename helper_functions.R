## helper functions for FARS data processing

# ----
# download FARS data
# ----
# downloads requested files from FARS national CSV zip
# uses junkpaths = TRUE to flatten internal zip directory structure
# so files extract directly to the data folder regardless of internal paths
get_fars <- function(year = 2019, files = c('accident', 'person'), path = 'data'){
  base_url <- 'https://static.nhtsa.gov/nhtsa/downloads/FARS/'
  req <- glue::glue('{base_url}{year}/National/FARS{year}NationalCSV.zip')
  print(req)
  zip_file <- file.path(path, basename(req))
  download.file(url = req, destfile = zip_file, quiet = TRUE, mode = "wget")
  file_list <- tibble::tibble(unzip(zip_file, list = TRUE))
  
  for(file in files){
    target_file <- file_list %>%
      dplyr::filter(grepl(file, Name, ignore.case = TRUE)) %>%
      dplyr::pull(Name)
    
    if(length(target_file) == 0){
      warning(glue::glue('File matching "{file}" not found in {year}'))
      next
    }
    
    unzip(zip_file, files = target_file, exdir = path, junkpaths = TRUE)
    
    new_fname <- glue::glue('{year}_{tolower(basename(target_file))}')
    file.rename(
      from = file.path(path, basename(target_file)), 
      to = file.path(path, new_fname)
    )
  }
  
  file.remove(zip_file)
  return(list.files(path))
}
