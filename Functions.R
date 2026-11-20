library(stringr)
library(dplyr)
library(sf)
library(knitr)


get_all_data = function(){
  
  mapsfiles = list.files(path = "additional_data/maps", pattern = "\\.gpkg$", full.names = TRUE)
  
  maps_dfs = lapply(mapsfiles, st_read)
  
  names(maps_dfs) = tools::file_path_sans_ext(basename(mapsfiles))
  
  datafiles = list.files(path =  "buildings_register", pattern = "\\.csv$", full.names = TRUE)
  
  dfs = lapply(datafiles, read.csv)
  
  names(dfs) = tools::file_path_sans_ext(basename(datafiles))
  
  return(list(data = dfs, maps_data = maps_dfs))
  
}


seperate_adresses = function(adress){
  
  # control for unneccesary whitespaces inbetween words or at the end or beginning
  adress = str_squish(adress)
  
  # make adresses consistently lower case
  adress = str_to_lower(adress)
  
  # replace the inconsistent / or - to seperate the adresses, only look behind numbers and after letters so 
  # adresses with intentional - do not have their - removed
  
  adress = str_replace(adress, "(?<=[0-9])[-/](?=[a-z])", " ")
  
  # categorize the parts (street, house number and addition) with regex
  
  m = str_match(adress, "^(.*)\\s+([0-9]+)\\s*([a-z]*)$")
  
  sep_adresses = data.frame(
    straat = m[,2],
    huisnummer = m[,3],
    huisnummertoevoeging = m[,4]
  )
  return(sep_adresses)
}
