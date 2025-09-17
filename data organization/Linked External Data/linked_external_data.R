# library(dplyr)
# library(readr)
# source("configurations/path_config.R")


get_linked_external <- function(files_list) {
  
  datasets_list = list()
  
  
  
  ############################################################
  ############################################################
  
  # check that all files were loaded
  if(length(files_list) != length(datasets_list)){
    missing_files = setdiff(files_list, names(datasets_list) )
    print(paste0("The following files weren't loaded: ", paste(missing_files, collapse = " ; ")))
  }
  
  # combine data
  combined_dataframe <- Reduce(\(x, y) merge(x, y, all = T), datasets_list)
  
  return(combined_dataframe)
}




