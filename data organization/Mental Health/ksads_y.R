# library(dplyr)
# library(readr)
# library(readxl)
# library(stringi)
# library(purrr)
# source("configurations/path_config.R")
# source("data organization/data_utility_fun.R")

get_ksads_y <- function(ksad_tables){


  datasets_list = list()
  
  #####################################################################
  # Suicide [Youth]
  #####################################################################
  if("suicide" %in% ksad_tables){
    sui_y<- read_parquet(file.path(abcd_main_data_path, "mh_y_ksads__suic.parquet"))
    
    # "For symptom items, we coded them separately if they were deliberately not asked (888)
    # because the individual did not answer screening items affirmatively
    # (i.e., due to branching logic)"
    
    #TODO: export to a function so all ksads can reuse it
    symptoms_cols <- grep("_sx$", names(sui_y), value = TRUE)
    
    # Replace 888 with 0 in those columns
    sui_y[symptoms_cols] <- lapply(sui_y[symptoms_cols], \(x) replace(x, x == 888, 0))
    
    # for diagnosis: 888 -> NA
    sui_y[sui_y==888] = NA
    
    sui_y <- droplevels(sui_y)
    
    # Create ever (past or present) variable
    ## SA
    sui_y$SA_current_y <- apply(sui_y[,grepl("__atmpt.*pres_dx$", colnames(sui_y))], 1, \(x) {any(x == 1)*1}) 
    sui_y$SA_past_y <- apply(sui_y[,grepl("__atmpt.*past_dx$", colnames(sui_y))], 1, \(x) {any(x == 1)*1}) 
    sui_y$SA_y <-(sui_y$SA_current_y == 1 | sui_y$SA_past_y == 1)*1 
    
    ## SI: current or past = 1 & SA_y != 1 --> 1
    sui_y$SI_current_y <- apply(sui_y[,grepl("__(pass|actv|imnt).*pres_dx$", colnames(sui_y))], 1, \(x) {any(x == 1)*1}) 
    sui_y$SI_past_y <- apply(sui_y[,grepl("__(pass|actv|imnt).*past_dx$", colnames(sui_y))], 1, \(x) {any(x == 1)*1}) 
    sui_y$SI_y <- (sui_y$SI_current_y == 1 | sui_y$SI_past_y == 1)*1
    ## Those with SA_y == 1 will get SI_y == 0/NA depends on the project
    sui_y$SI_no_SA_y <- ifelse((sui_y$SI_y == 1 & !is.na(sui_y$SA_y) & sui_y$SA_y == 1 ), 0 ,sui_y$SI_y) 
    
    ## nssi
    # suicide$nssi_current_y <- suicide$ksads_23_945_905_t
    # suicide$nssi_past_y <- suicide$ksads_23_956_916_t
    # suicide$nssi_y <- (suicide$nssi_current_y == 1 | suicide$nssi_past_y == 1)*1

    ## no suicide - no range, all 0
    # suicide$nosui_current_y <- suicide$ksads_23_955_915_t
    # suicide$nosui_past_y <- suicide$ksads_23_966_926_t
    # suicide$nosui_y <- (suicide$nosui_current_y == 1 | suicide$nosui_past_y == 1)*1
    
    sui_y <- sui_y[,grepl("^(parti|session|SA|SI)", colnames(sui_y))]
    
    # convert all columns to factor
    cols_to_factor <- grep("^(SA|SI)", names(sui_y), value = TRUE)
    sui_y[cols_to_factor] <- lapply(sui_y[cols_to_factor], factor)
    
    datasets_list[["suicide"]] = sui_y
  }
   
  
  ############################################################
  ############################################################

  # check that all files were loaded
  if(length(ksad_tables) != length(datasets_list)){
    missing_files = setdiff(ksad_tables, names(datasets_list) )
    print(paste0("The following KSADS Modules weren't loaded: ", paste(missing_files, collapse = " ; ")))
  }

  # combine data
  combined_dataframe <- Reduce(\(x, y) merge(x, y, all = T), datasets_list)

  return(combined_dataframe)
}


