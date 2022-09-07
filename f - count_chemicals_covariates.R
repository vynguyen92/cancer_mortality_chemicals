count_chemicals_covariates <- function(dataset_merged
                                       , dataset_covariates
                                       , dataset_dictionary)
{
  library(sjlabelled)
  library(tidyverse)
  
  covariates <- dataset_covariates %>%
    drop_na(variable_codename_use) %>%
    pull(variable_codename_use)
  # print(covariates)
  
  chemicals <- dataset_dictionary %>%
    filter(in_dataset == "chemicals") %>%
    filter(!(variable_codename_use %in% c("SEQN"  
                                          , "SEQN_new"   
                                          , "SDDSRVYR"))) %>%
    pull(variable_codename_use)
  # print(chemicals)
  
  subset_merged <- dataset_merged %>%
    select(all_of(covariates)
           , all_of(chemicals))
  
  count_num_measurements <- function(x)
  {
    
    name_i <- get_label(x)
    
    num_measurements <- sum(!is.na(x))
    
    df_chem_cycles <- data.frame(measurements = x
                                 , SDDSRVYR = subset_merged$SDDSRVYR) %>%
      na.omit(.)
    # View(df_chem_cycles)
    
    cycles_unique <- unique(df_chem_cycles$SDDSRVYR) %>%
      sort(.)
    # print(cycles_unique)
    
    num_cycles <- length(cycles_unique)
    
    cycles_unique_string <- toString(cycles_unique)
    
    return(list("variable_description_use" = name_i
                , "num_measurements" = num_measurements
                , "cycles_unique" = cycles_unique_string
                , "num_cycles" = num_cycles))
  }
  
  list_statistics <- subset_merged %>%
    map(.
        , count_num_measurements) #%>%
    # bind_rows
  
  codenames_df_stats <- names(list_statistics)
  
  df_statistics <- list_statistics %>%
    bind_rows %>%
    mutate(variable_codename_use = codenames_df_stats) %>%
    relocate(variable_codename_use)
  
  View(df_statistics)
}