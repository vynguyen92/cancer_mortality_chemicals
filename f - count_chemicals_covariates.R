count_chemicals_covariates <- function(dataset_merged
                                       , df_chemicals_original
                                       , outcome_variables
                                       , vector_covariates
                                       , dataset_dictionary)
{
  library(sjlabelled)
  library(tidyverse)
  
  chemicals <- colnames(df_chemicals_original) %>%
    intersect(.
              , colnames(dataset_merged)) %>%
    .[!(. %in% c("SEQN", "SEQN_new", "SDDSRVYR"))]
  # print(chemicals)
  # View(chemicals)
  
  subset_merged <- dataset_merged %>%
    select(all_of(vector_covariates)
           , all_of(outcome_variables)
           , all_of(chemicals))

  count_num_measurements <- function(x
                                     , dataset_merged)
  {
    codename_i <- x
    print(codename_i)

    subset_chem_covariates <- dataset_merged %>%
      select(all_of(codename_i)
             , all_of(outcome_variables)
             , all_of(vector_covariates)) %>%
      na.omit(.)
    
    name_i <- get_label(dataset_merged[,codename_i])
    # print(name_i)
    
    num_measurements <- nrow(subset_chem_covariates)

    cycles_unique <- unique(subset_chem_covariates$SDDSRVYR) %>%
      sort(.) 
    # print(cycles_unique)

    num_cycles <- length(cycles_unique)
    # print(num_cycles)

    cycles_unique_string <- toString(cycles_unique)

    df_stats <- data.frame("variable_codename_use" = codename_i
                           , "variable_description_use" = name_i
                           , "num_measurements" = num_measurements
                           , "cycles_unique" = cycles_unique_string
                           , "num_cycles" = num_cycles)
    
    return(df_stats)
  }

  df_statistics <- chemicals %>%
    map(.
        , count_num_measurements
        , dataset_merged) %>%
    bind_rows
  # View(df_statistics)

  return(df_statistics)
}