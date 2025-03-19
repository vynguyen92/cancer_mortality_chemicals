merge_dataset_together <- function(list_dataset
                                   , dataframe_covariates)
{
  library("tidyverse")
  library("readxl")
  
  name_dataset <- names(list_dataset)
  
  num_datasets <- length(list_dataset)
  
  list_dataframes <- list()
  
  for(i in seq(num_datasets))
  {
    name_i <- name_dataset[i]
    print(name_i)
    
    dataset_i <- list_dataset[[name_i]]
    
    if(name_i == "mortality")
    {
      relevant_codenames <- c("SEQN"
                              , "SEQN_new"
                              , "ELIGSTAT"
                              , "MORTSTAT"
                              , "PERMTH_INT"
                              , "UCOD_LEADING")
      
      dataset_i_updated <- dataset_i %>%
        select(all_of(relevant_codenames)) %>%
        filter(ELIGSTAT == 1) %>%
        mutate(VNCANCERMOR = case_when(MORTSTAT == 1 & UCOD_LEADING == 2 ~ 1
                                       , MORTSTAT == 0 & is.na(UCOD_LEADING) == TRUE ~ 0)) %>%
        drop_na(VNCANCERMOR)
      # View(dataset_i %>%
      #        select(MORTSTAT
      #               , UCOD_LEADING
      #               , VNCANCERMOR) %>%
      #        unique(.))
      
    } else if(name_i == "chemicals") {
      
      dataset_i_updated <- dataset_i
      
    } else {
      
      relevant_codenames <- dataframe_covariates %>%
        filter(in_dataset == name_i) %>%
        pull(variable_codename_use) %>%
        append(c("SEQN"
                 , "SEQN_new")
               , .)
      # print(relevant_codenames)

      if(name_i == "dietary")
      {
        dataset_i <- dataset_i %>%
          filter(survey_day == 0)
      }
      
      dataset_i_updated <- dataset_i %>%
        select(all_of(relevant_codenames))
      # print(colnames(dataset_i_updated))
      
    }
    
    list_dataframes[[name_i]] <- dataset_i_updated
  }
  print(names(list_dataframes))
  # joining_by_common_columns <- function(x, y)
  # {
  #   common_columns <- intersect(colnames(x)
  #                               , colnames(y))
  # 
  #   dataset_merged <- left_join(x
  #                               , y
  #                               , by = common_columns)
  # 
  #   return(dataset_merged)
  # }

  dataset_merged_final <- list_dataframes %>%
    reduce(full_join)

  return(dataset_merged_final)
}
