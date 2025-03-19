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
                              , "SDDSRVYR"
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
      
      # View(dataset_i_updated %>%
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
                 , "SEQN_new"
                 , "SDDSRVYR")
               , .)
      # print(relevant_codenames)

      if(name_i == "dietary")
      {
        dataset_i <- dataset_i %>%
          filter(survey_day == 1)
      } else if(name_i == "demographics") {
        relevant_codenames <- relevant_codenames %>%
          append(.
                 , "RIAGENDR")
      }
      
      dataset_i_updated <- dataset_i %>%
        select(all_of(relevant_codenames))
      # print(dataset_i_updated$HEI2015_ALL %>% unique(.))
      # print(colnames(dataset_i_updated))
      
    }
    
    list_dataframes[[name_i]] <- dataset_i_updated
  }

  dataset_merged_final <- list_dataframes %>%
    reduce(full_join)

  dataset_merged_final <- dataset_merged_final %>%
    filter(RIAGENDR == 2) %>%
    mutate(RIDRETH1 = case_when(RIDRETH1 == 1 ~ " Mexican American"
                                , RIDRETH1 == 2 ~ " Other Hispanic"
                                , RIDRETH1 == 3 ~ " Non-Hispanic White"
                                , RIDRETH1 == 4 ~ " Non-Hispanic Black"
                                , RIDRETH1 == 5 ~ " Other Race - Including Multi-Racial")) %>%
    mutate(RIDRETH1 = factor(RIDRETH1) %>%
             relevel(., ref = " Non-Hispanic White")) %>%
    mutate(RIDRETH3 = case_when(RIDRETH3 == 1 ~ " Mexican American"
                                , RIDRETH3 == 2 ~ " Other Hispanic"
                                , RIDRETH3 == 3 ~ " Non-Hispanic White"
                                , RIDRETH3 == 4 ~ " Non-Hispanic Black"
                                , RIDRETH3 == 6 ~ " Non-Hispanic Asian"
                                , RIDRETH3 == 7 ~ " Other Race - Including Multi-Racial")) %>%
    mutate(RIDRETH3 = factor(RIDRETH3) %>%
             relevel(., ref = " Non-Hispanic White")) %>%
    mutate(RHQ540 = ifelse(RHQ540 == 1
                           , " yes"
                           , " no")) %>%
    mutate(RHQ540 = factor(RHQ540) %>%
             relevel(., ref = " no")) 
  
  
  return(dataset_merged_final)
}
