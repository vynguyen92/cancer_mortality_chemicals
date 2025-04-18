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
      
    } else if(name_i == "questionnaire") {
      
      relevant_codenames <- dataframe_covariates %>%
        filter(in_dataset == name_i) %>%
        filter(grepl("^VN", variable_codename_use) == FALSE) %>%
        pull(variable_codename_use) %>%
        append(c("SEQN"
                 , "SEQN_new"
                 , "SDDSRVYR"
                 , "RHD043" # Reason didn't have period
                 , "RHQ030" # Had regular periods in the past 12 months? (Early cycles)
                 , "RHQ031" # Had regular periods in the past 12 months? (Later cycles)
                 , "ALQ120Q" # How often drink alcohol over past 12 mos
                 , "ALQ120U" # Unit of time for number of alchol drinks (e.g., per week, per month, or per year)
                 , "ALQ101" # Had at least 12 alcohol drinks/1 yr?
                 ) 
               , .)
      # print(relevant_codenames)
      
      dataset_i_updated <- dataset_i %>%
        select(all_of(relevant_codenames))
      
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
        
        relevant_codenames <- relevant_codenames %>%
          append(.
                 , "DRXTKCAL")
        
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


  dataset_merged_final <- remove_refused_or_dont_know_categories(df_unclean = dataset_merged_final
                                                                 , df_covariates_info = dataframe_covariates)

  # Determine menopausal status 
  dataset_merged_final <- dataset_merged_final %>%
    mutate(VNMENOPAUSESTAT = case_when(RHQ030 == 1 | RHQ031 == 1 ~ " premenopausal"
                                       , RHQ030 == 2 | RHQ031 == 2 & RHD043 %in% c(1,2,4,8,9) ~ " premenopausal"
                                       , RHQ030 == 2 | RHQ031 == 2 & RHD043 %in% c(7) ~ " postmenopausal")) %>%
    # Determine age at menopause 
    mutate(VNMENOPAUSEAGE = ifelse(VNMENOPAUSESTAT == " postmenopausal"
                                   , RHQ060
                                   , NA)) %>%
    # Calculate reproductive lifespan (i.e., distance between time duration between menopause and menarche)
    mutate(VNREPRODSPAN = ifelse(RHD043 == 7
                                 , RHQ060 - RHQ010
                                 , NA)) %>%
    mutate(VNPARITY = ifelse(RHQ171 >= 5
                             , " 5+"
                             , paste(" " 
                                     , as.character(RHQ171)
                                     , sep = "")))

  # Create variable to calculate the number of drinks per year from alcohol questionnaires
  dataset_merged_final <- dataset_merged_final %>%
    mutate(alc_recode = na_if(ALQ120Q, 777)) %>%
    mutate(alc_recode = na_if(ALQ120Q, 999)) %>%
    # convert no alcohol to 0
    mutate(alc_zero = case_when(ALQ101 == 2 ~ 0)) %>%
    # convert alcohol use into drinks per year (rounding to 52 weeks in a year)
    # merge 0 into drinks per year
    mutate(alc_count = case_when(ALQ120U == 1 ~ alc_recode*52, # number of drinks per week times 52 weeks
                                 ALQ120U == 2 ~ alc_recode*12, # number of drinks per month times 12 months
                                 ALQ120U == 3 ~ alc_recode    # number of drinks per year
    )) %>%
    mutate(VNALCOHOLPERYEAR = if_else(is.na(alc_zero) & is.na(alc_count)
                             , NA_real_
                             , coalesce(alc_zero, 0) + coalesce(alc_count, 0))) %>%
    # 2017-2018 cycle - the alcohol variables changed
    select(-c(alc_recode
              , alc_zero
              , alc_count))

  # View(dataset_merged_final %>%
  #        select(VNMENOPAUSE, RHD043, RHQ060) %>%
  #        unique(.))

  dataset_merged_final <- treat_variables_with_zeros(df_unclean = dataset_merged_final
                                                     , df_covariates_info = dataframe_covariates)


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
             relevel(., ref = " no")) %>%
    mutate(SDDSRVYR = paste(" "
                            , SDDSRVYR
                            , sep = "")) %>%
    mutate(SDDSRVYR  = factor(SDDSRVYR
                              , levels = unique(SDDSRVYR)) %>%
             relevel(., ref = " -1")) %>%
    mutate(DMDEDUC2 = case_when(DMDEDUC2 == 1 ~ " Less Than 9th Grade"
                                , DMDEDUC2 == 2 ~ " 9-11th Grade (Includes 12th grade with no diploma)"
                                , DMDEDUC2 == 3 ~ " High School Grad/GED or Equivalent"
                                , DMDEDUC2 == 4 ~ " Some College or AA degree"
                                , DMDEDUC2 == 5 ~ " College Graduate or above")) %>%
    mutate(DMDEDUC2 = factor(DMDEDUC2
                             , levels = c(" Less Than 9th Grade"
                                          , " 9-11th Grade (Includes 12th grade with no diploma)"
                                          , " High School Grad/GED or Equivalent"
                                          , " Some College or AA degree"
                                          , " College Graduate or above")) %>%
            relevel(., ref = " Less Than 9th Grade")) %>%
    mutate(VNMENOPAUSESTAT = factor(VNMENOPAUSESTAT) %>%
             relevel(., ref = " premenopausal")) %>%
    mutate(VNPARITY = factor(VNPARITY
                             , levels = c(" 0"
                                          , " 1"
                                          , " 2"
                                          , " 3"
                                          , " 4"
                                          , " 5+")) %>%
             relevel(., ref = " 0"))
  
  return(dataset_merged_final)
}
