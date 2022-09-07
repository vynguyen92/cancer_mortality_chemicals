count_chemicals_covariates <- function(dataset_merged
                                       , dataset_covariates
                                       , dataset_dictionary)
{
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
  print(chemicals)
}