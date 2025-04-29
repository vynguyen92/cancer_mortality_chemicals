include_relevant_chem_and_covariates <- function(dataset_merged
                                                 , outcome_variables
                                                 , vector_covariates
                                                 , vector_chemicals)
{
  relevant_colnames <- c("SEQN"
                         , "SEQN_new"
                         , all_of(outcome_variables)
                         , all_of(vector_covariates)
                         , all_of(vector_chemicals)) %>%
    unique(.)
  
  subset_merged <- dataset_merged %>%
    select(all_of(relevant_colnames)) %>%
    mutate(SDDSRVYR = as.character(SDDSRVYR))
  
  return(subset_merged)
}