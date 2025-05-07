#############################################################################################################
################################  MAIN SCRIPT - FORMING NHANES MERGED DATASET  ##############################
#############################################################################################################

working_directory <- "/Users/vynguyen/Dropbox/Mac/Documents/GitHub/cancer_mortality_chemicals"

setwd(working_directory)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  Assign Directories of NHANES Datasets  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

mortality_directory <- paste(working_directory
                             , "Mortality Datasets"
                             , sep = "/") 

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  Compile the NHANES Datasets  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

# Upload the cleaning documentation for all datasets
list_master_files <- upload_nhanes_master_files("NHANES - Master List of Files 1i.xlsx")

# Extract the individual mortality datasets and compile them into the unclean mortality dataset
mortality_unclean <- compile_mortality_dataset(dataset_directory = mortality_directory
                                               , current_directory = working_directory)

setwd(working_directory)
response_unclean <- compile_datasets(cleaning_documentation = list_master_files$Response
                                     , current_directory = working_directory
                                     , name_dataset = "Response")

dietary_unclean <- NHANES_dietary_final

# response_unclean <- clean_duplicates_of_seqn_from_cycles(response_unclean)


demographics_unclean <- compile_datasets(cleaning_documentation = list_master_files$Demographics
                                         , current_directory = working_directory
                                         , name_dataset = "Demographics")

# demographics_unclean <- dumb_compile_demographics_datasets(list_document_cleaning = list_master_files
#                                                            , current_directory = working_directory
#                                                            , name_dataset = "Demographics")


# Fix this due to change from df to list for the cleaning documentation
medications_unclean <- compile_datasets(cleaning_documentation = list_master_files$Questionnaire %>%
                                          filter(grepl("\\bPrescription Medications\\b"
                                                       , .$file_summary) == TRUE &
                                                   is.na(.$SDDSRVYR) == FALSE)
                                        , current_directory = working_directory
                                        , name_dataset = "Questionnaire")


chemicals_unclean <- compile_datasets(cleaning_documentation = list_master_files$Chemicals
                                      , current_directory = working_directory
                                      , name_dataset = "Chemicals")


weights_unclean <- compile_datasets(cleaning_documentation = list_master_files$Weights
                                    , current_directory = working_directory
                                    , name_dataset = "Weights")

occupations_unclean <- compile_datasets(cleaning_documentation = list_master_files$Occupation
                                        , current_directory = working_directory
                                        , name_dataset = "Occupation")

setwd(working_directory)
questionnaire_unclean <- compile_datasets(cleaning_documentation = list_master_files$Questionnaire %>%
                                            filter(grepl("\\bPrescription Medications\\b"
                                                         , .$file_summary) == FALSE &
                                                     is.na(.$SDDSRVYR) == FALSE)
                                          , current_directory = working_directory
                                          , name_dataset = "Questionnaire")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  Clean the NHANES Datasets  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

# Clean the mortality dataset
mortality_clean <- clean_mortality_dataset(mortality_unclean
                                           , list_master_files
                                           , "Mortality")

dietary_clean <- clean_dietary_dataset(dietary_unclean
                                       , list_master_files
                                       , "Dietary")

demographics_clean <- clean_demographics_dataset(demographics_unclean
                                                 , list_master_files
                                                 , "Demographics")

response_clean <- clean_response_dataset(response_unclean
                                         , list_master_files
                                         , "Response"
                                         , demographics_clean)

medications_clean <- clean_medications_dataset(medications_unclean
                                               , list_master_files
                                               , "Questionnaire")

list_chemicals_clean <- clean_chemicals_dataset(chemicals_unclean
                                                , list_master_files
                                                , "Chemicals")

chemicals_clean <- list_chemicals_clean$only_harmonized_variable

comments_unclean <- list_chemicals_clean$harmonized_and_unharmonized_variables

comments_clean <- form_comments_dataset(comments_unclean
                                        , list_master_files
                                        , "Chemicals")

weights_clean <- form_survey_weights_dataset(weights_unclean
                                             , list_master_files
                                             , "Weights")

occupation_clean <- clean_occupation_dataset(occupations_unclean
                                             , list_master_files)


# process_fix_categories(list_master_files$`Questionnaire Fix Category`)
# 
# check_num_cycles_documentation(list_master_files
#                                , "Questionnaire")

# process_lower_cases_fix_cats(list_master_files$`Questionnaire Fix Category`)

# check_new_codename(list_master_files
#                    , "Questionnaire")
# 
# eliminate_fix_categories_same(list_master_files$`Questionnaire Fix Category`)


questionnaire_clean <- clean_questionnaire_dataset(questionnaire_unclean
                                                   , list_master_files
                                                   , "Questionnaire")


#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  Merge the individual datasets together  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

df_medications_drug_info <- create_dictionary_drugs("RXQ_DRUG")

df_dictionary <- create_dictionary(list_dataset = list("mortality" = mortality_clean
                                                       , "dietary" = dietary_clean
                                                       , "demographics" = demographics_clean
                                                       , "response" = response_clean
                                                       , "medications" = medications_clean
                                                       , "questionnaire" = questionnaire_clean
                                                       , "chemicals" = chemicals_clean
                                                       , "occupation" = occupation_clean
                                                       , "weights" = weights_clean
                                                       , "comments" = comments_clean)
                                   , list_documentations = list_master_files)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  Merge Datasets Together  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

library(readxl)
df_covariates_initial <- read_excel("covariates_for_voe_initial.xlsx")

nhanes_merged_women <- merge_dataset_together(list("mortality" = mortality_clean
                                                   , "dietary" = dietary_clean
                                                   , "demographics" = demographics_clean
                                                   , "questionnaire" = questionnaire_clean
                                                   , "response" = response_clean
                                                   , "chemicals" = chemicals_clean)
                                              , df_covariates_initial)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  Identify potential confounders  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

df_num_covariates_cancer_mort <- count_covariates_with_cancer_mort(dataset_merged = nhanes_merged_women
                                                                   , dataset_covariates = df_covariates_initial
                                                                   , dataset_dictionary = df_dictionary
                                                                   , cancer_mort_variable = c("VNCANCERMOR"
                                                                                              , "PERMTH_INT"))

list_univariate_covariates_cancer_mort <- run_univariate_regressions_all_confounders(dataset_merged = nhanes_merged_women
                                                                                   , dataset_covariates = df_covariates_initial
                                                                                   , dataset_dictionary = df_dictionary
                                                                                   , cancer_mort_variable = c("VNCANCERMOR"
                                                                                                              , "PERMTH_INT"))

list_adjusted_covariates_cancer_mort <- run_regressions_all_confounders(dataset_merged = nhanes_merged_women
                                                                        , dataset_covariates = df_covariates_initial
                                                                        , vector_confounders = c("RIDAGEYR"
                                                                                                 , "RIDRETH1")
                                                                        , dataset_dictionary = df_dictionary
                                                                        , cancer_mort_variable = c("VNCANCERMOR"
                                                                                                   , "PERMTH_INT"))

df_covariates_finalizing <- read_excel("covariates_for_voe_initial.xlsx")

list_full_model_covariates_cancer_mort <- run_full_model_selected_confounders(dataset_merged = nhanes_merged_women
                                                                              , dataset_covariates = df_covariates_finalizing
                                                                              , dataset_dictionary = df_dictionary
                                                                              , cancer_mort_variable = c("VNCANCERMOR"
                                                                                                         , "PERMTH_INT"))


stairway_plot(list_regression = list_univariate_covariates_cancer_mort
              , dataset_merged = nhanes_merged_women
              , outcome_variables = c("VNCANCERMOR"
                                      , "PERMTH_INT")
              , current_directory = working_directory
              , name_of_folder = "Stairway Plots Univariate - Potential Covariates & Cancer Mortality")


stairway_plot(list_regression = list_adjusted_covariates_cancer_mort
              , dataset_merged = nhanes_merged_women
              , outcome_variables = c("VNCANCERMOR"
                                      , "PERMTH_INT")
              , vector_confounders = c("RIDAGEYR"
                                       , "RIDRETH1")
              , current_directory = working_directory
              , name_of_folder = "Stairway Plots Adjusted - Potential Covariates & Cancer Mortality")

stairway_plot(list_regression = list_adjusted_covariates_cancer_mort
              , dataset_merged = nhanes_merged_women
              , outcome_variables = c("VNCANCERMOR"
                                      , "PERMTH_INT")
              , vector_confounders = c("RIDAGEYR"
                                       , "RIDRETH1")
              , current_directory = working_directory
              , name_of_folder = "Stairway Plots log10 Adjusted - Potential Covariates & Cancer Mortality")

setwd(working_directory)
assortment_plots(list_regression = list_full_model_covariates_cancer_mort
                 , dataset_merged = nhanes_merged_women
                 , outcome_variables = c("VNCANCERMOR"
                                         , "PERMTH_INT")
                 , vector_confounders = df_covariates_finalizing %>%
                   filter(include_for_voe == "yes") %>%
                   pull(variable_codename_use)
                 , current_directory = working_directory
                 , name_of_folder = "Assortment Plot Fully Adjusted - Potential Covariates & Cancer Mortality")

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~  Include chemicals based on high detection frequency  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

df_chemical_covariates_counts <- count_chemicals_covariates(dataset_merged = nhanes_merged_women
                                                            , df_chemicals_original = chemicals_clean
                                                            , outcome_variables = c("VNCANCERMOR"
                                                                                    , "PERMTH_INT")
                                                            , vector_covariates = df_covariates_finalizing %>%
                                                              filter(include_for_voe == "yes") %>%
                                                              pull(variable_codename_use)
                                                            , dataset_dictionary = df_dictionary
                                                            , dataset_chem_comments = comments_clean
                                                            , dataset_chem_codenames_comments = list_master_files$Chemicals)

df_included_chemicals <- include_chem_based_on_detection_freq(df_stats = df_chemical_covariates_counts
                                                              , threshold = 50)

vector_included_covariates <- df_covariates_finalizing %>%
  filter(include_for_voe == "yes") %>%
  pull(variable_codename_use)

vector_included_chemicals <- df_included_chemicals %>%
  pull(variable_codename_use)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~  Create subset with relevant chemicals and covariates  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

subset_nhanes_merged_women <- include_relevant_chem_and_covariates(dataset_merged = nhanes_merged_women
                                                                   , outcome_variables = c("VNCANCERMOR"
                                                                                             , "PERMTH_INT")
                                                                   , vector_covariates = vector_included_covariates
                                                                   , vector_chemicals = vector_included_chemicals)

df_counts_by_percentiles <- count_participants_in_percentile_chem(dataset_merged = subset_nhanes_merged_women
                                                                  , outcome_variables = c("VNCANCERMOR"
                                                                                          , "PERMTH_INT")
                                                                  , vector_covariates = vector_included_covariates
                                                                  , vector_chemicals = vector_included_chemicals)

#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~  Test VoE Pipeline with Methyl Paraben  ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#
#~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~#

type_models <- c("linear"
                 , "novemtiles"
                 , "splines")

distribution_restrictions <- c("00_100"
                               , "00_99")

df_cancer_mort_chem_full_models <- run_full_model_chemicals(dataset_merged = subset_nhanes_merged_women
                                                            , outcome_variables = c("VNCANCERMOR"
                                                                                    , "PERMTH_INT")
                                                            , vector_covariates = vector_included_covariates
                                                            , vector_chemicals = "URXMPB"
                                                            , type_models = type_models
                                                            , distribution_restrictions = distribution_restrictions)

