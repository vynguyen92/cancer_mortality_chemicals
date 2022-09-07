merge_dataset_together <- function(list_dataset)
{
  library("tidyverse")
  library("readxl")
  
  
  
  # joining_by_common_columns <- function(x, y) 
  # {
  #   common_columns <- intersect(colnames(x)
  #                               , colnames(y))
  #   
  #   dataset_merged <- full_join(x
  #                               , y
  #                               , by = common_columns)
  #   
  #   return(dataset_merged)
  # }
  # 
  # dataset_merged_final <- list_dataset %>%
  #   reduce(joining_by_common_columns)
  # 
  # return(dataset_merged_final)
}
