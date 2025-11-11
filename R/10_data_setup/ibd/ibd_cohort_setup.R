if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_cohort_setup.R"))
#-----------------------------------------------------------
# Program: ibd_cohortSetup.R
# Author:  T1WG
# Date:    2024-07-17
# Purpose: Cohort setup script 
# Creates: projectAnalyticDataset - A dataset in the format
#             to be analyzed
#-----------------------------------------------------------


### Read in the dataset with the variables to be summarized
### Subset to first visit and only dates since 2020
projectAnalyticDataset <- readRDS(glue::glue("{registry_analysis_dataset_folder}/Analytic Data/IBD_Analytic_file_{dataset_date}.rds")) |>
  haven::as_factor()


saveRDS(projectAnalyticDataset, file = glue("{project_data_folder}/projectAnalyticDataset.Rds"))


summary(projectAnalyticDataset)