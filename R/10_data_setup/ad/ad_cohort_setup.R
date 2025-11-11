if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_cohort_setup.R"))
#-----------------------------------------------------------
# Program: ad_cohortSetup.R
# Author:  Tom Eckmann
# Date:    2024-07-17
# Purpose: Cohort setup script 
# Creates: projectAnalyticDataset - A dataset in the format
#             to be analyzed
#-----------------------------------------------------------

# I can pull in R-files in the AD registry
visits <- readRDS(glue::glue("{registry_data_folder_url}/monthly/{dataset_year}/{dataset_date}/exvisit_{dataset_date}.rds"))

projectAnalyticDataset <- visits |>
  haven::as_factor()

saveRDS(projectAnalyticDataset, file = glue("{project_data_folder}/projectAnalyticDataset.Rds"))

summary(projectAnalyticDataset)
