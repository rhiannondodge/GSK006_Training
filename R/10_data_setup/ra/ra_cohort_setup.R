if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_cohort_setup.R"))
#-----------------------------------------------------------
# Program: ra_cohortSetup.R
# Author:  T1WG
# Date:    2024-07-09
# Purpose: Cohort setup script 
# Creates: projectAnalyticDataset - A dataset in the format
#             to be analyzed
#-----------------------------------------------------------

### Read in the dataset with the variables to be summarized
### Subset to first visit and only dates since 2020
projectAnalyticDataset <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder}2_3_keyvisitvars_{dataset_date}.dta")) |>
  dplyr::filter(indexn == 1) |>
  dplyr::filter(as.Date(visitdate) >= as.Date("2020-01-01")) |>
  haven::as_factor()

saveRDS(projectAnalyticDataset, file = glue("{project_data_folder}/projectAnalyticDataset.Rds"))


summary(projectAnalyticDataset)