print(glue::glue("Enter: /R/00_main.R"))
#-----------------------------------------------------------
# Program: main.R
# Author:  Scott Kreider
# Date:    2025-03-05
# Purpose: Main script
# Creates: Source query project scripts
#-----------------------------------------------------------
pacman::p_load(glue, gtsummary, lubridate, rmarkdown, dplyr, arsenal
               ,officer, flextable, labelled, tidyr, officedown, forcats)
# remotes::install_github("corrona-it/tidycoRe")

# If TRUE - print each script title to the console when running code
debug_print = TRUE

# Source configuration file
source("./config.R")

# Print current registry data folder
print(glue::glue("Data Folder URL: {registry_data_folder_url}"))


# Declare current query version
query_version <- "version1"
query_project_folder_url <- glue::glue("{query_project_folder}/{query_version}/")
# Print current query project folder
print(glue::glue("Project Folder URL: {query_project_folder_url}"))

# Source helper functions manager script
source("./R/80_helper_functions_mgr.R")

# Source project setup script
# NOTE: This script creates path variables to easily allow us to output our data, figures, tables, and report
source("./R/90_project_setup.R")




# Declare the registry abbreviation (in the format ad, ibd, pso, ra, psa)
#     NOTE: No current template code exists for ms, raj, or nmo)
(registry_abbreviation <- "pso")

# Enter date of analysis dataset for this query project (in the format YYYY-MM-DD)
(dataset_folder_date <- lubridate::date("2025-10-10"))
(dataset_date <- lubridate::date("2025-10-06"))
(dataset_year <- lubridate::year(dataset_date))

# Registry dataset folder URL - direct folder where the registry analysis datasets live
(registry_analysis_dataset_folder <- glue::glue("{registry_data_folder_url}/monthly/{dataset_year}/{dataset_folder_date}/"))

# Source cohort setup and variable list R scripts
source(glue::glue("./R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_variable_list.R"))
source(glue::glue("./R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_cohort_setup.R"))

# Source tables R scripts
source("./R/20_tables_mgr.R")

# Source figures R scripts
source("./R/30_figures_mgr.R")

# Source supporting analysis scripts
source("./R/40_supporting_analysis/supporting_analysis1.R")

# Source report output
source("./R/70_output_report.R")
