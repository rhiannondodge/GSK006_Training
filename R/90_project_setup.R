if(debug_print) print(glue::glue("Enter: /R/90_project_setup.R"))

# Temporary output subfolders
(temp_data_folder <- "./temp_output/temp_data/")
(temp_figures_folder <- "./temp_output/temp_figures/")
(temp_tables_folder <- "./temp_output/temp_tables/")
(temp_reports_folder <- "./temp_output/temp_reports/")

setup_project_folders(query_project_folder = query_project_folder_url)

# Project output subfolders
(project_data_folder <- glue::glue("{query_project_folder_url}/analytic_data/"))
(project_figures_folder <- glue::glue("{query_project_folder_url}/figures/"))
(project_tables_folder <- glue::glue("{query_project_folder_url}/tables/"))
(project_reports_folder <- glue::glue("{query_project_folder_url}/reports/"))