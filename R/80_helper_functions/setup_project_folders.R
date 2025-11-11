if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/setup_project_folders.R"))
setup_project_folders <- function(query_project_folder) {
  version_folder <- file.path(query_project_folder)
  
  if (!dir.exists(version_folder)) {
    # Create the version folder and its subfolders
    print(glue::glue("Creating query project output folder:"))
    print(glue::glue("  Base Folder: {query_project_folder}"))
    print(glue::glue("  Subfolders: analytic_data, tables, figures, reports"))
    dir.create(version_folder, recursive = TRUE)
    dir.create(file.path(version_folder, "analytic_data"))
    dir.create(file.path(version_folder, "tables"))
    dir.create(file.path(version_folder, "figures"))
    dir.create(file.path(version_folder, "reports"))
  }
  
  # Assign project folder paths
  project_data_folder <- file.path(version_folder, "analytic_data")
  project_tables_folder <- file.path(version_folder, "tables")
  project_figures_folder <- file.path(version_folder, "figures")
  project_reports_folder <- file.path(version_folder, "reports")
}