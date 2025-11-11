if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/pivotHeadings.R"))

#' pivotHeadings Take in a gtsummary object and pivot the subgroup headings from the first column to spanning header rows
#'
#' @param .ds The table body of a gtsummary object
#'
#' @return The gtsummary object with the subgroup headings as spanning header rows and the first column removed
#' @export
#'
#' @importFrom dplyr add_row
pivotHeadings <- function(.ds){
  
  .subgroupHeadings <- unique(.ds$groupname_col[!is.na(.ds$groupname_col)])
  .subgroupHeadingLocations <- c()
  
  # ID the rows that will be the anchors for the subgroup headings
  for(.subgroupName in .subgroupHeadings){
    .subgroupHeadingLocations <- c(.subgroupHeadingLocations, min(which(.ds$groupname_col == .subgroupName)))
  }
  
  # Remove the first column from the dataset
  .outputDs <- .ds[,-1]
  
  # Loop through and add the rows
  for(i in 1:length(.subgroupHeadings)){
    .outputDs <- .outputDs |>
      dplyr::add_row(label = .subgroupHeadings[i], .after = .subgroupHeadingLocations[i]-1+(i-1))
  }
  
  return(.outputDs)
}