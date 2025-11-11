if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/pivot_huxtable_subgroup_headings.R"))

#' pivot_huxtable_subgroup_headings Pivot subgroup headings from gtsummary tbl_stack leftmost column
#'                          to spanning headers
#'
#' @param .ds A huxtable object that is a transformed gtsummary tbl_stack object with
#'            subgroup headings
#'
#' @return A huxtable object with the subgroup headings as spanning rows
#' @export
pivot_huxtable_subgroup_headings <- function(.ds){
  # Check if dataset is huxtable - if not - print warning and return NULL
  if(!inherits(.ds,"huxtable")){
    warning("The input dataset is not a 'huxtable' object")
    return()
  }
  
  # Check if dataset has groupname_col column - if not - print warning and return NULL
  if(!("groupname_col" %in% names(.ds))){
    warning("The input dataset does not have a column called groupname_col")
    return()
  }
  
  # ID the unique subgroup headings from the groupname_col column
  .subgroupHeadings <- unique(.ds$groupname_col[!is.na(.ds$groupname_col)])[-1]
  
  # Initialize a vector to store the row indices of the subgroup headings
  .subgroupHeadingLocations <- c()
  
  # ID the row numbers that will be the anchors for the subgroup headings and add to vector
  for(.subgroupName in .subgroupHeadings){
    .subgroupHeadingLocations <- c(.subgroupHeadingLocations, which(.ds$groupname_col == .subgroupName))
  }
  
  # Remove the groupname_col column from the huxtable dataset
  .columnToDelete <- which(colnames(.ds) == "groupname_col")
  .outputDs <- .ds[,-.columnToDelete]
  
  # Loop through and add the rows at the predetermined indices
  for(i in 1:length(.subgroupHeadings)){
    .outputDs <- .outputDs |>
      huxtable::insert_row(.subgroupHeadings[i]
                           ,after = .subgroupHeadingLocations[i]-1+(i-1)
                           ,fill = ""
                           ,colspan = ncol(.outputDs)
                           ,copy_cell_props = FALSE)
  }
  
  return(.outputDs)
}