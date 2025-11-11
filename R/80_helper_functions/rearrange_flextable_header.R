if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/rearrange_flextable_header.R"))

#' rearrange_flextable_header Move the top row of flextable table body into the table header
#'
#' @param .ds A flextable object that has the first row of the table body intended
#'            to be a row in the table header
#'
#' @return A flextable object with the top row of the body of the input dataset
#'          as a row in the table header
#' @export
rearrange_flextable_header <- function(.ds){
  
  # Check if dataset is flextable - if not - print warning and return NULL
  if(!inherits(.ds,"flextable")){
    warning("The input dataset is not a 'flextable' object")
    return()
  }
  
  # Pull header labels from first row of table body
  header_labels <- .ds$body$dataset[1, ]
  
  # Set these labels as the header
  ft <- .ds |>
    flextable::add_header_row(values = header_labels, top = TRUE) |>
    flextable::delete_rows(i = 1, part = "body") |>
    ftExtra::colformat_md(part = "header")
  
  # Horizontally merge rows for subgroup headings
  ft_final <- ft |>
    flextable::merge_h(i = grep("\\.",rownames(ft$body$dataset)))
  
  return(ft_final)
}