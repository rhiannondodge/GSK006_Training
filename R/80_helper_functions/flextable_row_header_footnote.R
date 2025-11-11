if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/cor_tbl_summary.R"))

#' flextable_row_header_footnote Add a footnote to a row header in a flextable object
#'
#' @param .ft The flextable object to add a footnote to
#' @param labelName The text in the variable label column on which to add the footnote
#' @param footnoteText The text of the footnote
#' @param footnoteSymbol The symbol to use for the footnote
#' @param matchCase Whether to match the case of the variable label which will get the footnote (default = FALSE)
#'
#' @return A flextable object with a footnote added to the predetermined row header
#' @export
flextable_row_header_footnote <- function(.ft, labelName, footnoteText, footnoteSymbol, matchCase = FALSE){
  
  # Check if dataset is flextable - if not - print warning and return NULL
  if(!inherits(.ft,"flextable")){
    warning("The input dataset is not a 'flextable' object")
    return()
  }
  
  # Identify rows headers that match the given label
  rowHeaderMatches <- which(grepl(labelName, .ft$body$dataset$label, ignore.case = !matchCase))
  if(length(rowHeaderMatches) == 0){
    warning(glue::glue("The input dataset does not have a label that matches labelName = '{labelName}' with matchCase = '{matchCase}'"))
    return(.ft)
  }
  
  # Add footnote to table at specified position(s)
  .outputFlextable <- .ft |>
    flextable::footnote(
      value = flextable::as_paragraph(footnoteText)
      ,i = rowHeaderMatches
      ,j = "label"
      ,ref_symbols = footnoteSymbol
    )
  
  return(.outputFlextable)
}