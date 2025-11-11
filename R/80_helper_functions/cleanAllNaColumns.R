if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/cleanAllNaColumns.R"))

#' cleanAllNaColumns Take any columns with NA as values and replace it with "-"
#'
#' @param .ds The table body of a gtsummary object
#'
#' @return The gtsummary object with NA cells replaced with "-"
#' @export
#'
#' @importFrom dplyr mutate across all_of starts_with
cleanAllNaColumns <- function(.ds){
  # Clean all NA columns
  .outputDs <- .ds |>
    dplyr::mutate(dplyr::across(dplyr::all_of(dplyr::starts_with("stat_")),
                                list(~dplyr::case_when(grepl(paste(c("NA"), collapse='|'), .) ~  "-",
                                                       TRUE                                   ~ .)), .names = "{.col}"))
  
  return(.outputDs)
}