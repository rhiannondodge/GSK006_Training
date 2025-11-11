if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/cor_tbl_summary.R"))

#' cor_tbl_summary
#'
#' @param dataset The dataset that contains the data to be summarized
#' @param variableList A list of variables to be summarized in a predetermined format (see additional documentation)
#' @param byVariable The name of the variable to stratify the table by
#' @param addOverall (TRUE / FALSE) Whether to add an OVerall column (only works when byVariable is present)
#' @param overallLabel The label to add to the Overall column (only works when byVariable is present and addOverall is TRUE)
#' @param statistic The declaration for the statistics to be used in the summary
#' @param statLabels The labels to give the statistics for the summary
#' @param digits The number of digits to round the statistics to
#' @param differenceType The type of difference to calculate (only works when byVariable is present and has ONLY 2 levels)
#' @param missing (always / no / ifany) Whether to always show the number of Missing values for the variable being summarized
#' @param missingText The text to show in the table for the rows that contain the number of missing values
#'
#' @return A list containing the the summary tables
#' @export
#'
#' @importFrom gtsummary as_flex_table
cor_tbl_summary <- function(dataset
                            ,variableList
                            ,byVariable
                            ,addOverall = FALSE
                            ,overallLabel = "Overall"
                            ,statistic
                            ,statLabels
                            ,digits
                            ,differenceType
                            ,missing
                            ,missingText){
  # Initialize the list for the output tables
  .outputTables <- list()
  
  # Loop through each table and run cor_tbl_summary_single
  for(tableNumber in names(variableList)){
    print(tableNumber)
    .currentTable = variableList[[tableNumber]]
    
    .currentSubgroupSummary <- cor_tbl_summary_single(
      dataset = dataset
      ,variableList = .currentTable
      ,byVariable = byVariable
      ,addOverall = addOverall
      ,overallLabel = overallLabel
      ,statistic = statistic
      ,statLabels = statLabels
      ,digits = digits
      ,differenceType = differenceType
      ,missing = missing
      ,missingText = missingText
    )
    
    .outputTables[[tableNumber]] = .currentSubgroupSummary
  }
  
  return(.outputTables)
}