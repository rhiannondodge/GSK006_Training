if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/cor_tbl_summary_single.R"))

#' cor_tbl_summary_single Create a table 1 with the given variable list and definitions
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
#' @return The summary table
#' @export
#'
#' @importFrom scales comma
#' @importFrom dplyr all_of
#' @importFrom gtsummary tbl_summary add_overall add_difference modify_column_hide add_stat_label tbl_stack modify_footnote modify_header modify_table_body all_stat_cols everything
cor_tbl_summary_single <- function(dataset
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
  
  .stackableTables <- list()
  
  for(subgroupNumber in names(variableList)){
    print(subgroupNumber)
    
    # Pull the current variable list info from the input variable list
    .currentSubgroup = variableList[[subgroupNumber]]
    
    # Summarize the input dataset with the given variable list info
    .currentSubgroupSummary <- gtsummary::tbl_summary(
      dataset
      ,by = dplyr::all_of(byVariable)
      ,include = dplyr::all_of(.currentSubgroup$.variableGroup)
      ,label = .currentSubgroup$.labelGroup
      ,type = .currentSubgroup$.typeGroup
      ,value = .currentSubgroup$.dichotomousValueGroup
      ,missing = missing
      ,missing_text = missingText
      ,statistic = statistic
      ,digits = digits
    )
    
    # If adding an Overall column - add the column
    if(addOverall){
      .currentSubgroupSummary <- .currentSubgroupSummary |>
        gtsummary::add_overall()
    }
    
    # If adding a difference type - add the difference type
    if(!is.null(differenceType)){
      .currentSubgroupSummary <- .currentSubgroupSummary |>
        gtsummary::add_difference(differenceType) |>
        gtsummary::remove_abbreviation("CI = Confidence Interval") |>
        gtsummary::modify_column_hide(conf.low) |>
        gtsummary::modify_column_hide(conf.high)
    }
    
    # Add stat labels to custom defined statistics
    .currentSubgroupSummary <- .currentSubgroupSummary |>
      gtsummary::add_stat_label(label = statLabels)
    
    # If adding subgroups - add the subgroups with add_variable_group_header
    if(!is.null(.currentSubgroup$.variableSubgroups)){
      for(varSubGroup in names(.currentSubgroup$.variableSubgroups)){
        .currentSubgroupSummary <- .currentSubgroupSummary |>
          gtsummary::add_variable_group_header(
            header = varSubGroup
            ,variables = .currentSubgroup$.variableSubgroups[[varSubGroup]]
            ,indent = 2
          )
      }
    }
    
    # Add current summary to stackable tables list to stack at a later time
    #     PLUS: Indent basic rows by 6 to separate them from add_variable_group_header function
    .stackableTables[[subgroupNumber]] = .currentSubgroupSummary |>
      modify_column_indent(
        columns = label
        ,rows = row_type == "level"
        ,indent = 6
      ) |>
      modify_column_indent(
        columns = label
        ,rows = row_type == "missing"
        ,indent = 6
      )
  }
  
  # Get list of subgroup header names to add to the table
  .subgroupNames = names(.stackableTables)
  
  # Stack each subtable into one single table - assign names to be names from previous step
  .outputTable = gtsummary::tbl_stack(
    .stackableTables
    ,group_header = .subgroupNames
  )
  
  # Setup the final table to output
  .outputTable <- .outputTable |>
    gtsummary::modify_footnote(gtsummary::everything() ~ NA) |> # Remove default footnotes
    gtsummary::modify_header(
      gtsummary::all_stat_cols() ~ "**{level}**  \n N = {n}" # Define stat column header
    )
  
  if(addOverall){
    .outputTable <- .outputTable |>
      gtsummary::modify_header(
        stat_0 ~ glue::glue("**{overallLabel}**  \n N = {{N}}") # Define Overall column header
      )
  }
  if(!is.null(differenceType)){
    .outputTable <- .outputTable |>
      gtsummary::modify_header(
        "estimate" ~ "**Standardized Mean Difference**" # Change name of different to SMD
      )
  }
  
  # Finalize formatting for output table
  .outputTable <- .outputTable |>
    gtsummary::modify_bold(columns = "groupname_col", rows = all()) |>
    gtsummary::modify_bold(columns = "label", rows = is.na(row_type)) |>
    gtsummary::modify_bold(columns = "label", rows = row_type == "variable_group") |>
    gtsummary::modify_table_body(~ .x %>%
                                   pivotHeadings()) |>
    gtsummary::modify_table_body(~ .x %>%
                                   cleanAllNaColumns()) |>
    gtsummary::bold_labels()
  
  
  return(.outputTable)
}

