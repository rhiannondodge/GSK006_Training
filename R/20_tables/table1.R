# table1.R: create table 1

if(debug_print) print(glue::glue("Enter: /R/20_tables/table1.R"))
.statistic <- list(
  all_continuous2() ~ c("{mean2}, ({sd2})"
                        ,"{median2} ({p25_2}, {p75_2})"
  )
  ,all_categorical() ~ c("{n} ({p}%)")
  ,all_dichotomous() ~ c("{n} ({p}%)")
)

# Declare if you want to add a CI for the categorical variables
#   This is a list parameter with 2 options
#   addCi: (TRUE/FALSE) Whether you want to include the CI
#   newline: (TRUE/FALSE) Whether you want to add a carriage return between the stat and the CI
# NOTE: By default - the CI will be included in the same cell as the % calculation
#   newline determines if the CI is on the line directly below the pct calculation
#   newline is ignored if addCi = FALSE
.addCategoricalCi = list(addCi = FALSE, newline = FALSE)

### Declare number of digits to be rounded to ####
#       NOTE: The order of these digits corresponds to the declared {statistics}
#             in the prior step
.digits <- list(
  all_continuous() ~ c(1, 2)
  ,all_categorical() ~ c(0, 1)
)

### Declare the labels for the statistics in the table output ####
#       NOTE: Each row corresponds to the declared "statistics" in the prior step
.statLabels <- list(
  all_continuous2() ~ c("Mean (SD)",
                        "Median (Q1, Q3)")
  ,all_categorical() ~ c("n (%)")
)


.differenceType <- NULL

### Declare whether to include "missings" in the table ####
#       NOTE: Options are - (always / no / ifany)
.missing = "no"

### Declare text for missings in the table ####
.missingText = "Missing"


## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Declare the "by" variable ######
#     NOTE: If using add_difference() - this variable must have only 2 levels. If not
#           using add_difference() then this variable can have 2 or more levels

 .byVariable <- NULL
# .byVariable <- "by_var"


## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1 ######
.finalTable1.1 <- cor_tbl_summary_single(
  dataset = projectAnalyticDataset
  ,variableList = `table1.1`   
  ,byVariable = .byVariable
  ,addOverall = FALSE
  ,overallLabel = "All initiators"
  ,statistic = .statistic
  ,statLabels = .statLabels
  ,digits = .digits
  ,differenceType = .differenceType
  ,missing = .missing
  ,missingText = .missingText
)

.finalTable1.2 <- cor_tbl_summary_single(
  dataset = projectAnalyticDataset
  ,variableList = `table1.2`   
  ,byVariable = .byVariable
  ,addOverall = FALSE
  ,overallLabel = "All initiators"
  ,statistic = .statistic
  ,statLabels = .statLabels
  ,digits = .digits
  ,differenceType = .differenceType
  ,missing = .missing
  ,missingText = .missingText
)

.finalTable1.3 <- cor_tbl_summary_single(
  dataset = projectAnalyticDataset
  ,variableList = `table1.3`   
  ,byVariable = .byVariable
  ,addOverall = FALSE
  ,overallLabel = "All initiators"
  ,statistic = .statistic
  ,statLabels = .statLabels
  ,digits = .digits
  ,differenceType = .differenceType
  ,missing = .missing
  ,missingText = .missingText
)

### Output 1 ######
saveRDS(.finalTable1.1, file = glue("{project_tables_folder}table1_1.rds"))
saveRDS(.finalTable1.2, file = glue("{project_tables_folder}table1_2.rds"))
saveRDS(.finalTable1.3, file = glue("{project_tables_folder}table1_3.rds"))




## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
# Alternative - loop through all ######
# .finalTable1 <- cor_tbl_summary(
#   dataset = projectAnalyticDataset
#   ,variableList = fullVariableList
#   ,byVariable = .byVariable
#   ,addOverall = FALSE
#   ,overallLabel = NULL
#   ,statistic = .statistic
#   ,statLabels = .statLabels
#   ,digits = .digits
#   ,differenceType = NULL
#   ,missing = .missing
#   ,missingText = .missingText
# )
# 
# ### Output tables ######
# saveRDS(.finalTable1$table1.1, file = glue("{project_tables_folder}table1_1.rds"))
# saveRDS(.finalTable1$table1.2, file = glue("{project_tables_folder}table1_2.rds"))
# saveRDS(.finalTable1$table1.3, file = glue("{project_tables_folder}table1_3.rds"))