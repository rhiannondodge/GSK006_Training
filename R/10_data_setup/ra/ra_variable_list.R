if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_variable_list.R"))
#-----------------------------------------------------------
# Program: ra_variableList.R
# Author:  T1WG
# Date:    2024-07-09
# Purpose: Variable list definitions for Table 1 creation
# Creates: Lists of variables and definitions for Table 1
#             creation
#-----------------------------------------------------------

# A Table 1 can be created by "stacking" and "merging" smaller subtables
#
# The variable groups below define metadata for the subtables that will
#     eventually be stacked together
#
# Each of the following "lists" contain information on the variables to be included
#   in the Table 1 calculations. Each list contains 4 separate pieces of information:
#
# 1) .variableGroup = A character vector of the names of the variables to be summarized
#
# 2) .variableSubgroups = A list of variables to be subgrouped together within the table
#       NOTE: The text you put in the name of the list item is the subgroup header in the table
#       e.g. .variableSubgroups = list(
#                                    "Current use" = c("pres_ist", "pres_pred", "pres_abx")
#                                    )
#
# 3) .labelGroup = A list of the variables and their associated labels
#     NOTE: By default - the variable labels will be what they are in the projectAnalyticDataset
#
# 4) .typeGroup = A list of assignments for the variables and their "types"
#     NOTE: By "default" R will "guess" what the type the variables should be - you can assign them
#           explicitly here
#     NOTE: Types are defined to be
#           continuous - a continuous/numeric variable with stats on a SINGLE line
#           continuous2 - a continuous/numeric variable with stats on MULTIPLE lines
#           categorical - a multi-category variable with all levels displayed
#           dichotomous - a binary variable with only one level displayed
#
# 5) .dichotomousValueGroup = A list of definitions for what the "displayed" level should be for
#       each of the variables defined to be "dichotomous"



## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1.1 ######
### Sociodemographic characteristics ####
`Sociodemographic characteristics` = list(
  .variableGroup = c(
    "work_status"
    ,"insurance_yes_no"
  )
  ,.labelGroup = list(
    work_status ~ "Work Status"
    ,insurance_yes_no ~ "Insurance"
  )
  ,.typeGroup = list(
    c(work_status) ~ "categorical"
    ,c(insurance_yes_no) ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(
    insurance_yes_no ~ "yes"
  )
)

### Health characteristics ####
`Health characteristics` = list(
  .variableGroup = c(
    "insurance_medicare"
    ,"insurance_medicaid"
    ,"insurance_va_military"
    ,"insurance_private"
  )
  ,.labelGroup = list(
    insurance_medicare ~ "Insurance - Medicare"
    ,insurance_medicaid ~ "Insurance - Medicaid"
    ,insurance_va_military ~ "Insurance - VA/Military"
    ,insurance_private ~ "Insurance - Private"
  )
  ,.typeGroup = list(
    c(insurance_private, insurance_va_military, insurance_medicaid, insurance_medicare) ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(
    insurance_medicare ~ "yes"
    ,insurance_medicaid ~ "yes"
    ,insurance_va_military ~ "yes"
    ,insurance_private ~ "yes"
  )
)


### History of comorbidities ####
`History of comorbidities` = list(
  .variableGroup = c(
    "insurance_medicare"
    ,"insurance_medicaid"
    ,"insurance_va_military"
    ,"insurance_private"
  )
  ,.labelGroup = list(
    insurance_medicare ~ "Insurance - Medicare"
    ,insurance_medicaid ~ "Insurance - Medicaid"
    ,insurance_va_military ~ "Insurance - VA/Military"
    ,insurance_private ~ "Insurance - Private"
  )
  ,.typeGroup = list(
    c(insurance_private, insurance_va_military, insurance_medicaid, insurance_medicare) ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(
    insurance_medicare ~ "yes"
    ,insurance_medicaid ~ "yes"
    ,insurance_va_military ~ "yes"
    ,insurance_private ~ "yes"
  )
)

# Table 1.1 stacked list
`table1.1` <- list(
  "Sociodemographic characteristics" = `Sociodemographic characteristics`
  ,"Health characteristics" = `Health characteristics`
  ,"History of comorbidities" = `History of comorbidities`
)


## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1.2 ######
### Disease characteristics ####
`Disease characteristics` = list(
  .variableGroup = c(
    "bp_systolic"
    ,"jtdeformever"
    ,"marital_status"
  )
  ,.labelGroup = list(
    bp_systolic ~ "Systolic Blood Pressure"
    ,jtdeformever ~ "Joint Deformity (ever)"
    ,marital_status ~ "Marital Status"
  )
  ,.typeGroup = list(
    c(bp_systolic) ~ "continuous2"
    ,c(jtdeformever) ~ "dichotomous"
    ,c(marital_status) ~ "categorical"
  )
  ,.dichotomousValueGroup = list(
    jtdeformever ~ "yes"
  )
)

### Treatment characteristics ####
`Treatment characteristics` = list(
  .variableGroup = c(
    "weight_lb"
    ,"hx_humira"
    ,"region"
  )
  ,.labelGroup = list(
    weight_lb ~ "Weight (lbs)"
    ,hx_humira ~ "History of Humira"
    ,region ~ "Geographic Region"
  )
  ,.typeGroup = list(
    c(weight_lb) ~ "continuous2"
    ,c(hx_humira) ~ "dichotomous"
    ,c(region) ~ "categorical"
  )
  ,.dichotomousValueGroup = list(
    hx_humira ~ "yes"
  )
)

# Table 1.2 stacked list
`table1.2` <- list(
  "Disease characteristics" = `Disease characteristics`
  ,"Treatment characteristics" = `Treatment characteristics`
)


## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1.3 ######
### Patient-reported outcomes ####
`Patient-reported outcomes` = list(
  .variableGroup = c(
    "pt_pain"
    ,"hx_humira"
    ,"bmi_cat3"
  )
  ,.labelGroup = list(
    pt_pain ~ "Patient Pain Value"
    ,hx_humira ~ "History of Humira"
    ,bmi_cat3 ~ "BMI Category"
  )
  ,.typeGroup = list(
    c(pt_pain) ~ "continuous2"
    ,c(hx_humira) ~ "dichotomous"
    ,c(bmi_cat3) ~ "categorical"
  )
  ,.dichotomousValueGroup = list(
    hx_humira ~ "yes"
  )
)

# Table 1.3 stacked list
`table1.3` <- list(
  "Patient-reported outcomes" = `Patient-reported outcomes`
)


# Stacked list for table1.1, table1.2, table1.3
fullVariableList <- list(
  "table1.1" = `table1.1`
  ,"table1.2" = `table1.2`
  ,"table1.3" = `table1.3`
)
