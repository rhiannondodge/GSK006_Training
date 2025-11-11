if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_variable_list.R"))
#-----------------------------------------------------------
# Program: ad_variableList.R
# Author:  Tom Eckmann
# Date:    2024-07-17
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
    "age",
    "race_cat4",
    "hispanic"
  ),
  .labelGroup = list(
    age ~ "Age in years",
    race_cat4 ~ "Race",
    hispanic ~ "Ethnicity"
  ),
  .typeGroup = list(
    c(age) ~ "continuous2",
    c(race_cat4) ~ "categorical",    
    c(hispanic) ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(
    hispanic ~ "Hispanic or Latino"
  )
)

### Health characteristics and history of comorbidities ####
`Health characteristics and history of comorbidities` = list(
  .variableGroup = c(
    "bmi",
    "bmi_cat3",
    "hx_comor_cvd"
  ),
  .labelGroup = list(
    bmi ~ "BMI (kg/m2)",
    bmi_cat3 ~ "BMI (kg/m2)",
    hx_comor_cvd ~ "Cardiovascular disease"
  ),
  .typeGroup = list(
    c(bmi) ~ "continuous2",
    c(bmi_cat3) ~ "categorical",
    c(hx_comor_cvd) ~ "dichotomous"
  )
  ,.dichotomousValueGroup = NULL
)

# Table 1.1 stacked list
`table1.1` = list(
  "Sociodemographic characteristics" = `Sociodemographic characteristics`
  ,"Health characteristics and history of comorbidities" = `Health characteristics and history of comorbidities`
)


## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1.2 ######
### Disease characteristics ####
`Disease characteristics` = list(
  .variableGroup = c(
    "onsetcat",
    "ageonset"
  ),
  .labelGroup = list(
    onsetcat ~ "AD symptom onset",
    ageonset ~ "Estimated age at AD onset (years)"
  ),
  .typeGroup = list(
    c(ageonset) ~ "continuous2",
    c(onsetcat) ~ "categorical"
  )
  ,.dichotomousValueGroup = NULL
)

### Treatment characteristics ####
`Treatment characteristics` = list(
  .variableGroup = c(
    "hx_photo"
  ),
  .labelGroup = list(
    hx_photo ~ "History of phototherapy"
  ),
  .typeGroup = list(
    c(hx_photo) ~ "dichotomous"
  )
  ,.dichotomousValueGroup = NULL
)

# Table 1.2 stacked list
`table1.2` = list(
  "Disease characteristics" = `Disease characteristics`
  ,"Treatment characteristics" = `Treatment characteristics`
)


## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1.3 ######
### Patient-reported outcomes ####
`Patient-reported outcomes` = list(
  .variableGroup = c(
    "ptseverity_ad",
    "pt_pain_skin_worst_24hr",
    "trigger_coldtemp"
  ),
  .labelGroup = list(
    ptseverity_ad ~ "Global assessment of AD severity",
    pt_pain_skin_worst_24hr ~ "Worst skin pain in the past 24 hours (NRS: 0-10)",
    trigger_coldtemp ~ "Cold temperature"
  ),
  .typeGroup = list(
    c(pt_pain_skin_worst_24hr) ~ "continuous2",
    c(trigger_coldtemp) ~ "dichotomous",
    c(ptseverity_ad) ~ "categorical"
  )
  ,.dichotomousValueGroup = list(
    trigger_coldtemp ~ "Checked"
  )
)

# Table 1.3 stacked list
`table1.3` = list(
  "Patient-reported outcomes" = `Patient-reported outcomes`
)



# Stacked list for table1.1, table1.2, table1.3
fullVariableList <- list(
  "table1.1" = `table1.1`
  ,"table1.2" = `table1.2`
  ,"table1.3" = `table1.3`
)