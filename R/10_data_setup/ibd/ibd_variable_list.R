if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_variable_list.R"))
#-----------------------------------------------------------
# Program: ibd_variableList.R
# Author:  T1WG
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
    "age", "female_male", "marital_status")
  ,.labelGroup = list(
    age ~ "Age",
    female_male ~ "Sex",
    marital_status ~ "Marital Status"
  )
  ,.typeGroup = list(
    c(age) ~ "continuous2",
    c(female_male) ~ "dichotomous",
    c(marital_status) ~ "categorical"
  )
  ,.dichotomousValueGroup = list(
    female_male ~ "Female"
  )
)


### Ethnicity ####
`Ethnicity` = list(
  .variableGroup = c(
    "ethnic_jewish")
  ,.labelGroup = list(
    ethnic_jewish ~ "Jewish Ethnicity"
  )
  ,.typeGroup = list(
    c(ethnic_jewish) ~ "dichotomous"
  )
)

### Additional Characteristics ####
`Additional Characteristics` = list(
  .variableGroup = c(
    "bmi_cat4")
  ,.labelGroup = list(
    bmi_cat4 ~ "Body Mass Index (BMI)"
  )
  ,.typeGroup = list(
    c(bmi_cat4) ~ "categorical"
  )
)



### Clinical Characteristics and Medical ####
`Clinical Characteristics` = list(
  .variableGroup = c(
    "hx_comor_cvd",
    "hx_inf_hosp_infect"
  )
  ,.labelGroup = list(
    hx_comor_cvd ~ "Cardiovascular disease",
    hx_inf_hosp_infect ~ "Serious infections"
    
  )
  ,.typeGroup = list(
    c(hx_comor_cvd, hx_inf_hosp_infect) ~ "dichotomous"
  )
)


# Table 1.1 stacked list
`table1.1` <- list(
  "Sociodemographic characteristics" = `Sociodemographic characteristics`
  ,"Ethnicity" = `Ethnicity`
  ,"Additional Characteristics" = `Additional Characteristics`
  ,"Clinical Characteristics" = `Clinical Characteristics`
)



## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1.2 ######
### IBD Disease characteristics ####
`IBD Disease characteristics` = list(
  .variableGroup = c(
    "age_dx_ibd"
  )
  ,.labelGroup = list(
    age_dx_ibd ~ "Age at IBD Diagnosis"
  )
  ,.typeGroup = list(
    c(age_dx_ibd) ~ "continuous2"
  )
)

### Crohn's Disease characteristics ####
`Crohn's Disease characteristics` = list(
  .variableGroup = c(
    "hbi_score", 
    "hbi_score_cat"
  )
  ,.labelGroup = list(
    hbi_score ~ "Harvey Bradshaw Index Score", 
    hbi_score_cat ~ "Harvey Bradshaw Index Categorical"
  )
  ,.typeGroup = list(
    c(hbi_score) ~ "continuous2",
    c(hbi_score_cat) ~ "categorical"
  )
)


`Ulcerative Colitis Disease characteristics` = list(
  .variableGroup = c(
    "mayo_index_part",
    "mayo_index_part_score"
  )
  ,.labelGroup = list(
    mayo_index_part ~ "Partial Mayo Score",
    mayo_index_part_score ~ "Partial Mayo Score categorical"
  )
  ,.typeGroup = list(
    c(mayo_index_part) ~ "continuous2",
    c(mayo_index_part_score) ~ "categorical"
  )
)


`Treatment characteristics` = list(
  .variableGroup = c(
    "n_bio", 
    "pres_ist",
    "pres_pred",
    "pres_abx",
    "nsaid_use"
  ),
  .variableSubGroups = list(
    "Current use" = c("pres_ist", "pres_pred", "pres_abx")
  )
  ,.labelGroup = list(
    n_bio ~ "Previous Biologic Experience", 
    pres_ist ~ "Current NBSM Concomitant Medication",
    pres_pred ~ "Current Prednisone Use",
    pres_abx ~ "Current Antibiotics Users",
    nsaid_use ~ "NSAID Use"
  )
  ,.typeGroup = list(
    c(n_bio) ~ "continuous2",
    c(pres_ist, pres_pred, pres_abx) ~ "dichotomous",
    c(nsaid_use) ~ "categorical"
  )
)


# Table 1.2 stacked list
`table1.2` <- list(
  "IBD Disease characteristics" = `IBD Disease characteristics`
  ,"Crohn's Disease characteristics" = `Crohn's Disease characteristics`
  ,"Ulcerative Colitis Disease characteristics" = `Ulcerative Colitis Disease characteristics`
  ,"Treatment characteristics" = `Treatment characteristics`
)


## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1.3 ######
### PROMIS ####

`PROMIS` = list(
  .variableGroup = c(
    "promis_anx_tscore",
    "promis_dep_tscore"
  )
  ,.labelGroup = list(
    promis_anx_tscore ~ "Anxiety",
    promis_dep_tscore ~ "Depression"
  )
  ,.typeGroup = list(
    c(promis_anx_tscore, promis_dep_tscore)  ~ "continuous2"
  )
)


# Table 1.3 stacked list
`table1.3` <- list(
  "PROMIS" = `PROMIS`
)


# Stacked list for table1.1, table1.2, table1.3
fullVariableList <- list(
  "table1.1" = `table1.1`
  ,"table1.2" = `table1.2`
  ,"table1.3" = `table1.3`
)