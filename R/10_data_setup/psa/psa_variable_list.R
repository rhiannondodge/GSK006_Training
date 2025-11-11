if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_variable_list.R"))
#-----------------------------------------------------------
# Program: psa_variableList.R
# Author:  Melissa Eliot
# Date:    2024-07-12
# Purpose: Variables for PsA tables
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



demographics <- demographics <- c("age",
                                  "female_male",
                                  "race_white",
                                  "non_hispanic",
                                  "education_cat", # check attended or finished college
                                  "married",
                                  "insurance_private",
                                  "smoker3",
                                  "drink_bin",
                                  "bmi",
                                  "bmi_cat3")

related_conditions <- c( "ibd_any",
                         "crohns",
                         "colitis",
                         "uveitis"
)


cvd_vars <- c("hxmi",
              "hxacs",
              "hxchf", 
              "hxcor_art_dis",
              "hxrevasc",
              "hxven_arrhythm", 
              "hxcard_arrest",
              "hxunstab_ang", 
              "hxstroke",
              "hxtia",
              "hxpulm_emb",
              "hxpef_art_dis",
              "hxcarotid",
              "hxother_cv",
              "hxchf_nohosp",
              "hxoth_clot",
              # also the comors
              "comor_mi",
              "comor_acs",
              "comor_chf", 
              "comor_cor_art_dis",
              "comor_revasc",
              "comor_ven_arrhythm", 
              "comor_card_arrest",
              "comor_unstab_ang", 
              "comor_stroke",
              "comor_tia",
              "comor_pulm_emb",
              "comor_pef_art_dis",
              "comor_carotid",
              "comor_other_cv",
              "comor_chf_nohosp",
              "comor_oth_clot"
)


comor <- c("hxosteo",
           "hxcvd",
           "hxdiabetes",
           "hxdepression",
           "fibind",
           "hxhtn")

clin_feat <- c("duration_psa_spa_symptom",
               "duration_psa_spa_diagnosis"
)

disease <- c("cdapsa",
             "cdai",
             "mda_cat",
             "vlda_cat"
)

# check basdai questions
pros <- c("pt_pain",
          "basdai",
          "curr_employed",
          "wpai_gh1",
          "wpai_gh2",
          "wpai_gh3",
          "wpai_gh4"
)

table1_vars <- c(demographics,
                 comor,
                 related_conditions,
                 clin_feat,
                 disease,
                 pros)

## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##
## Table 1 ######
### Sociodemographic characteristics ####
`Sociodemographic characteristics` = list(
  .variableGroup = demographics,
  .labelGroup = list(
    age ~ "Age (years)",
    female_male ~ "Sex at birth (Female)",
    race_white ~ "Race (White)",
    non_hispanic ~ "Ethnicity (non-Hispanic)",
    education_cat ~ "Education (College/University or higher)",
    married ~ "Marital Status (Married)",
    insurance_private ~ "Insurance Type (Private)",
    smoker3 ~ "Smoking Status",
    drink_bin ~ "Alcohol Use \u22651 drink per week (Yes)",
    bmi ~ "BMI (kg/m\u00B2)",
    bmi_cat3 ~ "BMI category"
    
  )
  ,.typeGroup = list(
    age ~ "continuous2",
    female_male ~ "dichotomous",
    race_white ~ "dichotomous",
    non_hispanic ~ "dichotomous",
    education_cat ~ "dichotomous",
    married ~ "dichotomous",
    insurance_private ~ "dichotomous",
    smoker3 ~ "categorical",
    drink_bin ~ "dichotomous",
    bmi ~ "continuous2",
    bmi_cat3 ~ "categorical"
  )
  ,.dichotomousValueGroup = list(
    female_male ~ "1",
    race_white ~ "1",
    non_hispanic ~ "1",
    education_cat ~ "1",
    married ~ "1",
    insurance_private ~ "1",
    drink_bin ~ "1"
  )
)

# new: related conditions:
`Related Conditions` = list(
  .variableGroup = related_conditions,
  .labelGroup = list(
    ibd_any ~ "IBD",
    crohns ~ "Crohn's Disease",
    colitis ~ "Ulcerative Colitis",
    uveitis ~ "Uveitis"
    
  )
  ,.typeGroup = list(
    ibd_any ~ "dichotomous",
    crohns ~ "dichotomous",
    colitis ~ "dichotomous",
    uveitis ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(
    ibd_any ~ "1",
    crohns ~ "1",
    colitis ~ "1",
    uveitis ~ "1"
  )
)



### Comorbidities ####
`Comorbidities` = list(
  .variableGroup = comor,
  .labelGroup = list(
    hxosteo ~ "Osteoporosis",
    hxcvd ~ "CVD",
    hxdiabetes ~ "Diabetes",
    hxdepression ~ "Depression",
    fibind ~ "Fibromyalgia",
    hxhtn ~ "Hypertension"
    
  )
  ,.typeGroup = list(
    hxosteo ~ "dichotomous",
    hxcvd ~ "dichotomous",
    hxdiabetes ~ "dichotomous",
    hxdepression ~ "dichotomous",
    fibind ~ "dichotomous",
    hxhtn ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(
    hxosteo ~ "1",
    hxcvd ~ "1",
    hxdiabetes ~ "1",
    hxdepression ~ "1",
    fibind ~ "1",
    hxhtn ~ "1"
  )
)


`Clinical Features` = list(
  .variableGroup = clin_feat,
  .labelGroup = list(
    duration_psa_spa_symptom ~ "Years since PsA Symptom Onset",
    duration_psa_spa_diagnosis ~ "Years since PsA Diagnosis"
    
  )
  ,.typeGroup = list(
    duration_psa_spa_symptom ~ "continuous2",
    duration_psa_spa_diagnosis ~ "continuous2"
  )
)





`Calculated Disease Activity Measures` = list(
  .variableGroup = disease,
  .labelGroup = list(
    cdapsa ~ "cDAPSA",
    cdai ~ "Clinical Disease Activity Index (CDAI)",
    mda_cat ~ "Not in MDA",
    vlda_cat ~ "Not in VLDA"
    )
  ,.typeGroup = list(
    cdapsa ~ "continuous2",
    cdai ~ "continuous2",
    mda_cat ~ "dichotomous",
    vlda_cat ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(
    mda_cat ~ "0",
    vlda_cat ~ "0"
  )
)





`Patient-Reported Outcomes` = list(
  .variableGroup = pros,
  .labelGroup = list(
    pt_pain ~ "Patient-Reported Pain (VAS 0-100)",
    basdai ~ "BASDAI (0-10)",
    curr_employed ~ "WPAI; currently employed",
    wpai_gh1 ~ "Absenteeism, %",
    wpai_gh2 ~ "Presenteeism, %",
    wpai_gh3 ~ "Overall Work Impairment, %",
    wpai_gh4 ~ "Non-Work Activity Impairment, %" 
  )
  ,.typeGroup = list(
    pt_pain ~ "continuous2",
    basdai ~ "continuous2",
    curr_employed ~ "dichotomous",
    wpai_gh1 ~ "continuous2",
    wpai_gh2 ~ "continuous2",
    wpai_gh3 ~ "continuous2",
    wpai_gh4 ~ "continuous2" 
  )
  ,.dichotomousValueGroup = list(
    curr_employed ~ "1"
  )
)


# combine into table 1

`table1.1` <- list(
  "Sociodemographic characteristics" = `Sociodemographic characteristics`
  
)


`table1.2` <- list(
  "Related Conditions" = `Related Conditions`
  ,"Comorbidities" = `Comorbidities`
)


`table1.3` <- list(
  "Clinical Features" = `Clinical Features`
  ,"Calculated Disease Activity Measures" = `Calculated Disease Activity Measures`
  ,"Patient-Reported Outcomes" = `Patient-Reported Outcomes`
  
)
