if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_variable_list.R"))
## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ## -- ##

# pso_variable_list.R: create lists for tables 1 and 2

## Table 1 ######
### Sociodemographic characteristics ####
`Demographics/socioeconomic characteristics` = list(
  # table 1 list for gtsummary
  .variableSubgroups = list("Health insurence type" = c("insurance_private", "insurance_medicare_medicaid", "insurance_none"),
                            "Ethnicity" = c("hispanic")
  )
  ,.variableGroup = c("age"
                      ,"female_male"
                      ,"race_cat4"
                      ,"hispanic"
                      ,"insurance_private"
                      ,"insurance_medicare_medicaid"
                      ,"insurance_none"
                      ,"college"
                      ,"work_status"
                      ,"region"
                      
                      
  )
  ,.labelGroup = list(age ~ "Age (years)"
                      ,female_male ~ "Sex"
                      ,race_cat4 ~ "Race"
                      ,hispanic ~ "Hispanic ethnicity"
                      ,insurance_private ~ "Private"
                      ,insurance_medicare_medicaid ~ "Medicare or Medicaid"
                      ,insurance_none ~ "None"
                      ,college = "Educational attainment (college graduate or higher"
                      ,region ~ "Provider geographic region"
                      ,work_status ~ "Work status")
  
  ,.typeGroup = list(
    c(race_cat4,
      work_status) ~ "categorical"
    
    ,c(age) ~ "continuous2"
    
    ,c(insurance_private, 
       insurance_medicare_medicaid, 
       insurance_none,
       college,
       hispanic
    ) ~ "dichotomous")
  
  ,.dichotomousValueGroup = list(
    insurance_private ~ "Yes"
    ,insurance_medicare_medicaid ~ "Yes"
    ,insurance_none ~ "Yes"
    , college ~ "College graduate or higher"
    ,hispanic ~ "Yes"
    
    
    
  ))

### Health characteristics ####
`Health characteristics` = list(
  .variableGroup = c("smoker3"
                     ,"shx_drink"
                     ,"bmi"
                     ,"bmi_cat3"
                     ,"weight_kg"
                     
  )
  ,.labelGroup = list(bmi ~ "BMI kg/m\U00B2",
                      bmi_cat3 ~ "BMI category",
                      smoker3 ~ "Smoking history",
                      shx_drink ~ "Alcohol use",
                      weight_kg ~ "Weight > 120kg")
  ,.typeGroup = list(
    c(bmi_cat3
      ,smoker3
      ,shx_drink) ~ "categorical"
    ,c(bmi) ~ "continuous2"
    ,c(weight_kg) ~ "dichotomous"
  )
  ,.dichotomousValueGroup = list(weight_kg ~ "Weight > 120kg")
)


### History of comorbidities ####
`History of comorbidities` = list(
  .variableGroup = c("solid",
                     "hx_infany", 
                     "hc_comor_cvd2",
                     "hx_cvd",
                     "hx_comor_htn",
                     "hx_comor_hld",
                     "hx_comor_diabetes",
                     "hx_comor_gi_perf",
                     "hx_comor_pep_ulcer",
                     "hx_comor_ibd_crohns",
                     "hx_comor_ibd_ulcolitis",
                     "hx_comor_ibd_iibd_oth",
                     "hx_comor_depression",
                     "hx_comor_anxiety",
                     "num_comor",
                     "num_comor_cat"
                     
                     
  )
  
  ,.typeGroup = list(c(solid,
                       hx_infany, 
                       hc_comor_cvd2,
                       hx_cvd,
                       hx_comor_htn,
                       hx_comor_hld,
                       hx_comor_diabetes,
                       hx_comor_gi_perf,
                       hx_comor_pep_ulcer,
                       hx_comor_ibd_crohns,
                       hx_comor_ibd_ulcolitis,
                       hx_comor_ibd_iibd_oth,
                       hx_comor_depression,
                       hx_comor_anxiety) ~ "dichotomous"
                     
                     ,c(num_comor) ~ "continuous2"
                     
                     
  )
  ,.dichotomousValueGroup = list(
    solid ~ "Yes",
    hx_infany ~ "Yes", 
    hc_comor_cvd2 ~ "Yes",
    hx_cvd ~ "Yes",
    hx_comor_diabetes ~ "Yes",
    hx_comor_htn ~ "Yes",
    hx_comor_hld ~ "Yes",
    hx_comor_gi_perf ~ "Yes",
    hx_comor_pep_ulcer ~ "Yes",
    hx_comor_ibd_crohns ~ "Yes",
    hx_comor_ibd_ulcolitis ~ "Yes",
    hx_comor_ibd_iibd_oth ~ "Yes",
    hx_comor_depression ~ "Yes",
    hx_comor_anxiety  ~ "Yes"
    
  )
  
  ,.labelGroup = list(
    
    solid = "Cancer/malignancy event",
    hx_infany = "Infection",
    hc_comor_cvd2 = "Cardiovascular disease",
    hx_cvd = "Cerebrovascular disease",
    hx_comor_htn = "Hypertension",
    hx_comor_hld = "Hyperlipidemia",
    hx_comor_diabetes = "Diabetes mellitus",
    hx_comor_gi_perf = "GI perforation",
    hx_comor_pep_ulcer = "Peptic ulcer",
    hx_comor_ibd_crohns = "Chron's disease",
    hx_comor_ibd_ulcolitis = "Ulceratice Colitis",
    hx_comor_ibd_iibd_oth = "Indeterminate IBD and other GI disorders",
    hx_comor_depression = "Depression",
    hx_comor_anxiety = "Anxiety",
    num_comor = "Number of comorbidities",
    num_comor_cat = "Number of comorbidities, categorical"
    
  )
)

### Disease Characteristics ####
`Disease Characteristics` = list(
  .variableSubgroups = list("Psoriasis morphology" = c("plaque_morphology",
                                                       "guttate_morphology",
                                                       "erythro_morphology",
                                                       "pust0_morphology",
                                                       "pust1_morphology",
                                                       "inv_morphology"),
                            "Involvement of difficult-to-treat areas " = c("scalp_morphology",
                                                                           "nail_morphology",
                                                                           "palmpl_morphology",
                                                                           "genital_morphology")
  )
  ,.variableGroup = c("pso_duration",
                      "pso_duration_cat",
                      "plaque_morphology",
                      "guttate_morphology",
                      "erythro_morphology",
                      "pust0_morphology",
                      "pust1_morphology",
                      "inv_morphology",
                      "scalp_morphology",
                      "nail_morphology",
                      "palmpl_morphology",
                      "genital_morphology",
                      "psa_curr_past",
                      "psa_duration"
                      
                      
  )
  
  ,.typeGroup = list(c(plaque_morphology,
                       guttate_morphology,
                       erythro_morphology,
                       pust0_morphology,
                       pust1_morphology,
                       inv_morphology,
                       scalp_morphology,
                       nail_morphology,
                       palmpl_morphology,
                       genital_morphology,
                       psa_curr_past
  ) ~ "dichotomous"
  
  ,c(pso_duration,
     psa_duration) ~ "continuous2"
  
  ,c(pso_duration_cat) ~ "categorical")
  
  ,.dichotomousValueGroup = list(plaque_morphology ~ "Yes",
                                 guttate_morphology ~ "Yes",
                                 erythro_morphology ~ "Yes",
                                 pust0_morphology ~ "Yes",
                                 pust1_morphology ~ "Yes",
                                 inv_morphology ~ "Yes",
                                 scalp_morphology ~ "Yes",
                                 nail_morphology ~ "Yes",
                                 palmpl_morphology ~ "Yes",
                                 genital_morphology ~ "Yes",
                                 psa_curr_past ~ "Yes"
                                 
                                 
  )
  ,.labelGroup = list(
    pso_duration ~ "Psoriasis disease duration since diagnosis (years)",
    pso_duration_cat ~ "Psoriasis disease duration since diagnosis (years)",
    psa_duration ~ "PsA duration (years)",
    plaque_morphology = "Plaque",
    guttate_morphology = "Guttate",
    erythro_morphology = "Erythrodermic",
    pust0_morphology = "Pustular (localized)",
    pust1_morphology = "Pustular (generalized)",
    inv_morphology = "Inverse/intertriginous",
    scalp_morphology = "Scalp",
    nail_morphology = "Nail",
    palmpl_morphology = "Palmoplantar",
    genital_morphology = "Genital",
    psa_curr_past ~ "PsA dermatologist‐identified"
  )
  
  
  
)

### Disease Activity ####
`Disease Activity` = list(
  .variableGroup = c("pasi_bl",
                     "pasicat_bl",
                     "bsa_bl",
                     "bsacat_bl",
                     "iga_bl",
                     "iga_cat"
                     
  )
  
  ,.typeGroup = list(c(pasicat_bl,
                       bsacat_bl,
                       iga_cat) ~ "categorical",
                     c(pasi_bl,
                       bsa_bl,
                       iga_bl) ~ "continuous2")
  
  
  
  
  ,.labelGroup = list(
    pasi_bl ~ "PASI (Score: 0–72)",
    pasicat_bl ~"PASI categorical",
    bsa_bl ~"BSA (% involvement)",
    bsacat_bl ~"BSA Categorical",
    iga_bl ~"IGA (0-4)",
    iga_cat ~ "IGA categroical"
    
    
  )
  
  
  
)



### Treatment Characteristics ####
`Treatment Characteristics` = list(
  .variableGroup = c("bionaive",
                     "biocount",
                     "nbnaive",
                     "nbcount",
                     "concom",
                     "topical",
                     "phototherapy"
                     
  )
  
  ,.typeGroup = list(c(bionaive,
                       nbnaive,
                       concom,
                       topical,
                       phototherapy) ~ "dichotomous"
                     
                     
                     ,c(
                       biocount,
                       nbcount) ~ "categorical")
  
  ,.dichotomousValueGroup = list(
    bionaive ~ "Yes",
    nbnaive ~ "Yes",
    concom ~ "Yes",
    topical ~ "Yes",
    phototherapy ~ "Yes"
    
    
  )
  ,.labelGroup = list(
    bionaive ~"Biologic-experienced at initiation of BKZ",
    biocount ~"Number of prior biologics",
    nbnaive ~"Nonbiologic systemic-experienced at initiation of BKZ",
    nbcount ~"Number of prior nonbiologics",
    concom ~"Concomitant use of nonbiologic systemic therapy at initiation of BKZ",
    topical ~"Concomitant use of topical therapy at initiation of BKZ",
    phototherapy ~"Concomitant use of phototherapy at initiation of BKZ"
    
  )
  
  
  
)

### General ####
`General` = list(
  .variableSubgroups = list("WPAI summary scores " = c("wpai_emp_bl",
                                                       "wpai_present_bl",
                                                       "wpai_actimp_bl",
                                                       "wpai_absent_bl",
                                                       "wpai_wrkimp_bl")
  )
  ,.variableGroup = c("dlqi_bl",
                      "dlqicat_bl",
                      "itch_bl",
                      "fat_bl",
                      "pain_bl",
                      "wpai_emp_bl",
                      "wpai_present_bl",
                      "wpai_actimp_bl",
                      "wpai_absent_bl",
                      "wpai_wrkimp_bl" 
                      
                      
                      
  )
  
  ,.typeGroup = list(c(wpai_emp_bl) ~ "dichotomous"
                     
                     
                     ,c(dlqicat_bl) ~ "categorical"
                     
                     ,c(dlqi_bl,
                        itch_bl,
                        fat_bl,
                        pain_bl,
                        wpai_present_bl,
                        wpai_actimp_bl,
                        wpai_absent_bl,
                        wpai_wrkimp_bl) ~ "continuous2")
  
  ,.dichotomousValueGroup = list(
    wpai_emp_bl ~ "Yes"
    
    
  )
  ,.labelGroup = list(
    dlqi_bl ~ "DLQI (Score: 0–30)",
    dlqicat_bl ~ "DLQI: Effect on life",
    itch_bl ~ "Patient itch assessment (VAS: 0–100)",
    fat_bl ~ "Patient fatigue assessment (VAS: 0–100)",
    pain_bl ~ "Patient skin pain assessment (VAS: 0–100)",
    wpai_emp_bl ~ "Currently employed"
    
    
  )
  
  
  
)

### Outcomes ####
`Outcomes` = list(
  
  .variableGroup = c("pasi75",
                     "pasi90",
                     "pasi100"
                     
                     
                     
  )
  
  ,.typeGroup = list(c(pasi75,
                       pasi90,
                       pasi100) ~ "dichotomous")
  
  ,.dichotomousValueGroup = list(
    pasi75 ~ "Yes",
    pasi90 ~ "Yes",
    pasi100 ~ "Yes"
    
    
  )
  ,.labelGroup = list(
    pasi75 ~ "PASI75 response",
    pasi90 ~ "PASI90 response",
    pasi100 ~ "PASI100 response"
  )
  
  
  
)

### Outcomes ####
`Outcomes2` = list(
  
  .variableGroup = c("pasi_bl",
                     "bsa_bl",
                     "iga_bl"
                     
                     
                     
  )
  
  ,.typeGroup = list(c(pasi_bl,
                       bsa_bl,
                       iga_bl) ~ "continuous2")
  
  
  ,.labelGroup = list(
    pasi_bl ~ "PASI (range (0-72)",
    bsa_bl ~ "BSA ((range: 0%-100%)",
    iga_bl ~ "IGA (range: 0-5)"
  )
  
  
  
)


### Outcomes ####
`Outcomes3` = list(
  
  .variableGroup = c("pasi_fu",
                     "bsa_fu",
                     "iga_fu"
                     
                     
                     
  )
  
  ,.typeGroup = list(c(pasi_fu,
                       bsa_fu,
                       iga_fu) ~ "continuous2")
  
  
  ,.labelGroup = list(
    pasi_fu ~ "PASI (range (0-72)",
    bsa_fu ~ "BSA ((range: 0%-100%)",
    iga_fu ~ "IGA (range: 0-5)"
  )
  
  
  
)


### Outcomes ####
`Outcomes4` = list(
  
  .variableGroup = c("pasi_chg",
                     "bsa_chg",
                     "iga_chg"
                     
                     
                     
  )
  
  ,.typeGroup = list(c(pasi_chg,
                       bsa_chg,
                       iga_chg) ~ "continuous2")
  
  
  ,.labelGroup = list(
    pasi_chg ~ "PASI (range (0-72)",
    bsa_chg ~ "BSA ((range: 0%-100%)",
    iga_chg ~ "IGA (range: 0-5)"
  )
  
  
  
)

`Outcomes5` = list(
  
  .variableGroup = c("pasi0",
                     "pasi0_v2",
                     "iga01"
                     
                     
                     
  )
  
  ,.typeGroup = list(c("pasi0",
                       "pasi0_v2",
                       "iga01") ~ "dichotomous")
  
  
  ,.labelGroup = list(
    pasi0 ~ "PASI 0",
    pasi0_v2 ~ "PSAI 0 restricted to PASI >0 at baseline",
    iga01 ~ "Achieved IGA 0 or 1 (clear/almost clear),"
  )
  
  
  
)



# Table 1.1 stacked list
table1.1 <- list(
  "Socioeconomic characteristics" = `Demographics/socioeconomic characteristics`
  ,"Health behaviors and characteristics" = `Health characteristics`
  ,"History of comorbidities" = `History of comorbidities`
)


# Table 1.2 stacked list
table1.2 <- list(
  "Psoriasis disease characteristics" = `Disease Characteristics`
  ,"Psoriasis disease severity measures" = `Disease Activity`
)

# Table 1.3 stacked list
 table1.3 <- list(
   "Psoriasis treatment characteristics" = `Treatment Characteristics`
 )

