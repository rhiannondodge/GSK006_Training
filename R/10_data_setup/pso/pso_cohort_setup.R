if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_cohort_setup.R"))
#-----------------------------------------------------------
# Program: pso_cohortSetup.R
# Author:  Sammi Kerti, Bryce Wiley
# Date:    2025-10-06
# Purpose: Cohort setup script for UCB 506 
# Creates: projectAnalyticDataset - A dataset in the format
#             to be analyzed
#-----------------------------------------------------------

#Read in the data
pso_vt <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder}exvisit_{dataset_date}.dta"))
pso_ex <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder}/exdrugexp_{dataset_date}.dta"))
pso_sub <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder}/exsubject_{dataset_date}.dta"))
pso_inst <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder}/exinstances_{dataset_date}.dta"))

pso_ex <- pso_ex %>%
  group_by(id, stdate, drugkey) %>%
  mutate(ind = 1,
         sum = cumsum(ind)) %>%
  filter(sum == 1) 


#BKZ init on or after 17OCT2023 at a US site at after enrollment
#First, grab unimputed dates
stdates <- pso_inst %>%
  filter(rectype == 1 & drugkey == "bimzelx" & init == 1) %>%
  select(id,
         drugkey, 
         dtsrtkey,
         drugdate,
         drug_dy,
         drug_mo,
         drug_yr,
         fulldate) 

rm(pso_inst)
#Code cohort 1 exclusions
cohort <- pso_ex %>%
  left_join(., pso_vt %>% select("id", "visitdate0", "region", "plaque_morphology"), by = c("id", "visitdate0")) %>%
  left_join(., stdates, by = c("id", "drugkey", "dtsrtkey")) %>%
  mutate(eligibletherapy = if_else(drugkey == "bimzelx" & init == 1 & stdate >= as.Date("2023-10-17") & region %in% c(1, 2, 3, 4), 1, 0, 0), 
         code111 = if_else(eligibletherapy != 1, 1, 0, 0), #Not an eligible therapy
         code204 = if_else(st != 1, 1, 0, 0), #Not a confirmed start
         code402 = if_else(is.na(drug_mo) | is.na(drug_yr), 1, 0, 0), #missing month or year in stdate (unimputed)
         daydiff = stdate-visitdate0,
         code602 = if_else(is.na(visitdate0) | daydiff > 42 | daydiff < 0, 1, 0, 0),# Check for BL
         code5001 = if_else(plaque_morphology == 1, 0, 1, 0)) %>%
  
  select(id,
         drugkey,
         stdate,
         discdate,
         visitdate0,
         contains("code")) 

#Code cohort2 exclusions (needs 6 month FU)
#Set standard 6m visit (keep this)
has6mo <- cohort %>%
  left_join(., pso_vt %>% select(id, visitdate, pasi, md_bsa, iga), by = "id", relationship = "many-to-many") %>%
  distinct() %>% 
  mutate(daydiff = visitdate - stdate) %>% #Anchor to stdate per SAP
  filter(daydiff >= 152 & daydiff <= 274) %>% #Eligible visits
  group_by(id, stdate, drugkey) %>% 
  mutate(ind = 1,
         sum = cumsum(ind),
         proxy6m = stdate + 183, #Midpoint of 6m visit range
         dist_6mABS = abs(visitdate-proxy6m), #Look to see visit closest to proxy 6m
         dist_6m = visitdate-proxy6m,
         min = min(dist_6mABS),
         select = if_else(dist_6mABS == min, 1, 0, 0), #selected visit
         discprior = if_else(discdate < visitdate, 1, 0, 0),
         visit_in_range = if_else(visitdate >= visitdate0 & visitdate <= discdate, 1, 0, 0),
         dist_disc = discdate - visitdate,
         mindiscdt = min(dist_disc)) %>%
  ungroup() %>%
  filter(dist_6mABS == min) %>% #Checked no equidistnat visits
  mutate(visitdate6 = visitdate) %>%
  select(id, stdate, visitdate0, visitdate6, discdate, discprior, drugkey) %>%
  distinct()

keep <- has6mo %>%
  filter(discprior == 0)

#Replace 6m visit if disc prior
replace <- has6mo %>%
  filter(discprior == 1) 

replace2 <- replace %>%
  left_join(., pso_vt %>% select(id, visitdate), by = "id", relationship = "many-to-many") %>%
  distinct() %>% 
  filter(visitdate <= discdate) %>%
  group_by(id, stdate, drugkey) %>% 
  mutate(visit_in_range = if_else(visitdate >= visitdate0 & visitdate <= discdate, 1, 0, 0),
         dist_disc = discdate - visitdate) %>%
  filter(visit_in_range == 1) %>%
  mutate(mindiscdt = min(dist_disc)) %>%
  ungroup() %>%
  filter(dist_disc == mindiscdt) %>% #Checked no equidistant visits
  mutate(visitdate6temp = visitdate) %>%
  select(id, stdate, visitdate0, visitdate6temp, drugkey, discdate) %>%
  distinct()

replace_final <- left_join(replace, replace2, by = c("id", "stdate", "drugkey", "visitdate0", "discdate")) 


has6mo_edit <- bind_rows(keep, replace_final) %>%
  mutate(visitdate6outcomes_dt= if_else(discprior == 1, visitdate6temp, visitdate6))


cohort <- cohort %>%
  left_join(., has6mo_edit, by = c("id", "stdate", "drugkey", "visitdate0", "discdate")) %>%
  mutate(code604 = if_else(is.na(visitdate6), 1, 0, 0)) 


# Pull in outcomes at visits
baseline <- pso_vt %>%
  mutate(pasi_bl = pasi,
         bsa_bl = md_bsa,
         iga_bl = iga,
         dlqi_bl = DLQI,
         dlqicat_bl = DLQIcat,
         fat_bl = pt_fatigues,
         pain_bl = pt_pain_skin,
         itch_bl = pt_itch,
         pasicat_bl = pasi_cat,
         bsacat_bl = bsa_cat,
         wpai_emp_bl = wpai_employed,
         wpai_present_bl = wpai_present,
         wpai_actimp_bl = wpai_actimp,
         wpai_absent_bl = wpai_absent,
         wpai_wrkimp_bl = wpai_wrkimp,
         visitdate0 = visitdate) %>%
  select(id,
         visitdate0,
         pasi_bl,
         bsa_bl,
         iga_bl,
         dlqi_bl:wpai_wrkimp_bl)

month6 <- pso_vt %>%
  select(id, visitdate, pasi, md_bsa, iga) %>%
  mutate(pasi_fu = pasi,
         bsa_fu = md_bsa,
         iga_fu = iga,
         visitdate6outcomes_dt = visitdate) %>%
  select(id,
         visitdate6outcomes_dt,
         pasi_fu,
         bsa_fu,
         iga_fu)

cohort2 <- cohort %>%
  left_join(., baseline, by = c("id", "visitdate0")) %>%
  left_join(., month6, by = c("id", "visitdate6outcomes_dt")) 


#Setup cohort flag vars
cohort_temp <- cohort2 %>%
  mutate(keepind_primary1_full = case_when(code111 == 1 ~ 111,
                                           code204 == 1 ~ 204,
                                           code402 == 1 ~ 402,
                                           code602 == 1 ~ 602,
                                           code5001 == 1 ~ 5001),
         keepind_primary1_full = if_else(is.na(keepind_primary1_full), 0, keepind_primary1_full),
         
         keepind_primary1_restricted = case_when(code111 == 1 ~ 111,
                                                 code204 == 1 ~ 204,
                                                 code402 == 1 ~ 402,
                                                 code602 == 1 ~ 602,
                                                 code5001 == 1 ~ 5001,
                                                 code604 == 1 ~ 604),
         
         keepind_primary1_restricted = if_else(is.na(keepind_primary1_restricted), 0, keepind_primary1_restricted)) %>%
  select(id, stdate, drugkey,visitdate0, discdate, visitdate6, visitdate6outcomes_dt, keepind_primary1_full, keepind_primary1_restricted, contains("_bl"), contains("_fu"))

#Counts for cohorts
table(cohort_temp$keepind_primary1_full)
table(cohort_temp$keepind_primary1_restricted)


# Backfill missing
cohort_temp2 <- cohort_temp %>%
  mutate(needsfix = if_else((is.na(pasi_fu) | is.na(bsa_fu) | is.na(iga_fu)) & !is.na(visitdate6), 1, 0, 0))

cohort_nofix <- cohort_temp2 %>% filter(needsfix == 0)

cohort_fix <- cohort_temp2 %>% 
  filter(needsfix == 1)

#Switch wide to long for multiple endpoints (mixed missingness)
cohort_fix2 <- cohort_fix %>%
  pivot_longer(cols = c(pasi_fu, bsa_fu, iga_fu),
               names_to = "param",
               values_to = "value")

long_vt <- pso_vt %>% 
  mutate(pasi_fu = pasi,
         bsa_fu = md_bsa,
         iga_fu = iga) %>%
  select(id, visitdate, pasi_fu, bsa_fu, iga_fu) %>% 
  pivot_longer(cols = c(pasi_fu, bsa_fu, iga_fu),
               names_to = "param",
               values_to = "value")

cohort_fix3 <- cohort_fix2 %>%
  left_join(., long_vt, by = c("id", "param"), relationship = "many-to-many") %>%
  distinct() %>% 
  mutate(daydiff = visitdate - stdate) %>% #Anchor to stdate per SAP
  filter(daydiff >= 152 & daydiff <= 274) %>% #Eligible visits
  filter(!is.na(value.y) & visitdate > visitdate6 & (visitdate <= discdate | is.na(discdate))) #Stop process here - no visits qualify for replacement - revert to cohort_temp

cohort_final <- cohort_temp %>%
  select(id, stdate, drugkey, visitdate0, visitdate6, pasi_bl, pasi_fu, bsa_bl, bsa_fu, iga_bl, iga_fu, contains("_bl"), keepind_primary1_full, keepind_primary1_restricted)

#Additional changes to get full analytic set
#Subset needed variables
analytic <- cohort_final %>%
  filter(keepind_primary1_full == 0) %>%
  left_join(pso_vt %>% 
              select(id, 
                     visitdate0, 
                     age,
                     insurance_private,
                     insurance_medicaid,
                     insurance_medicare,
                     insurance_none,
                     work_status,
                     region,
                     smoker3,
                     shx_drink,
                     bmi,
                     bmi_cat3,
                     weight_kg,
                     psa_curr_past,
                     hx_comor_cancer,
                     hx_comor_cancer_lymphoma,
                     hx_comor_cancer_lung,
                     hx_comor_cancer_breast,
                     hx_comor_cancer_skinbasal,
                     hx_comor_cancer_skinsqua,
                     hx_comor_cancer_melanoma,
                     hx_comor_cancer_other,
                     hx_infany, 
                     hx_comor_cvd_revasc,
                     hx_comor_cvd_venarrhythm,
                     hx_comor_cvd_cardarrest,
                     hx_comor_cvd_chf,
                     hx_comor_cvd_mi,
                     hx_comor_cvd_unstabang,
                     hx_comor_cvd_corartdis,
                     hx_comor_cvd_acs,
                     hx_comor_cvd_stroke,
                     hx_comor_cvd_tia,
                     hx_comor_cvd_periphartdis,
                     hx_comor_periph_vas_dis,
                     hx_comor_htn,
                     hx_comor_hld,
                     hx_comor_diabetes,
                     hx_comor_copd,
                     hx_comor_gi_perf,
                     hx_comor_pep_ulcer,
                     hx_comor_ibd_crohns,
                     hx_comor_ibd_ulcolitis,
                     hx_comor_ibd_iibd,
                     hx_comor_gastro_other,
                     hx_comor_depression,
                     hx_comor_anxiety,
                     pso_duration,
                     plaque_morphology,
                     guttate_morphology,
                     erythro_morphology,
                     pust0_morphology,
                     pust1_morphology,
                     inv_morphology,
                     scalp_morphology,
                     nail_morphology,
                     palmpl_morphology,
                     genital_morphology,
                     psa_duration, 
                     curr_apremilast,
                     curr_acitretin,
                     curr_cyclos,
                     curr_mtx,
                     phototherapy,
                     topical,
                     hx_comor_hepatic_wbiop,
                     hx_comor_hepatic_nobiop,
                     pso_duration),
            by = c("id", "visitdate0"))


analytic<- analytic %>%
  left_join(., pso_sub %>% 
              select(id,
                     female_male, 
                     race_cat4,  
                     hispanic,
                     college),
            by = "id")

analytic<- analytic %>%
  left_join(., pso_ex %>% 
              select(id,
                     stdate,
                     drugkey,
                     bionaive,
                     biocount,
                     nbcount,
                     nbnaive),
            by = c("id", "stdate", "drugkey"))            

#Lists
vars_bin <- c("insurance_private",
              "insurance_medicare_medicaid",
              "insurance_none",
              "psa_curr_past",
              "hx_comor_cancer",
              "hx_infany", 
              "hc_comor_cvd2",
              "hx_cvd",
              "hx_comor_cvd_chf",
              "hx_comor_cvd_mi",
              "hx_comor_cvd_unstabang",
              "hx_comor_cvd_corartdis",
              "hx_comor_cvd_acs",
              "hx_comor_cvd_stroke",
              "hx_comor_cvd_tia",
              "hx_comor_cvd_periphartdis",
              "hx_comor_periph_vas_dis",
              "hx_comor_htn",
              "hx_comor_hld",
              "hx_comor_gi_perf",
              "hx_comor_pep_ulcer",
              "hx_comor_ibd_crohns",
              "hx_comor_ibd_ulcolitis",
              "hx_comor_ibd_iibd_oth",
              "hx_comor_depression",
              "hx_comor_anxiety",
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
              "solid",
              "concom",
              "pasi75",
              "pasi90",
              "pasi100",
              "pasi0",
              "pasi0_v2",
              "hx_cvd",
              "iga01")

vars_num <- c("age",
              "pso_duration",
              "psa_duration",
              "wpai_absent_bl",
              "wpai_actimp_bl",
              "wpai_present_bl",
              "wpai_wrkimp_bl",
              "pasi_bl",
              "bsa_bl",
              "iga_bl",
              "pasi_fu",
              "bsa_fu",
              "iga_fu",
              "num_comor"
)

vars_hx <- c( "solid",
              "hx_infany", 
              "hx_comor_cvd_chf",
              "hx_comor_cvd_mi",
              "hx_comor_cvd_unstabang",
              "hx_comor_cvd_corartdis",
              "hx_comor_cvd_acs",
              "hx_cvd",
              "hx_comor_cvd_periphartdis",
              "hx_comor_periph_vas_dis",
              "hx_comor_htn",
              "hx_comor_hld",
              "hx_comor_gi_perf",
              "hx_comor_pep_ulcer",
              "hx_comor_ibd_crohns",
              "hx_comor_ibd_ulcolitis",
              "hx_comor_ibd_iibd_oth",
              "hx_comor_depression",
              "hx_comor_anxiety",
              "hx_comor_diabetes")


#Manipulate vars as needed
projectAnalyticDataset <- analytic %>%
  mutate(myoi = if_else(hx_comor_cvd_mi == 1, 1, 0, 0),
         chf = if_else(hx_comor_cvd_chf == 1, 1, 0, 0),
         pvd = if_else(hx_comor_periph_vas_dis == 1, 1, 0, 0),
         cvd = if_else(hx_comor_cvd_stroke == 1 | hx_comor_cvd_tia == 1, 1, 0, 0),
         copd = if_else(hx_comor_copd == 1, 1, 0, 0),
         pepticwhx = if_else(hx_comor_pep_ulcer == 1, 1, 0, 0),
         dm = if_else(hx_comor_diabetes == 1, 1, 0, 0),
         lymph = if_else(hx_comor_cancer_lymphoma == 1, 1, 0, 0),
         solid = if_else(hx_comor_cancer_lung==1 | hx_comor_cancer_breast==1 | hx_comor_cancer_melanoma==1 | hx_comor_cancer_other==1, 1, 0, 0),
         liver = if_else(hx_comor_hepatic_wbiop == 1 | hx_comor_hepatic_nobiop == 1, 1, 0, 0),
         
         num_comor = myoi + chf + pvd + cvd + copd + pepticwhx + dm + lymph + solid + liver,
         
         
         
         num_comor_cat = if_else(num_comor >= 2, 2, num_comor),
         
         num_comor_cat = factor(num_comor_cat,
                                levels = c(0:2),
                                labels = c("0",
                                           "1",
                                           "2+")),
         
         biocount = if_else(biocount >= 2, 2, biocount),
         
         biocount = factor(biocount,
                           levels = c(0:2),
                           labels = c("0",
                                      "1",
                                      "2+")),
         
         nbcount = if_else(nbcount >= 2, 2, nbcount),
         
         nbcount = factor(nbcount,
                          levels = c(0:2),
                          labels = c("0",
                                     "1",
                                     "2+")),
         
         
         concom = if_else(curr_acitretin == 1 | curr_cyclos == 1 | curr_mtx == 1 | curr_apremilast == 1, 1, 0),
         
         shx_drink = case_when(shx_drink == 0 ~ 0,
                               shx_drink >=1 & shx_drink <= 3 ~ 1,
                               shx_drink > 3 ~ 2),
         shx_drink = factor(shx_drink,
                            levels = c(0:2),
                            labels = c("None/occasional",
                                       "<1 drink per day",
                                       "\U2265 1 drink per day")),
         
         hx_cvd = if_else(hx_comor_cvd_stroke == 1 | hx_comor_cvd_tia == 1, 1, 0, 0),
         
         hc_comor_cvd2 = if_else(hx_comor_cvd_revasc == 1 |
                                   hx_comor_cvd_venarrhythm == 1 | 
                                   hx_comor_cvd_cardarrest == 1 | 
                                   hx_comor_cvd_mi == 1 |
                                   hx_comor_cvd_acs == 1 |
                                   hx_comor_cvd_unstabang == 1 |
                                   hx_comor_cvd_corartdis == 1 |
                                   hx_comor_cvd_chf == 1 |
                                   hx_comor_periph_vas_dis == 1 |
                                   hx_comor_cvd_periphartdis == 1, 1, 0, 0),
         
         hx_comor_ibd_iibd_oth = if_else(hx_comor_ibd_iibd == 1 | hx_comor_gastro_other == 1, 1, 0),
         
         pasi_diff_pct = (1-(pasi_fu/pasi_bl))*100,
         
         pasi75  = case_when(
           pasi_diff_pct <  75 & !is.na(pasi_diff_pct) & pasi_bl != 0 ~ 0,
           pasi_diff_pct >= 75 & !is.na(pasi_diff_pct) & pasi_bl != 0  ~ 1
         ), 
         
         pasi90  = case_when(
           pasi_diff_pct <  90  & !is.na(pasi_diff_pct) & pasi_bl != 0  ~ 0,
           pasi_diff_pct >= 90  & !is.na(pasi_diff_pct) & pasi_bl != 0  ~ 1
         ),
         
         pasi100  = if_else(pasi_fu == 0, 1, 0),
         pasi0  = case_when(pasi_fu == 0 & pasi_bl == 0 ~ 1,
                            !is.na(pasi_fu) & (pasi_fu > 0 | pasi_bl > 0) ~ 0),
         pasi0_v2  = case_when(pasi_fu == 0 &  pasi_bl > 0 ~ 1,
                               pasi_fu != 0  & !is.na(pasi_fu) & !is.na(pasi_bl) &  pasi_bl > 0 ~ 0),
         pasi_chg = pasi_fu - pasi_bl,
         
         bsa_chg = bsa_fu - bsa_bl,
         
         iga_chg = iga_fu - iga_bl,
         
         iga01 = case_when(iga_bl %in% c(0,1) & iga_fu %in% c(0,1) ~ 1,
                           (!iga_bl %in% c(0,1) | !iga_fu %in% c(0,1)) & !is.na(iga_fu) ~ 0),
         
         insurance_medicare_medicaid = if_else(insurance_medicare == 1 | insurance_medicaid == 1, 1, 0),
         
         pso_duration_cat = case_when(pso_duration >= 0 & pso_duration <5 ~ 1,
                                      pso_duration >= 5 & pso_duration <10 ~ 2,
                                      pso_duration >= 10 & pso_duration <15 ~ 3,
                                      pso_duration >= 15 & pso_duration <20 ~ 4,
                                      pso_duration >= 20 ~ 5),
         pso_duration_cat = factor(pso_duration_cat,
                                   levels = c(1:5),
                                   labels = c("[0,5)",
                                              "[5,10)",
                                              "[10,15)",
                                              "[15,20)",
                                              ">=20")),
         weight_kg = if_else(weight_kg >120, 1, 0),
         
         weight_kg = factor(weight_kg,
                            levels = c(0,1),
                            labels = c("Weight <= 120kg",
                                       "Weight > 120kg")),
         
         work_status = if_else(work_status == 1, 1, 0),
         
         work_status = factor(work_status,
                              levels = c(0,1),
                              labels = c("Other",
                                         "Full-time")),
         
         
         
         
         by_var = case_when(keepind_primary1_restricted == 604 ~ "Initiators without 6-month follow-up",
                            keepind_primary1_restricted == 0 ~ "Initiators with 6-month follow-up"
         )
         
         
         
         
         
         
         
         
         
  )  %>%
  
  mutate_at(.vars = vars(c(all_of(vars_num))),
            .funs = list(~as.numeric(.))) %>%
  mutate_at(.vars = vars(c(all_of(vars_hx))),
            .funs = list(~if_else(is.na(.), 0, .))) %>%
  
  mutate_at(.vars = vars(c(vars_bin)),
            .funs = list(~factor(., levels = 0:1, labels = c("No", "Yes")))) %>%
  haven::zap_missing() %>%
  haven::as_factor() %>%
  mutate_if(is.factor, ~forcats::fct_drop(.)) %>%
  
  
  #Reorder Factors
  mutate(race_cat4 = factor(race_cat4,
                            levels = c("White",
                                       "Black/African American",
                                       "Asian",
                                       "Other")),
         
         
         
         
         
         
         smoker3 = factor(smoker3,
                          levels = c("Former smoker",
                                     "Current smoker",
                                     "Never")),
         shx_drink = factor(shx_drink,
                            levels = c("<1 drink per day",
                                       "\U2265 1 drink per day",
                                       "None/occasional")),
         
         biocount = factor(biocount,
                           levels = c("0",
                                      "1",
                                      "2+")),
         
         iga_cat = factor(iga_bl),
         
         hx_comor_gi_perf = forcats::fct_expand(hx_comor_gi_perf, "Yes", "No"),
         hx_comor_ibd_crohns = forcats::fct_expand(hx_comor_ibd_crohns, "Yes", "No"),
         hx_comor_ibd_ulcolitis = forcats::fct_expand(hx_comor_ibd_ulcolitis, "Yes", "No"),
         plaque_morphology = forcats::fct_expand(plaque_morphology, "Yes", "No")
         
  )



#Save analytic file
saveRDS(projectAnalyticDataset, file = glue("{project_data_folder}/projectAnalyticDataset.Rds"))    
