if(debug_print) print(glue::glue("Enter: /R/10_data_setup/{registry_abbreviation}/{registry_abbreviation}_cohort_setup.R"))
#-----------------------------------------------------------
# Program: psa_cohortSetup.R
# Author:  Melissa Eliot
# Date:    2025-11-05
# Purpose: Create cohort for PsA
#-----------------------------------------------------------

# use re-write data

dat_visits <- read_rds(glue("{registry_analysis_dataset_folder}/psa_visits_{dataset_date}.rds")) %>% 
  haven::zap_label() %>% 
  haven::zap_labels() %>% 
  arrange(subjectid, indexn) %>% 
  # define a last encounter date to help calculate drug duration in the next step
  mutate(
    lastenc_date = if_else(lastencounter == 1, visitdate, NA_Date_, NA_Date_)) %>% 
  group_by(subjectid) %>% 
  # fill the lastencounter date to all visits to use later
  fill(lastenc_date, .direction = "up") %>% 
  fill(race_white, .direction = "updown") %>%
  fill(md_psoriasis, .direction = "down") %>% 
  fill(ever_psoriasis, .direction = "down") %>% 
  fill(asas_uveitis, .direction = "down") %>% 
  fill(clin_feat_uveitis, .direction = "down") %>% 
  fill(comor_anxiety, .direction = "down") %>% 
  fill(clin_feat_none, .direction = "down") %>% 
  fill(clin_feat_crohn, .direction = "down") %>% 
  fill(clin_feat_colitis, .direction = "down") %>% 
  fill(clin_feat_osteo, .direction = "down") %>% 
  fill(clin_feat_pos_ibd, .direction = "down") %>% 
  fill(clin_feat_other_ibd, .direction = "down") %>% 
  fill(clin_feat_psoriasis, .direction = "down") %>% 
  # comorbidities - can fill down 
  fill(comor_mi, .direction = "down") %>% 
  fill(comor_acs, .direction = "down") %>% 
  fill(comor_chf, .direction = "down") %>% 
  fill(comor_revasc, .direction = "down") %>% 
  fill(comor_ven_arrhythm, .direction = "down") %>% 
  fill(comor_card_arrest, .direction = "down") %>% 
  fill(comor_unstab_ang, .direction = "down") %>% 
  fill(comor_stroke, .direction = "down") %>% 
  fill(comor_tia, .direction = "down") %>% 
  fill(comor_pulm_emb, .direction = "down") %>% 
  fill(comor_cor_art_dis, .direction = "down") %>% 
  fill(comor_carotid, .direction = "down") %>% 
  fill(comor_other_cv, .direction = "down") %>% 
  fill(comor_chf_nohosp, .direction = "down") %>% 
  fill(comor_oth_clot, .direction = "down") %>% 
  fill(comor_pef_art_dis, .direction = "down") %>% 
  fill(caspar_cur_pso, .direction = "down") %>% 
  fill(md_psoriasis, .direction = "down") %>% 
  fill(caspar_hx_pso, .direction = "down") %>% 
  fill(med_probs_psoriasis, .direction = "down") %>% 
  fill(clin_feat_psoriasis, .direction = "down") %>% 
  
  mutate(across(c(ever_psoriasis, caspar_cur_pso, md_psoriasis, caspar_hx_pso, med_probs_psoriasis, clin_feat_psoriasis), cummax)) %>%
  ungroup() %>% 
  mutate(non_hispanic = if_else(hispanic == 0, 1, 0, NA_real_),
         smoker3 = factor(smoker3, levels = c(0,1,2),labels=c("Never","Former","Current")),
         drinks_per_wk = case_when(drink_times_dmy == 1 ~ drink_times*7,
                                   drink_times_dmy == 2 ~ drink_times,
                                   drink_times_dmy == 3 ~ drink_times/4,
                                   drink_times_dmy == 4 ~ drink_times/52,
                                   (drinker == 0 | drink_none == 1) ~ 0,
                                   TRUE ~ NA_real_),
         drink_bin = if_else(drinks_per_wk >= 1, 1, 0, NA_real_),
         bmi_cat3 = factor(bmi_cat3, levels = c(0,1,2),labels = c("Normal/underweight (BMI < 25)",
                                                                  "Overweight (25 \u2264 BMI < 30)",
                                                                  "Obese (30 \u2264 BMI)")),
         education_cat = attended_college,
         clin_feat_crohn = replace_na(clin_feat_crohn, 0),
         clin_feat_colitis = replace_na(clin_feat_colitis, 0),
         clin_feat_uveitis = replace_na(clin_feat_uveitis, 0),
         clin_feat_osteo = replace_na(clin_feat_osteo, 0),
         clin_feat_psoriasis = replace_na(clin_feat_psoriasis, 0),
         # replace_na for comor
         comor_mi = replace_na(comor_mi,0),
         comor_acs = replace_na(comor_acs,0),
         comor_chf = replace_na(comor_chf,0), 
         comor_cor_art_dis =replace_na(comor_cor_art_dis,0),
         comor_revasc = replace_na(comor_revasc,0),
         comor_ven_arrhythm = replace_na(comor_ven_arrhythm,0), 
         comor_card_arrest = replace_na(comor_card_arrest,0),
         comor_unstab_ang = replace_na(comor_unstab_ang,0), 
         comor_stroke = replace_na(comor_stroke,0),
         comor_tia = replace_na(comor_tia,0),
         comor_pulm_emb = replace_na(comor_pulm_emb,0),
         comor_pef_art_dis = replace_na(comor_pef_art_dis,0),
         comor_carotid = replace_na(comor_carotid,0),
         comor_other_cv = replace_na(comor_other_cv,0),
         comor_chf_nohosp = replace_na(comor_chf_nohosp,0),
         comor_oth_clot = replace_na(comor_oth_clot,0),
         
         crohns = if_else(clin_feat_crohn == 1,1, 0),
         crohns = factor(crohns, levels = c(0,1)),
         colitis = if_else(clin_feat_colitis == 1,1, 0),
         ibd_any = if_else(clin_feat_crohn == 1 | clin_feat_colitis == 1 | clin_feat_other_ibd == 1 | clin_feat_pos_ibd == 1| ibd_tot == 1, 1, 0, 0),
         uveitis = if_else(clin_feat_uveitis == 1,1, 0, NA_real_),
         hxosteo = if_else(clin_feat_osteo == 1,1,0,NA_real_),
         cvdcount = rowSums(select(.,all_of(cvd_vars)),na.rm=TRUE),
         hxcvd = if_else(cvdcount>0, 1, 0),
         ever_psoriasis = replace_na(ever_psoriasis, 0),
         pso_ever = if_else(caspar_cur_pso == 1 | md_psoriasis == 1 |
                              (caspar_hx_pso == 1 | ever_psoriasis == 1 |
                                 med_probs_psoriasis == 1 | clin_feat_psoriasis==1), 1, 0, 0),
         investigator_global_pso = if_else(pso_ever == 1, investigator_global_pso, NA_real_),
         investigator_global_pso = factor(investigator_global_pso, levels = c(0,1,2,3,4),
                                          labels = c("Clear","Almost Clear","Mild Disease","Moderate Disease","Severe Disease")),
         
         stiff_am_time_cat = factor(case_when(stiff_am_time %in% c(0, 1, 2) ~ "0 to <30 mins",
                                              stiff_am_time %in% c(3, 4, 5) ~ "\u226530 mins to \u226460 mins",
                                              stiff_am_time %in% c(6, 7, 8, 9) ~ ">60 mins to <120 mins",
                                              stiff_am_time %in% 10 ~ "\u2265120 mins"),
                                    levels = c("0 to <30 mins", "\u226530 mins to \u226460 mins", ">60 mins to <120 mins", "\u2265120 mins")),
                # wpai: only for currently employed (can be for everyone for gh4)
         wpai_gh1 = if_else(curr_employed == 1, wpai_gh1, NA_real_),
         wpai_gh2 = if_else(curr_employed == 1, wpai_gh2, NA_real_),
         wpai_gh3 = if_else(curr_employed == 1, wpai_gh3, NA_real_),
         
         basdai = if_else(diagnosis_axpsa == 1, basdai, NA_real_)
         
  ) %>% 
  select(subjectid, visitdate, site_id, edc_visitid, enrollment, lastencounter,
         all_of(table1_vars))

# Load the drug reference file -------------------------------------------
drug_ref_file <- readxl::read_excel(path = glue("{registry_analysis_dataset_folder}/psa_drug_reference_{dataset_date}.xlsx"),
                                    sheet = "drug_list") %>% 
  filter(drug_dataset == "reclevel") # keep only drugs of interest

# note: diagnosis_psa_ever: use ever variables for now - Maya to discuss with Nicole

# create drug lists
bdmard_list <- drug_ref_file %>% 
  filter(group == "bDMARD") %>% 
  distinct(generickey) %>% 
  pull(generickey)

tsdmard_list <- drug_ref_file %>% 
  filter(group == "tsDMARD") %>% 
  distinct(generickey) %>% 
  pull(generickey)

csdmard_list <- drug_ref_file %>% 
  filter(group == "csDMARD") %>% 
  distinct(generickey) %>% 
  pull(generickey)

tnf_list <- drug_ref_file %>% 
  filter(mechanism == "TNFi") %>% 
  distinct(generickey) %>% 
  pull(generickey)

non_tnf_list <- c("abatacept", "anakinra", "ixekizumab", "rituximab", "secukinumab", "tocilizumab","ustekinumab", "risankizumab","bimekizumab","tildrakizumab")


# Load the drug exposure file ----------------------------------------
dat_drugexp <- read_rds(glue("{registry_analysis_dataset_folder}/psa_drugexp_{dataset_date}.rds"))
# this now contains dose

dat_gus <- dat_drugexp %>% 
  filter(init_generic == 1 & 
           generickey == "guselkumab" & 
           st_drugdate >= as.Date("2020-07-01"))

dat_visits <- dat_visits %>% 
  mutate(
    lastenc_date = if_else(lastencounter == 1, visitdate, NA_Date_, NA_Date_)) %>% 
  group_by(subjectid) %>% 
  # fill the lastencounter date to all visits to use later
  fill(lastenc_date, .direction = "up") %>% 
  ungroup() %>% 
  mutate(visitdate_add = visitdate + 1*30.44)

# get baseline visit - need to merge with visit data

dat_gus_bl <- dat_gus %>% 
  select(-any_of(contains("thx_"))) %>% 
  left_join(dat_visits,
            by = join_by(subjectid, st_closest_visit <=visitdate_add)) %>% 
  # Calculate days/mos since init and drug duration
  mutate(
    days_since_init = visitdate - st_drugdate,
    # use lubridate functions %--% and dmonths() to get months since using 30.4375
    mos_since_init  = st_drugdate %--% visitdate/dmonths(),
    drug_duration   = case_when(
      is.na(stp_drugdate) ~ as.numeric(lastenc_date - st_drugdate),
      TRUE                ~ as.numeric(stp_drugdate - st_drugdate))
  ) %>% 
  mutate(
    has_baseline = if_else(
      mos_since_init >= -4 & mos_since_init <= 1, 1, NA_integer_, NA_integer_),
    bl_visitdate = case_when(
      mos_since_init >= -4 & mos_since_init <= 0 ~ st_closest_visit,
      mos_since_init > 0 & mos_since_init <= 1 ~ visitdate,
      TRUE ~ NA_Date_),
    bl_visit = if_else(visitdate == bl_visitdate & has_baseline == 1, 1, 0, 0),
    has_fu = if_else(  mos_since_init >= 10 & mos_since_init <= 15, 1, NA_integer_, NA_integer_),
    fu_visit = if_else(has_fu == 1, 1, 0, 0)
  ) %>% 
  filter(bl_visit == 1) %>% 
  distinct(subjectid, .keep_all = TRUE)

projectAnalyticDataset <- dat_gus_bl


saveRDS(projectAnalyticDataset, file = glue("{project_data_folder}/projectAnalyticDataset.Rds"))

