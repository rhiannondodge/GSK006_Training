####################################################################################################################
####################################################################################################################
#Training Example 2: Using July 2025 datacut (to align with Q2 report), to capture all inits
####################################################################################################################
###################################################################################################################

### 1.  All inits of b/tsdmards:  Using drugdetails data, to match what was done for Q2 report, as we don't care about BL vis for this:
dat_drugdetail2 <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder2}2_1_drugexpdetails_{dataset_date2}.dta")) %>%
  #250 = biologics and 390= jaks- per Lin
  #filter((drug_category==250 | drug_category==390) & init_generic==1)  %>%
  filter(((drug_key=="enbrel" | drug_key=="humira" | drug_key=="remicade" | drug_key=="inflectra" |
             drug_key=="renflexis" | drug_key=="cimzia"  |  
             drug_key=="orencia" | drug_key=="rituxan" | drug_key=="actemra" |  drug_key=="kevzara" |
             drug_key=="olumiant" | drug_key=="rinvoq") & (init_drug==1)) | 
           ((generic_key=="tofacitinib" |  generic_key=="golimumab") & init_generic==1)) %>%
  arrange(subject_number, generic_key, drug_date) %>%
  mutate(bio_naive_exp= if_else(nhx_b_ts_generic>=1, 1, 0))

dat_drugdetail2a <- dat_drugdetail2 %>%
  select(subject_number, visitdate, drug_key, init_generic, generic_key, bio_naive_exp, generic_start_date, 
         generic_start_visit, starts_with("pres_")) %>%
  mutate(concom_cdmard= if_else(pres_cdmards_name != "" & pres_cdmards_name != " ", 1, 0))

### 2. Have CDAI<=10 at baseline
##Read in the keyvisits data to link cdai and other variables in table1, by visitdate: using base_visit, we know all of these will be base values.
dat_keyvis2 <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder2}2_3_keyvisitvars_{dataset_date2}.dta")) %>%
  dplyr::select(subject_number, visitdate, cdai, cdai_cat4)

#### Merge allinits to keyvisits, so that allinits has cdai now:    
dat_keyvis2_drugdetail2a <- dat_drugdetail2a %>% 
  left_join(.,dat_keyvis2, by = c("subject_number", "visitdate")) %>%
  arrange(subject_number, visitdate)

### Must be in remission or low CDAI at baseline ###
cohort2_final <- dat_keyvis2_drugdetail2a %>%
  filter(cdai<=10 & !is.na(cdai))

saveRDS(cohort2_final, file = glue("{project_data_folder}/cohort2_final.Rds"))    
