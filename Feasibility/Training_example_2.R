####################################################################################################################
####################################################################################################################
#Training Example 2: Using September 2025 datacut, to capture all inits after 2012
####################################################################################################################
####################################################################################################################

### 1.  All inits of b/tsdmards that are on or after Nov 6, 2012:

dat_allinits1 <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder}2_2_allinits_{dataset_date}.dta"))

dat_allinits1a <- dat_allinits1 %>%
  arrange(subject_number, druggrp, visitdate) %>%
  filter(druggrp=="etanercept"  | druggrp=="adalimumab" | druggrp== "cimzia" |  druggrp=="infliximab" | druggrp=="golimumab" |   
           druggrp=="actemra" | druggrp=="kevzara" | 
           druggrp=="rituximab"  | 
           druggrp=="orencia" | 
           druggrp=="tofacitinib" | druggrp=="olumiant" | druggrp=="rinvoq")

### 2.  All inits of b/tsdmards that are on or after Nov 6, 2012:        

dat_allinits1b <- dat_allinits1a %>%  
  filter(init_date >= "2012-11-06")

### 3. All inits that are on or after Nov 2012 that have a history of using 2 prior btsdmards:      
dat_allinits1c <- dat_allinits1b %>%
  mutate(base_nprior_btsdmard=base_hx_etanercept + base_hx_adalimumab + base_hx_cimzia + base_hx_golimumab  + 
           base_hx_infliximab + base_hx_actemra + base_hx_kevzara + base_hx_rituximab + base_hx_orencia 
         + base_hx_tofacitinib + base_hx_olumiant + base_hx_rinvoq  ) %>%
  filter(base_nprior_btsdmard==2)

### 3. Have CDAI>10 at baseline
#Read in the keyvisits data to link cdai and other variables in table1, by visitdate: using base_visit, we know all of these will be base values.
dat_keyvis1 <- haven::read_dta(glue::glue("{registry_analysis_dataset_folder}/2_3_keyvisitvars_{dataset_date}.dta")) %>%
  dplyr::select(subject_number, visitdate, cdai, cdai_cat4) %>%
  rename(base_visit=visitdate)

### Merge allinits to keyvisits, so that allinits has cdai now:    
dat_keyvis_allinits1 <- dat_allinits1c %>% 
  left_join(.,dat_keyvis1, by = c("subject_number", "base_visit")) %>%
  arrange(subject_number, druggrp, visitdate) %>%
  rename(base_cdai= cdai,
         base_cdai_cat4_= cdai_cat4)

dat_allinits1d <- dat_keyvis_allinits1 %>%
  filter(base_cdai>10 & !is.na(base_cdai))

### 4. Keep only rows that correspond to each subject_number's very first qualifying init_date
cohort1_final <- dat_allinits1d %>%
  group_by(subject_number) %>%
  slice_min(order_by = init_date, n = 1, with_ties = FALSE) %>%
  ungroup()

####Final cohort= _____ unique ids
#Note- if I need to keep all visits, I will have to join back in to get the extra visits- this is just keeping grpindexn=1
#which should be exactly what we need for the tables, since all of the info we need will be at grpindexn=1.

projectAnalyticDataset <- cohort1_final
