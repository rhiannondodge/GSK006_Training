if(debug_print) print(glue::glue("Enter: /R/80_helper_functions/psa_get_counts.R"))
#-----------------------------------------------------------
# Program: functions.R
# Author:  Melissa Eliot
# Date:    2024-02-07
# Purpose: PsA Feasibility Counts Function
#-----------------------------------------------------------

# This function will take the following arguments:
# timeframe_min, timeframe_max: min and max visit date yyyy-mm-dd (NA if no restriction)
# range will be inclusive of these days
# dx_psa: "Yes" or "No" (Include PsA subjects)
# dx_axial: "Yes" or "No" (Include axSpA subjects)
# dx_axial_type: Default is NA. Only include if dx_axial = "Yes" 
# and you only want one type. Options are NA, "radiographic", "nonradiographic"
# initiated drug: vector of drugs you want to include (varlists includes options)- *Must be filled in*
# Default is btsdmard_list, which can be found in var_lists.R
# initiated_moa: used when initiated_drug is NA to specify MOA
# options are: tnf, il17, il23, il1223, jaki, pde4 (this is apremilast), cdmard
# initiation_date: date of earliest initiations to look at, default is NA
# line of therapy: NA, "naive", "exp" (uses whatever drug user provides)
# drug_hx: which drugs you want to check history of
# baseline_visit: two numbers denoting look forward/back period (i.e. c(-4, 0), in months). NA for no baseline needed
# followup_visit1: fu range, i.e. c(5,9) months for a 6m visit. Can be c(0.1,Inf) for any followup. NA for none
# followup_visit_multiple: if there are more than 1 fu visit in range, pick visit closest to? 6 = closest to 6 months, etc.
# key_outcome: NA or outcome name, which should correspond to variable name in data (options: mda_cat, vlda_cat, cdapsa_cat, basdai_cat)
# key_outcome_restriction_baseline1: NA or "nonmissing" - restrict to only nonmissing outcome values at baseline
# key_outcome_restriction_baseline2: NA, "responder", or "non-responder" to restrict baseline outcome
# key_outcome_restriction_followup1: NA or "nonmissing" - restrict to only nonmissing outcome values at baseline
# any_fu: only if we don't care about time period of followup and want someone with any fu after init visit
# any_fu = NA or TRUE (if you spec followup_visit1, this should stay NA)
# unique_subjects_only NA or TRUE (ignore initiations, just pull unique subjects)
# cov_list: optional covariates that we want to include. Default is  c("region","age","female_male")



psa_get_counts <- function(
    dat = NA,
    timeframe_min = NA,
    timeframe_max = NA,
    dx_psa = "Yes",
    dx_axial = NA,
    dx_axial_type = NA,
    initiated_drug = btsdmard_list,
    initiated_moa = NA,
    initiation_date = NA,
    drug_hx = btsdmard_list,
    line_of_therapy = NA,
    baseline_visit = c(-4,0),
    followup_visit1 = c(5,9),
    followup_visit_multiple = 6, 
    key_outcome = NA,
    key_outcome_restriction_baseline1 = NA,
    key_outcome_restriction_baseline2 = NA,
    key_outcome_restriction_followup1 = NA,
    any_fu = NA,
    unique_subjects_only = NA,
    cov_list = c("region","age","female_male") # covariates you want to keep in the data - must be in the dataset that is read in
)
{
  
  suppressWarnings({
    # filter by visitdate
    if(!is.na(timeframe_min)){
      dat <- dat %>% filter(visitdate >= as.Date(timeframe_min))
    }
    if(!is.na(timeframe_max)){
      dat <- dat %>% filter(visitdate <= as.Date(timeframe_max))
    }
    
    # get variables at init
    dat <- dat %>% 
      mutate(psa_at_enroll = if_else(dx_psa == 1 & indexn == 1, 1, 0, 0),
             axial_at_enroll = if_else(dx_axial == 1 & indexn == 1, 1, 0, 0),
             as_at_enroll = if_else(dx_as == 1 & indexn == 1, 1, 0, 0)
      ) %>% 
      group_by(id) %>% 
      mutate(psa_at_enroll = max(psa_at_enroll,na.rm=T),
             axial_at_enroll = max(axial_at_enroll,na.rm=T),
             as_at_enroll = max(as_at_enroll,na.rm=T))%>% 
      fill(dx_axial_type,.direction = "updown") %>% 
      ungroup()
    
    # sort by visitdate
    dat <- dat %>% 
      arrange(id, visitdate)
    
    # now filter by psa/axial
    
    # filter by diag
    if(!is.na(dx_psa) & is.na(dx_axial)){
      if(dx_psa == "Yes"){
        dat <- dat %>% 
          filter(psa_at_enroll == 1)
      }else{
        dat <- dat %>% 
          filter(psa_at_enroll == 0)
      }
    }
    
    if(!is.na(dx_axial) & is.na(dx_psa)){
      if(dx_axial == "Yes"){
        dat <- dat %>% filter(axial_at_enroll == 1)
        if(!is.na(dx_axial_type)){
          if(dx_axial_type == "radiographic"){
            dat <- dat %>% filter((as_at_enroll == 1|dx_axial_type == 2))
          }else{
            dat <- dat %>% filter(as_at_enroll == 0 & dx_axial_type !=2)
          }
        }
      }else{
        dat <- dat %>% filter(axial_at_enroll == 0)    }
    }
    
    if(!is.na(dx_psa) & !is.na(dx_axial)){
      if(dx_psa == "Yes" & dx_axial == "Yes"){
        dat <- dat %>% filter(psa_at_enroll == 1 & axial_at_enroll == 1)
        if(!is.na(dx_axial_type)){
          # confirm dx_as = radiographic
          if(dx_axial_type == "radiographic"){
            dat <- dat %>% filter((axial_at_enroll == 1|dx_axial_type == 2) | psa_at_enroll == 1)
          }else{
            dat <- dat %>% filter((axial_at_enroll == 0 & dx_axial_type !=2) | psa_at_enroll == 1)
          }
        }
      }
      if(dx_psa == "Yes" & dx_axial == "No"){
        dat <- dat %>% filter(psa_at_enroll == 1 & axial_at_enroll == 0)
      }
      if(dx_psa == "No" & dx_axial == "Yes"){
        dat <- dat %>% filter(psa_at_enroll == 0 & axial_at_enroll == 1)
        if(!is.na(dx_axial_type)){
          if(dx_axial_type == "radiographic"){
            dat <- dat %>% filter(c(as_at_enroll == 1 & !is.na(as_at_enroll) | dx_axial_type == 2 & !is.na(dx_axial_type)))
          }else{
            dat <- dat %>% filter((as_at_enroll == 0 & !is.na(as_at_enroll)) & (dx_axial_type!=2 & !is.na(dx_axial_type)))
          }
        }
      }
    }
    
    
    if(unique_subjects_only == TRUE & !is.na(unique_subjects_only)){
      dat <- dat %>% 
        filter(enrollment == 1) %>% 
        select(id,visitdate,enrollment,female_male,
               psa_at_enroll, axial_at_enroll, as_at_enroll, dx_axial_type, any_of(cov_list)) 
      
      return(dat)
    }
    
    
    
    
    # for drug_hx specified only
    if(sum(!is.na(drug_hx))!=0&is.na(unique_subjects_only)){
      
      dat$numpriorbio <- 0
      for (i in drug_hx) {
        dat <- dat %>%
          mutate(numpriorbio = case_when((!!sym(glue("hx{i}")) == 1 & !!sym(glue("init{i}")) != 1 )  ~ numpriorbio + 1,
                                         TRUE ~ numpriorbio)
          )
      }
      
      # create long-form drug data
      # only select certain variables
      if(!is.na(initiated_moa)){
        if(initiated_moa == "tnf"){
          initiated_drug <- tnf_list
        }
        if(initiated_moa == "il17"){
          initiated_drug <- il17_list
        }
        if(initiated_moa == "il23"){
          initiated_drug <- il23_list
        }
        if(initiated_moa == "il1223"){
          initiated_drug <- il1223_list
        }
        if(initiated_moa == "jaki"){
          initiated_drug <- jak_list
        }
        if(initiated_moa == "pde4"){
          initiated_drug <- "otezla"
        }
        if(initiated_moa == "cdmard"){
          initiated_drug <- cdmard_list
        }
      }
      # to count bionaive/exp, change from initiated drug to btsdmard
      
      init_dat <- dat %>% 
        select(id, visitdate,
               paste0("init", c(initiated_drug, drug_hx))) %>% 
        pivot_longer(., cols = paste0("init",c(initiated_drug, drug_hx)),
                     names_to="drug",values_to = "init") %>% 
        mutate(drug = substr(drug,5,nchar(drug))) 
      
      adddt_dat <- dat %>% 
        select(id, visitdate,
               paste0(c(initiated_drug, drug_hx),"_adddt")) %>% 
        pivot_longer(paste0(c(initiated_drug, drug_hx),"_adddt"),
                     names_to="drug",values_to = "adddt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-6)))
      
      disc_dat <- dat %>% 
        select(id, visitdate,
               paste0(c(initiated_drug, drug_hx),"_discdt")) %>% 
        pivot_longer(paste0(c(initiated_drug, drug_hx),"_discdt"),
                     names_to="drug",values_to = "discdt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-7)))
      
      
      vindadd_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vindadd",c(initiated_drug, drug_hx))) %>% 
        pivot_longer(paste0("vindadd",c(initiated_drug, drug_hx)),
                     names_to="drug",values_to = "vindadd") %>% 
        mutate(drug = substr(drug,8,(nchar(drug))))
      
      
      vinddisc_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vinddisc",c(initiated_drug, drug_hx))) %>% 
        pivot_longer(paste0("vinddisc",c(initiated_drug, drug_hx)),
                     names_to="drug",values_to = "vinddisc") %>% 
        mutate(drug = substr(drug,9,(nchar(drug))))
      
      
      hx_dat <- dat %>% 
        select(id, visitdate, 
               paste0("hx",c(initiated_drug, drug_hx))) %>% 
        pivot_longer(paste0("hx",c(initiated_drug, drug_hx)),
                     names_to="drug",values_to = "hx") %>% 
        mutate(drug = substr(drug,3,(nchar(drug))))
      
      # combine all
      
      
      
      n<-ncol(adddt_dat)
      drug_dat <- data.frame(cbind(init_dat,
                                   adddt_dat[,n],
                                   disc_dat[,n],
                                   vindadd_dat[,n],
                                   vinddisc_dat[,n],
                                   hx_dat[,n])) %>% 
        group_by(id,drug) %>% 
        fill(discdt, .direction = "up") %>% 
        ungroup() %>% 
        mutate(
          adddt = changedate(adddt),
          discdt = changedate(discdt),
          vinddisc_new = if_else(vinddisc==1,1,0,0),
          vindadd_new = if_else(vindadd==1,1,0,0),
          # if vindadd = 1, adddt = visitdate
          adddt_imp = case_when(vindadd_new == 1 ~ visitdate,
                                vindadd_new == 0 ~ adddt),
          
          discdt_imp = case_when(vinddisc_new == 1 ~ visitdate,
                                 vinddisc_new == 0 ~ discdt)) %>% 
        mutate(
          adddt_hx = if_else(hx == 1 & drug %in% drug_hx, visitdate-1, NA_Date_),
          adddt_imp = if_else(is.na(adddt_imp) & !is.na(adddt_hx), adddt_hx, adddt_imp),
          #test new:
          adddt_hx = if_else(is.na(adddt_hx) & !is.na(adddt_imp),adddt_imp, adddt_hx),
          discdt_imp = if_else(vinddisc_new == 0, NA_Date_, discdt_imp)) %>% 
        group_by(id,drug) %>% 
        fill(discdt_imp, .direction = "up") %>% 
        ungroup()
      
      
      
      rm(init_dat,adddt_dat,disc_dat,vindadd_dat,vinddisc_dat)
      
      
      # also get *full* drug data to get prev drug
      all_drugs <- btsdmard_list
      init_dat <- dat %>% 
        select(id, visitdate,
               paste0("init", all_drugs)) %>% 
        pivot_longer(., cols = paste0("init",all_drugs),
                     names_to="drug",values_to = "init") %>% 
        mutate(drug = substr(drug,5,nchar(drug))) 
      
      adddt_dat <- dat %>% 
        select(id, visitdate,
               paste0(all_drugs,"_adddt")) %>% 
        pivot_longer(paste0(all_drugs,"_adddt"),
                     names_to="drug",values_to = "adddt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-6)))
      
      disc_dat <- dat %>% 
        select(id, visitdate,
               paste0(all_drugs,"_discdt")) %>% 
        pivot_longer(paste0(all_drugs,"_discdt"),
                     names_to="drug",values_to = "discdt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-7)))
      
      
      vindadd_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vindadd",all_drugs)) %>% 
        pivot_longer(paste0("vindadd",all_drugs),
                     names_to="drug",values_to = "vindadd") %>% 
        mutate(drug = substr(drug,8,(nchar(drug))))
      
      
      vinddisc_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vinddisc",all_drugs)) %>% 
        pivot_longer(paste0("vinddisc",all_drugs),
                     names_to="drug",values_to = "vinddisc") %>% 
        mutate(drug = substr(drug,9,(nchar(drug))))
      
      
      n<-ncol(adddt_dat)
      drug_dat_full <- data.frame(cbind(init_dat,
                                        adddt_dat[,n],
                                        disc_dat[,n],
                                        vindadd_dat[,n],
                                        vinddisc_dat[,n])) %>% 
        group_by(id,drug) %>% 
        fill(discdt, .direction = "up") %>% 
        ungroup() %>% 
        mutate(
          adddt = changedate(adddt),
          discdt = changedate(discdt),
          vinddisc_new = if_else(vinddisc==1,1,0,0),
          vindadd_new = if_else(vindadd==1,1,0,0),
          # if vindadd = 1, adddt = visitdate
          adddt_imp = case_when(vindadd_new == 1 ~ visitdate,
                                vindadd_new == 0 ~ adddt),
          
          discdt_imp = case_when(vinddisc_new == 1 ~ visitdate,
                                 vinddisc_new == 0 ~ discdt)) %>% 
        group_by(id, drug) %>% 
        #mutate(any_hx = if_else(sum(hx) >= 1, 1, 0, 0)) %>% 
        ungroup() 
      
      rm(init_dat,adddt_dat,disc_dat,vindadd_dat,vinddisc_dat)
      
      
      
      
      
      # get min adddt here - make sure we aren't counting same drug twice
      drug_dat <- drug_dat %>% 
        # count first adddt of drug only
        group_by(id, drug) %>% 
        mutate(adddt_min = min(adddt_imp,na.rm=T)) %>% 
        ungroup() %>% 
        mutate(has_adddt = if_else(!is.na(adddt_imp)&adddt_imp== adddt_min, 1, 0, 0))
      
      
      drug_dat <- drug_dat %>% 
        arrange(id, desc(init), adddt_imp) %>% 
        distinct(id, drug, .keep_all = TRUE) %>% 
        mutate(adddt_imp = if_else(is.na(adddt_imp)&!is.na(discdt_imp),(discdt_imp - 1),adddt_imp, NA_Date_),
               has_adddt = if_else(!is.na(adddt_imp) & drug %in% drug_hx, 1, 0)) %>% 
        arrange(id, adddt_imp) %>% 
        group_by(id) %>% 
        mutate(
          adddt_imp_new = if_else(has_adddt == 1, adddt_imp, NA_Date_),
          min_adddt_bio = min(adddt_imp_new,na.rm=T),
          min_adddt_bio = if_else(min_adddt_bio == Inf, NA_Date_, min_adddt_bio),
          
          numpriorbio_new = cumsum((has_adddt == 1))
          
        ) %>% 
        ungroup()
      
      # if min_adddt_bio < adddt - add bio
      # get drug immediately prior to init by using lag
      drug_dat_full <- drug_dat_full %>%
        mutate(drug_init = if_else(!is.na(adddt),drug,NA_character_),
               adddt_fill = adddt) %>% 
        group_by(id) %>% 
        fill(adddt_fill, .direction = "down") %>% 
        fill(drug_init, .direction = "down") %>% 
        mutate(prev_drug = dplyr::lag(drug_init)) %>% 
        ungroup()
      
      # now add prev_drug back to data
      drug_dat <- drug_dat %>% 
        left_join(.,drug_dat_full %>% select(id, adddt, prev_drug))
      
      rm(drug_dat_full)
      
      
      
      
      
      # take initiations:
      init_dat <- drug_dat %>% 
        filter(drug %in% initiated_drug) %>% 
        filter(init == 1) %>% 
        mutate(adddt_imp = if_else(is.na(adddt_imp),adddt,adddt_imp))
      
      #initiation_date filter
      if(!is.na(initiation_date)){
        init_dat <- init_dat %>% 
          filter(adddt >= as.Date(initiation_date))
      }
      
      if(sum(is.na(baseline_visit))==0){
        # baseline visit
        # convert to days
        max_base <- baseline_visit[2]*(365.25/12)
        min_base <- baseline_visit[1]*(365.25/12)
        
        # get number of prior bios first
        init_dat <- init_dat %>% 
          left_join(dat %>% select(id, visitdate, numpriorbio), by = c("id","visitdate"))
        
        init_dat_2 <- init_dat %>%
          filter(!is.na(adddt)) %>% 
          select(-visitdate) %>% 
          left_join(., dat %>% select(id, visitdate), by = "id") %>% 
          mutate(adddt_imp = case_when(!is.na(adddt_imp)~adddt_imp,
                                       is.na(adddt_imp)~adddt),
                 # we need to look at whether the subject had any visit date within
                 basediff = as.numeric(visitdate-adddt_imp),
                 nobase = if_else(basediff > max_base | basediff < min_base | is.na(basediff), 1, 0, 0),
                 # date0 for calculation purposes
                 date0 = adddt_imp) %>% 
          group_by(id, drug) %>% 
          #number of visits in 4 month prior
          mutate(min_nobase = min(nobase),
                 sum_base_visit = sum(nobase == 0),
                 # also get indicator for baseline
                 closest_visit = min(abs(basediff))) %>% 
          ungroup() %>% 
          # take visit closest to initiation - data is ordered so that if there is 
          # more than one, it will take the first
          mutate(closest_visit_indicator = if_else(abs(basediff) == closest_visit, 1, 0, 0),
                 init_visit = if_else(closest_visit_indicator == 1, 1, 0)) %>% 
          filter(init_visit == 1) %>% 
          mutate(blvisdt = visitdate) %>%
          # now set to unique initiations
          # first order by earliest_visit_in_range
          #arrange(id, init_visit) %>% 
          distinct(id, drug, .keep_all = TRUE) %>%
          #discontinues prior to index visit or on same day as initiation
          mutate(disc_index = if_else(discdt <= visitdate | discdt <= adddt_imp, 1, 0, 0))%>% 
          filter(min_nobase == 0)
        # no longer exclude anyone who discontinues before bl visit date
        
        
        
        # add outcomes at baseline to data
        init_dat3 <- init_dat_2 %>% left_join(.,dat %>% select(id, visitdate, psa_at_enroll,
                                                               axial_at_enroll, as_at_enroll, dx_axial_type,
                                                               mda_cat,vlda_cat,
                                                               cdapsa_cat,basdai_cat,any_of(cov_list),
                                                               contains("hx"),contains("adddt")),
                                              by = c("id", 'blvisdt' = 'visitdate')) %>% 
          mutate(
            across(
              .cols = starts_with("hx"),
              .fns = ~as.numeric(.x) 
            ) 
          ) %>% 
          rename(.,mda_cat_init = mda_cat) %>% 
          rename(.,vlda_cat_init = vlda_cat) %>% 
          rename(.,cdapsa_cat_init = cdapsa_cat) %>% 
          rename(.,basdai_cat_init = basdai_cat) %>% 
          mutate(discdt_imp = if_else(is.na(discdt_imp),discdt, discdt_imp)) %>% 
          select(id, drug, adddt, adddt_imp, discdt, discdt_imp,vinddisc_new, 
                 closest_visit_indicator,visitdate,blvisdt,prev_drug,
                 mda_cat_init, vlda_cat_init, numpriorbio,numpriorbio_new,
                 cdapsa_cat_init, basdai_cat_init,min_adddt_bio,
                 psa_at_enroll, axial_at_enroll, as_at_enroll, dx_axial_type) 
        
        # re-do numpriorbio to take into account first bio date
        init_dat3 <- init_dat3 %>% 
          mutate(numpriorbio = if_else(numpriorbio == 0 & min_adddt_bio < adddt_imp & !is.na(min_adddt_bio), 1, numpriorbio),
                 numpriorbio_new = numpriorbio_new - 1,
                 numpriorbio = if_else(numpriorbio_new > numpriorbio, numpriorbio_new, numpriorbio))
        
        
        # line of therapy: should the patient be bio-naive? or exp?
        if(!is.na(line_of_therapy)){
          if(line_of_therapy == "naive"){
            init_dat3 <- init_dat3 %>% filter(numpriorbio == 0)
            
          }
          if(line_of_therapy == "exp"){
            init_dat3 <- init_dat3 %>% filter(numpriorbio > 0)
            
          }
        }
        
        # baseline restriction if applicable
        if(key_outcome == "mda_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(mda_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(mda_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(mda_cat_init == 1)
          }
        }
        
        if(key_outcome == "vlda_cat"&!is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(vlda_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(vlda_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(vlda_cat_init == 1)
          }
        }
        
        
        if(key_outcome == "cdapsa_cat"&!is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(cdapsa_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(cdapsa_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(cdapsa_cat_init > 0)
          }
        }
        
        
        if(key_outcome == "basdai_cat"&!is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(basdai_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(basdai_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(basdai_cat_init > 0)
          }
        }
        
        dat_final <- init_dat3 %>% 
          select(-visitdate) %>% 
          mutate(moa = case_when(drug %in% tnf_list ~ "TNF",
                                 drug %in% nonTNF_list ~ "non-TNF",
                                 drug %in% il17_list ~ "IL-17",
                                 drug %in% il23_list ~ "IL-23",
                                 drug %in% il1223_list ~ "IL-1223",
                                 drug %in% tsdmard_list ~ "tsDMARD")) %>% 
          dplyr::select(-numpriorbio_new) 
        
        # add other covariates if we don't care about followup
        if(sum(is.na(followup_visit1))!=0 & is.na(any_fu)){
          
          dat_final <- dat_final %>% 
            left_join(.,dat %>% select(id,visitdate,any_of(cov_list)), by = c("id","blvisdt"="visitdate")) %>% 
            arrange(id,drug) %>% 
            distinct(id,drug,.keep_all = TRUE) %>% 
            select(-any_of(c("visitdate","vinddisc_new")))
          
        }
        
        
      }
      
      if(sum(is.na(baseline_visit))!=0){
        # if we don't care about baseline visit:
        # just take initiators and some covariates
        
        dat_final <- init_dat %>% 
          left_join(.,dat %>% select(id, visitdate, numpriorbio, 
                                     psa_at_enroll, axial_at_enroll, as_at_enroll, dx_axial_type, 
                                     any_of(cov_list)),
                    by = c("id", "visitdate")) %>% 
          # note: if a subject initiated a drug before visit date, this subject is bionaive
          mutate(moa = case_when(drug %in% tnf_list ~ "TNF",
                                 drug %in% nonTNF_list ~ "non-TNF",
                                 drug %in% il17_list ~ "IL-17",
                                 drug %in% il23_list ~ "IL-23",
                                 drug %in% il1223_list ~ "IL-1223",
                                 drug %in% tsdmard_list ~ "tsDMARD"),
                 numpriorbio = if_else(numpriorbio == 0 & min_adddt_bio < adddt_imp & !is.na(min_adddt_bio), 1, numpriorbio)
          ) 
        
        dat_final <- dat_final %>% 
          mutate(numpriorbio = if_else(numpriorbio == 0 & min_adddt_bio < adddt_imp & !is.na(min_adddt_bio), 1, numpriorbio),
                 numpriorbio_new = numpriorbio_new - 1,
                 numpriorbio = if_else(numpriorbio_new > numpriorbio, numpriorbio_new, numpriorbio)) %>% 
          select(-numpriorbio_new) 
        
      }
      
      
      # naive/exp
      # line of therapy: should the patient be bio-naive? or exp?
      if(!is.na(line_of_therapy)){
        if(line_of_therapy == "naive"){
          dat_final <- dat_final %>% filter(numpriorbio == 0)
          
        }
        if(line_of_therapy == "exp"){
          dat_final <- dat_final %>% filter(numpriorbio > 0)
          
        }
      }
      
      
      
      
      if(sum(is.na(followup_visit1))==0){
        
        
        max_fu <- followup_visit1[2]*(365.25/12)
        min_fu <- followup_visit1[1]*(365.25/12)
        
        
        # get followup data if applicable - default 6m
        dat_final <- dat_final %>% 
          select(-any_of("visitdate")) %>% 
          mutate(  
            # followup dates
            date_fu_min = adddt_imp + min_fu,
            date_fu_max = adddt_imp + max_fu) %>% 
          left_join(., dat %>% select(id, visitdate,mda_cat, vlda_cat, 
                                      cdapsa_cat, basdai_cat), by = "id") %>% 
          mutate(visit_fu = if_else(visitdate >= date_fu_min & 
                                      visitdate <= date_fu_max, 1, 0, 0),
                 diff_visit = abs(as.numeric(visitdate - adddt)))%>% 
          arrange(id, drug) %>% 
          group_by(id, drug) %>% 
          fill(mda_cat_init, .direction = "updown") %>% 
          fill(vlda_cat_init, .direction = "updown") %>% 
          fill(basdai_cat_init, .direction = "updown") %>% 
          fill(cdapsa_cat_init, .direction = "updown") %>% 
          ungroup() %>% 
          filter(visit_fu == 1) %>% 
          rename(.,mda_cat_fu = mda_cat) %>% 
          rename(.,vlda_cat_fu = vlda_cat) %>% 
          rename(.,cdapsa_cat_fu = cdapsa_cat) %>% 
          rename(.,basdai_cat_fu = basdai_cat) %>%
          rename(visitdate_fu = visitdate) %>% 
          mutate(discdt_imp = if_else(is.na(discdt_imp),discdt, discdt_imp)) %>% 
          select(id, adddt_imp, discdt, discdt_imp, drug, moa, blvisdt, prev_drug, vinddisc_new, visitdate_fu, diff_visit, numpriorbio, all_of(contains("_init")),all_of(contains("_fu"))) 
        # pull covariates at baseline
        
        dat_final <- dat_final %>% 
          left_join(.,dat %>% select(id,visitdate,any_of(cov_list)), by = c("id","blvisdt"="visitdate"))
        
        # make sure to get closest visit to whatever time specified by followup_visit_multiple
        # default is 6
        # diff_visit should be closest to 6 or whatever number is specified
        if(!is.na(followup_visit_multiple)){
          
          # convert to days
          followup_visit_multiple <- followup_visit_multiple*(365.25/12)
          
          dat_final <- dat_final %>% 
            mutate(diff_fu = abs(diff_visit - followup_visit_multiple)) %>% 
            group_by(id, drug) %>% 
            mutate(min_diff_visit = min(diff_fu,na.rm=TRUE)) %>% 
            ungroup() %>% 
            filter(diff_fu == min_diff_visit)
        }else{
          dat_final <- dat_final %>% 
            arrange(id, visitdate_fu) %>% 
            distinct(id,drug, .keep_all = TRUE) 
        }     
        
        # followup outcome restricting (nonmissing) if applicable
        
        if(key_outcome == "mda_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(mda_cat_fu))
          }
        }
        if(key_outcome == "vlda_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(vlda_cat_fu))
          }
        }
        if(key_outcome == "cdapsa_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(cdapsa_cat_fu))
          }
        }  
        if(key_outcome == "basdai_cat"& !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(basdai_cat_fu))
          }
        }  
        
      }
      
      # any followup post init
      if(!is.na(any_fu)){
        dat_final <- dat_final %>%    
          left_join(.,dat %>% select(id,visitdate,any_of(cov_list))) %>% 
          group_by(id,drug) %>% 
          mutate(max_fu = max(visitdate)) %>% 
          ungroup() %>% 
          mutate(any_fu = if_else(max_fu > adddt_imp, 1, 0, 0)) %>% 
          filter(any_fu == 1) %>% 
          arrange(id,drug) %>% 
          distinct(id,drug,.keep_all = TRUE)
      }
      
      # don't return outcomes if not interested in them
      if(is.na(key_outcome)){
        dat_final <- dat_final %>% 
          select(-any_of(c(starts_with("mda_cat"),starts_with("vlda_cat"),
                           starts_with("cdapsa_cat"),starts_with("basdai_cat"))))
      }
      
      dat_final <- dat_final %>% 
        select(-any_of(c("min_diff_visit",
                         "diff_visit",
                         contains("vinddisc"),
                         contains("vindadd"),
                         "closest_visit_indicator",
                         #"vinddisc_new",
                         "min_adddt_bio",
                         "any_fu",
                         "visitdate",
                         "date_fu_max",
                         "hx", 
                         "adddt_hx", 
                         "adddt_imp_new", 
                         "min_adddt_bio",
                         "date_fu_min",
                         "visit_fu")))
      
      return(dat_final)
    }
    
    
    # repeat for drug_hx NA 
    
    if(sum(!is.na(drug_hx))==0&is.na(unique_subjects_only)){
      
      
      # create long-form drug data
      # only select certain variables
      
      if(!is.na(initiated_moa)){
        if(initiated_moa == "tnf"){
          initiated_drug <- tnf_list
        }
        if(initiated_moa == "il17"){
          initiated_drug <- il17_list
        }
        if(initiated_moa == "il23"){
          initiated_drug <- il23_list
        }
        if(initiated_moa == "il1223"){
          initiated_drug <- il1223_list
        }
        if(initiated_moa == "jaki"){
          initiated_drug <- jak_list
        }
        if(initiated_moa == "pde4"){
          initiated_drug <- "otezla"
        }
        if(initiated_moa == "cdmard"){
          initiated_drug <- cdmard_list
        }
      }
      
      # use initiated_drug
      
      init_dat <- dat %>% 
        select(id, visitdate,
               paste0("init", initiated_drug)) %>% 
        pivot_longer(., cols = paste0("init",initiated_drug),
                     names_to="drug",values_to = "init") %>% 
        mutate(drug = substr(drug,5,nchar(drug))) 
      
      adddt_dat <- dat %>% 
        select(id, visitdate,
               paste0(initiated_drug,"_adddt")) %>% 
        pivot_longer(paste0(initiated_drug,"_adddt"),
                     names_to="drug",values_to = "adddt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-6)))
      
      disc_dat <- dat %>% 
        select(id, visitdate,
               paste0(initiated_drug,"_discdt")) %>% 
        pivot_longer(paste0(initiated_drug,"_discdt"),
                     names_to="drug",values_to = "discdt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-7)))
      
      
      vindadd_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vindadd",initiated_drug)) %>% 
        pivot_longer(paste0("vindadd",initiated_drug),
                     names_to="drug",values_to = "vindadd") %>% 
        mutate(drug = substr(drug,8,(nchar(drug))))
      
      
      vinddisc_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vinddisc",initiated_drug)) %>% 
        pivot_longer(paste0("vinddisc",initiated_drug),
                     names_to="drug",values_to = "vinddisc") %>% 
        mutate(drug = substr(drug,9,(nchar(drug))))
      
      
      n<-ncol(adddt_dat)
      drug_dat <- data.frame(cbind(init_dat,
                                   adddt_dat[,n],
                                   disc_dat[,n],
                                   vindadd_dat[,n],
                                   vinddisc_dat[,n])) %>% 
        group_by(id,drug) %>% 
        fill(discdt, .direction = "up") %>% 
        ungroup() %>% 
        mutate(
          adddt = changedate(adddt),
          discdt = changedate(discdt),
          vinddisc_new = if_else(vinddisc==1,1,0,0),
          vindadd_new = if_else(vindadd==1,1,0,0),
          # if vindadd = 1, adddt = visitdate
          adddt_imp = case_when(vindadd_new == 1 ~ visitdate,
                                vindadd_new == 0 ~ adddt),
          
          discdt_imp = case_when(vinddisc_new == 1 ~ visitdate,
                                 vinddisc_new == 0 ~ discdt))
      
      rm(init_dat,adddt_dat,disc_dat,vindadd_dat,vinddisc_dat)
      
      
      # also get *full* drug data to get prev drug
      all_drugs <- btsdmard_list
      init_dat <- dat %>% 
        select(id, visitdate,
               paste0("init", all_drugs)) %>% 
        pivot_longer(., cols = paste0("init",all_drugs),
                     names_to="drug",values_to = "init") %>% 
        mutate(drug = substr(drug,5,nchar(drug))) 
      
      adddt_dat <- dat %>% 
        select(id, visitdate,
               paste0(all_drugs,"_adddt")) %>% 
        pivot_longer(paste0(all_drugs,"_adddt"),
                     names_to="drug",values_to = "adddt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-6)))
      
      disc_dat <- dat %>% 
        select(id, visitdate,
               paste0(all_drugs,"_discdt")) %>% 
        pivot_longer(paste0(all_drugs,"_discdt"),
                     names_to="drug",values_to = "discdt") %>% 
        mutate(drug = substr(drug,1,(nchar(drug)-7)))
      
      
      vindadd_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vindadd",all_drugs)) %>% 
        pivot_longer(paste0("vindadd",all_drugs),
                     names_to="drug",values_to = "vindadd") %>% 
        mutate(drug = substr(drug,8,(nchar(drug))))
      
      
      vinddisc_dat <- dat %>% 
        select(id, visitdate, 
               paste0("vinddisc",all_drugs)) %>% 
        pivot_longer(paste0("vinddisc",all_drugs),
                     names_to="drug",values_to = "vinddisc") %>% 
        mutate(drug = substr(drug,9,(nchar(drug))))
      
      
      n<-ncol(adddt_dat)
      drug_dat_full <- data.frame(cbind(init_dat,
                                        adddt_dat[,n],
                                        disc_dat[,n],
                                        vindadd_dat[,n],
                                        vinddisc_dat[,n])) %>% 
        group_by(id,drug) %>% 
        fill(discdt, .direction = "up") %>% 
        ungroup() %>% 
        mutate(
          adddt = changedate(adddt),
          discdt = changedate(discdt),
          vinddisc_new = if_else(vinddisc==1,1,0,0),
          vindadd_new = if_else(vindadd==1,1,0,0),
          # if vindadd = 1, adddt = visitdate
          adddt_imp = case_when(vindadd_new == 1 ~ visitdate,
                                vindadd_new == 0 ~ adddt),
          
          discdt_imp = case_when(vinddisc_new == 1 ~ visitdate,
                                 vinddisc_new == 0 ~ discdt)) 
      
      rm(init_dat,adddt_dat,disc_dat,vindadd_dat,vinddisc_dat)
      
      
      
      # get min adddt here - make sure we aren't counting same drug twice
      drug_dat <- drug_dat %>% 
        # count first adddt of drug only
        group_by(id, drug) %>% 
        mutate(adddt_min = min(adddt_imp,na.rm=T)) %>% 
        ungroup() %>% 
        mutate(has_adddt = if_else(!is.na(adddt_imp)&adddt_imp== adddt_min, 1, 0, 0))
      
      
      drug_dat <- drug_dat %>% 
        arrange(id, desc(init), adddt_imp) %>% 
        distinct(id, drug, .keep_all = TRUE) %>% 
        mutate(adddt_imp = if_else(is.na(adddt_imp)&!is.na(discdt_imp),(discdt_imp - 1),adddt_imp),
               has_adddt = if_else(!is.na(adddt_imp), 1, 0)) %>% 
        arrange(id, adddt_imp) 
      
      
      # get drug immediately prior to init by using lag
      drug_dat_full <- drug_dat_full %>%
        mutate(drug_init = if_else(!is.na(adddt),drug,NA_character_),
               adddt_fill = adddt) %>% 
        group_by(id) %>% 
        fill(adddt_fill, .direction = "down") %>% 
        fill(drug_init, .direction = "down") %>% 
        mutate(prev_drug = dplyr::lag(drug_init)) %>% 
        ungroup()
      
      # now add prev_drug back to data
      drug_dat <- drug_dat %>% 
        left_join(.,drug_dat_full %>% select(id, adddt, prev_drug))
      
      rm(drug_dat_full)
      
      # take initiations:
      init_dat <- drug_dat %>% 
        filter(drug %in% initiated_drug) %>% 
        filter(init == 1)
      
      #initiation_date filter
      if(!is.na(initiation_date)){
        init_dat <- init_dat %>% 
          filter(adddt >= as.Date(initiation_date))
      }
      
      if(sum(is.na(baseline_visit))==0){
        # baseline visit
        # convert to days
        max_base <- baseline_visit[2]*(365.25/12)
        min_base <- baseline_visit[1]*(365.25/12)
        
        # get number of prior bios first
        init_dat <- init_dat %>% 
          left_join(dat %>% select(id, visitdate), by = c("id","visitdate"))
        
        init_dat_2 <- init_dat %>%
          filter(!is.na(adddt)) %>% 
          select(-visitdate) %>% 
          left_join(., dat %>% select(id, visitdate), by = "id") %>% 
          mutate(adddt_imp = case_when(!is.na(adddt_imp)~adddt_imp,
                                       is.na(adddt_imp)~adddt),
                 # we need to look at whether the subject had any visit date within
                 basediff = as.numeric(visitdate-adddt_imp),
                 nobase = if_else(basediff > max_base | basediff < min_base | is.na(basediff), 1, 0, 0),
                 # date0 for calculation purposes
                 date0 = adddt_imp) %>% 
          group_by(id, drug) %>% 
          #number of visits in 4 month prior
          mutate(min_nobase = min(nobase),
                 sum_base_visit = sum(nobase == 0),
                 # also get indicator for baseline
                 closest_visit = min(abs(basediff))) %>% 
          ungroup() %>% 
          # take visit closest to initiation - data is ordered so that if there is 
          # more than one, it will take the first
          mutate(closest_visit_indicator = if_else(abs(basediff) == closest_visit, 1, 0, 0),
                 init_visit = if_else(closest_visit_indicator == 1, 1, 0)) %>% 
          filter(init_visit == 1) %>% 
          mutate(blvisdt = visitdate) %>%
          # now set to unique initiations
          # first order by earliest_visit_in_range
          #arrange(id, init_visit) %>% 
          distinct(id, drug, .keep_all = TRUE) %>%
          #discontinues prior to index visit or on same day as initiation
          mutate(disc_index = if_else(discdt <= visitdate | discdt <= adddt_imp, 1, 0, 0))%>% 
          filter(min_nobase == 0)
        # no longer exclude anyone who discontinues before bl visit date
        
        
        
        # add outcomes at baseline to data
        init_dat3 <- init_dat_2 %>% left_join(.,dat %>% select(id, visitdate, psa_at_enroll,
                                                               axial_at_enroll, as_at_enroll, dx_axial_type,
                                                               mda_cat,vlda_cat,
                                                               cdapsa_cat,basdai_cat,
                                                               contains("hx"),contains("adddt"), any_of(cov_list)),
                                              by = c("id", 'blvisdt' = 'visitdate')) %>% 
          mutate(
            across(
              .cols = starts_with("hx"),
              .fns = ~as.numeric(.x) 
            ) 
          ) %>% 
          rename(.,mda_cat_init = mda_cat) %>% 
          rename(.,vlda_cat_init = vlda_cat) %>% 
          rename(.,cdapsa_cat_init = cdapsa_cat) %>% 
          rename(.,basdai_cat_init = basdai_cat) %>% 
          mutate(discdt_imp = if_else(is.na(discdt_imp),discdt, discdt_imp)) %>% 
          select(id, drug, adddt, adddt_imp, discdt, discdt_imp, prev_drug,vinddisc_new,
                 visitdate,blvisdt,
                 mda_cat_init, vlda_cat_init,
                 cdapsa_cat_init, basdai_cat_init,
                 psa_at_enroll, axial_at_enroll, as_at_enroll, dx_axial_type, any_of(cov_list)) 
        
        
        # line of therapy: ignore if drug_hx is missing
        
        
        # baseline restriction if applicable
        if(key_outcome == "mda_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(mda_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(mda_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(mda_cat_init == 1)
          }
        }
        
        if(key_outcome == "vlda_cat"&!is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(vlda_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(vlda_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(vlda_cat_init == 1)
          }
        }
        
        
        if(key_outcome == "cdapsa_cat"&!is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(cdapsa_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(cdapsa_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(cdapsa_cat_init > 0)
          }
        }
        
        
        if(key_outcome == "basdai_cat"&!is.na(key_outcome)){
          if(key_outcome_restriction_baseline1 == "nonmissing"&!is.na(key_outcome_restriction_baseline1)){
            init_dat3 <- init_dat3 %>% filter(!is.na(basdai_cat_init))
          }
          if(key_outcome_restriction_baseline2 == "responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(basdai_cat_init == 0)
          }
          if(key_outcome_restriction_baseline2 == "non-responder"&!is.na(key_outcome_restriction_baseline2)){
            init_dat3 <- init_dat3 %>% filter(basdai_cat_init > 0)
          }
        }
        
        dat_final <- init_dat3 %>% 
          select(-visitdate) %>% 
          mutate(moa = case_when(drug %in% tnf_list ~ "TNF",
                                 drug %in% nonTNF_list ~ "non-TNF",
                                 drug %in% il17_list ~ "IL-17",
                                 drug %in% il23_list ~ "IL-23",
                                 drug %in% il1223_list ~ "IL-1223",
                                 drug %in% tsdmard_list ~ "tsDMARD"))
        
        
        #add other covariates if we don't care about followup
        if(sum(is.na(followup_visit1))!=0 & is.na(any_fu)){
          
          dat_final <- dat_final %>% 
            left_join(.,dat %>% select(id,visitdate,any_of(cov_list))) %>% 
            arrange(id,drug) %>% 
            distinct(id,drug,.keep_all = TRUE) %>% 
            select(-any_of(c("vinddisc_new",
                             "visitdate")))
          
        }
        
        
      }
      
      if(sum(is.na(baseline_visit))!=0){
        # if we don't care about baseline visit:
        # just take initiators and some covariates
        
        dat_final <- init_dat %>% 
          left_join(.,dat %>% select(id, visitdate, 
                                     psa_at_enroll, axial_at_enroll, as_at_enroll, dx_axial_type, any_of(cov_list)),
                    by = c("id", "visitdate")) %>% 
          # note: if a subject initiated a drug before visit date, this subject is bionaive
          mutate(moa = case_when(drug %in% tnf_list ~ "TNF",
                                 drug %in% nonTNF_list ~ "non-TNF",
                                 drug %in% il17_list ~ "IL-17",
                                 drug %in% il23_list ~ "IL-23",
                                 drug %in% il1223_list ~ "IL-1223",
                                 drug %in% tsdmard_list ~ "tsDMARD")        ) %>% 
          select(-c("init","vindadd","vinddisc","vindadd_new","vinddisc_new",
                    "adddt_min","has_adddt","visitdate"))
        
        
        
        
        
        
      }
      
      
      
      if(sum(is.na(followup_visit1))==0){
        
        
        max_fu <- followup_visit1[2]*(365.25/12)
        min_fu <- followup_visit1[1]*(365.25/12)
        
        # get followup data if applicable - default 6m
        dat_final <- dat_final %>% 
          select(-any_of("visitdate")) %>% 
          mutate(  
            # followup dates
            date_fu_min = adddt_imp + min_fu,
            date_fu_max = adddt_imp + max_fu) %>% 
          left_join(., dat %>% select(id, visitdate,mda_cat, vlda_cat, 
                                      cdapsa_cat, basdai_cat), by = "id") %>% 
          mutate(visit_fu = if_else(visitdate >= date_fu_min & 
                                      visitdate <= date_fu_max, 1, 0, 0),
                 diff_visit = abs(as.numeric(visitdate - adddt_imp)))%>% 
          arrange(id, drug) %>% 
          group_by(id, drug) %>% 
          fill(mda_cat_init, .direction = "updown") %>% 
          fill(vlda_cat_init, .direction = "updown") %>% 
          fill(basdai_cat_init, .direction = "updown") %>% 
          fill(cdapsa_cat_init, .direction = "updown") %>% 
          ungroup() %>% 
          filter(visit_fu == 1) %>% 
          rename(.,mda_cat_fu = mda_cat) %>% 
          rename(.,vlda_cat_fu = vlda_cat) %>% 
          rename(.,cdapsa_cat_fu = cdapsa_cat) %>% 
          rename(.,basdai_cat_fu = basdai_cat) %>%
          rename(visitdate_fu = visitdate) %>% 
          mutate(discdt_imp = if_else(is.na(discdt_imp),discdt, discdt_imp)) %>% 
          select(id, adddt_imp, discdt, discdt_imp, vinddisc_new, drug, prev_drug, moa, blvisdt, visitdate_fu, diff_visit, all_of(contains("_init")),all_of(contains("_fu"))) 
        
        # pull covariates at baseline
        
        dat_final <- dat_final %>% 
          left_join(.,dat %>% select(id,visitdate,any_of(cov_list)), by = c("id","blvisdt"="visitdate"))
        
        
        
        # make sure to get closest visit to whatever time specified by followup_visit_multiple
        # default is 6
        # diff_visit should be closest to 6 or whatever number is specified
        if(!is.na(followup_visit_multiple)){
          
          # convert to days
          followup_visit_multiple <- followup_visit_multiple*(365.25/12)
          
          dat_final <- dat_final %>% 
            mutate(diff_fu = abs(diff_visit - followup_visit_multiple)) %>% 
            group_by(id, drug) %>% 
            mutate(min_diff_visit = min(diff_fu,na.rm=TRUE)) %>% 
            ungroup() %>% 
            filter(diff_fu == min_diff_visit)
        }else{
          dat_final <- dat_final %>% 
            arrange(id, visitdate_fu) %>% 
            distinct(id,drug, .keep_all = TRUE) 
        }     
        
        # followup outcome restricting (nonmissing) if applicable
        
        # baseline restriction if applicable
        if(key_outcome == "mda_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(mda_cat_fu))
          }
        }
        if(key_outcome == "vlda_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(vlda_cat_fu))
          }
        }
        if(key_outcome == "cdapsa_cat" & !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(cdapsa_cat_fu))
          }
        }  
        if(key_outcome == "basdai_cat"& !is.na(key_outcome)){
          if(key_outcome_restriction_followup1 == "nonmissing"&!is.na(key_outcome_restriction_followup1)){
            dat_final <- dat_final %>% filter(!is.na(basdai_cat_fu))
          }
        }  
        
      }
      
      # any followup post init
      if(!is.na(any_fu)){
        dat_final <- dat_final %>% 
          left_join(.,dat %>% select(id,visitdate))%>% 
          group_by(id,drug) %>% 
          mutate(max_fu = max(visitdate)) %>% 
          ungroup() %>% 
          mutate(any_fu = if_else(max_fu > adddt_imp, 1, 0, 0)) %>% 
          filter(any_fu == 1) %>% 
          arrange(id,drug) %>% 
          distinct(id,drug,.keep_all = TRUE) %>% 
          select(-any_of(c("vinddisc_new",
                           "max_fu","any_fu","visitdate")))
      }
      if(is.na(key_outcome)){
        dat_final <- dat_final %>% 
          select(-any_of(c(starts_with("mda_cat"),starts_with("vlda_cat"),
                           starts_with("cdapsa_cat"),starts_with("basdai_cat"))))
      }
      dat_final <- dat_final %>% 
        select(-any_of(c("min_diff_visit",
                         "diff_visit",
                         contains("vinddisc"),
                         contains("vindadd"),
                         "closest_visit_indicator",
                         "vinddisc_new",
                         "min_adddt_bio",
                         "max_fu",
                         "any_fu",
                         "visitdate",
                         "min_adddt_bio",
                         "date_fu_max",
                         "date_fu_min",
                         "visit_fu",
                         "hx", 
                         "adddt_hx", 
                         "adddt_imp_new", 
                         "min_adddt_bio")))
      return(dat_final)
    }
  }
  )
}