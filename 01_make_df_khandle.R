######this file makes the data frame for analyses 
# ---- khandle ----

# read dataset
dat <- k_dat

##convert the variable names to lower---- 
names(dat) <- tolower(names(dat))


# select variables that we need for the analysis ----
dat2 <- dat %>%
      dplyr::select(studyid,
             w1_senas_vrmem, w2_senas_vrmem, w3_senas_vrmem,
             w1_senas_exec, w2_senas_exec, w3_senas_exec,
             w1_interview_age, w2_interview_age, w3_interview_age,
             w2_senas_telephone, w3_senas_telephone,
             w1_edu_education, w1_edu_education_text, w1_edu_longcert,
             w1_d_gender, w1_d_race_summary,starts_with("w1_daily_living_adl"),starts_with("w1_phys_gri"),starts_with("w2_daily_living_adl"),starts_with("w2_phys_gri"),
             starts_with("w1_sleep"), starts_with("w2_sleep"), starts_with ("w3_sleep"),starts_with("w1_nihtlbx_depr"),starts_with("w2_nihtlbx_depr"),
             starts_with("w1_income"), starts_with("w2_income"),starts_with("w1_pa_"), w1_phys_waist1,starts_with("w2_pa_"), w2_phys_waist1)

###set all the 88 and 99 as missing
dat2[dat2==99]<-NA
dat2[dat2==88]<-NA

# ##create function to assign 88 and 99 as na 
# re_na<-function(x){ifelse(x==88|x==99,NA,x)}
# ##extract sleep and physical activity variables 
# sleep_var <-names(dat2[grepl("sleep",colnames(dat2))])
# phy_var<-names(dat2[grepl("_pa",colnames(dat2))])
# ##assign na to 88 or 99 for physical activity and sleep variables 
# dat2[,sleep_var]<-as.data.frame(lapply(dat2[,sleep_var],re_na))
# dat2[,phy_var]<-as.data.frame(lapply(dat2[,phy_var],re_na))

###recode sleep variables - use kristen george's definition 
###kristen's defintion as below
##sleep was measured via a questionnaire using a modified version of the pittsburgh 
# sleep quality index24 (psqi). questions assessed components of sleep quality, latency, 
# duration, disturbances, use of sleep medication, and daytime dysfunction. our modified 
# version of the questionnaire omitted questions about typical bedtime, how long it took 
# individuals to fall asleep, and typical wake time. because of this, we could not calculate 
# sleep efficiency (total time asleep/total time in bed) and had to omit this sleep component
# from our modified psqi assessment. participants’ responses were used to create a separate sum 
# score for each of the six sleep components. component scores ranged from 0-3 for five components
# (sleep quality, latency, duration, medication, and daytime dysfunction) and ranged from 0-9 for
# sleep disturbances. a higher score indicated poorer sleep quality. the six component scores were
# then summed to generate a global sleep score ranging from 0-24. of note, a global sleep score of >5 
# on the original psqi is indicative of poor sleep quality. our modified psqi questionnaire used the 
# same score range (0-24), but was weighted differently, so the threshold for poor sleep quality
# may differ slightly

##next recode sleep variables 
dat2<- dat2 %>% mutate (
  
  ##sleep quality 
  w1_sleep_qua= w1_sleep_quality_rate_sleep-1,
  w2_sleep_qua= w2_sleep_quality_rate_sleep-1,
  w3_sleep_qua= w3_sleep_quality_rate_sleep-1,
  
  ##sleep latency
  #during the past month, how often have you had trouble sleeping because you cannot get to sleep within 30 min
  
  w1_sleep_lat= w1_sleep_quality1-1,
  w2_sleep_lat= w2_sleep_quality1-1,
  w3_sleep_lat= w3_sleep_quality1-1,
  
  ##sleep duration 
  w1_sleep_dur= ifelse(w1_sleep_quality_hours_slp_hrs >= 7,0,
                       ifelse(w1_sleep_quality_hours_slp_hrs >= 6 & w1_sleep_quality_hours_slp_hrs < 7,1,
                              ifelse(w1_sleep_quality_hours_slp_hrs >= 5 & w1_sleep_quality_hours_slp_hrs <6,2,3))),
  w2_sleep_dur= ifelse(w2_sleep_quality_hours_slp_hrs >= 7,0,
                       ifelse(w2_sleep_quality_hours_slp_hrs >= 6 & w2_sleep_quality_hours_slp_hrs < 7,1,
                              ifelse(w2_sleep_quality_hours_slp_hrs >= 5 & w2_sleep_quality_hours_slp_hrs <6,2,3))),
  w3_sleep_dur= ifelse(w3_sleep_quality_hours_slp_hrs >= 7,0,
                       ifelse(w3_sleep_quality_hours_slp_hrs >= 6 & w3_sleep_quality_hours_slp_hrs < 7,1,
                              ifelse(w3_sleep_quality_hours_slp_hrs >= 5 & w3_sleep_quality_hours_slp_hrs <6,2,3))),
  
  ##sleep medication
  #during the past month, how often have you taken medicine (prescribed or “over the counter”) to help you sleep?
  
  w1_sleep_med= w1_sleep_quality5-1,
  w1_sleep_med_bin= ifelse(is.na(w1_sleep_med), NA, 
                           ifelse(w1_sleep_med==0, 0,1)),
  w1_sleep_med_bin=as.factor(w1_sleep_med_bin),
  w2_sleep_med= w2_sleep_quality5-1,
  w2_sleep_med_bin= ifelse(is.na(w2_sleep_med), NA, 
                           ifelse(w2_sleep_med==0, 0,1)),
  w2_sleep_med_bin=as.factor(w2_sleep_med_bin),
  w3_sleep_med= w3_sleep_quality5-1,
  w3_sleep_med_bin= ifelse(is.na(w3_sleep_med), NA, 
                           ifelse(w3_sleep_med==0, 0,1)),
  w3_sleep_med_bin=as.factor(w3_sleep_med_bin),
  
  
  ##daytime dysfunction
  w1_sleep_dys= w1_sleep_quality6-1,
  w2_sleep_dys= w2_sleep_quality6-1,
  w3_sleep_dys= w3_sleep_quality6-1,
  
  ##daytime dysfunction
  w1_sleep_dis= w1_sleep_quality2+w1_sleep_quality3+w1_sleep_quality4-3,
  w1_sleep_dis=ifelse(w1_sleep_dis==0,0,
                      ifelse(w1_sleep_dis>0 & w1_sleep_dis <=3,1,
                             ifelse(w1_sleep_dis>3 & w1_sleep_dis <=6,2,3))),
  w2_sleep_dis= w2_sleep_quality2+w2_sleep_quality3+w2_sleep_quality4-3,
  w2_sleep_dis=ifelse(w2_sleep_dis==0,0,
                      ifelse(w2_sleep_dis>0 & w2_sleep_dis <=3,1,
                             ifelse(w2_sleep_dis>3 & w2_sleep_dis <=6,2,3))),
  w3_sleep_dis= w3_sleep_quality2+w3_sleep_quality3+w3_sleep_quality4-3,
  w3_sleep_dis=ifelse(w3_sleep_dis==0,0,
                      ifelse(w3_sleep_dis>0 & w3_sleep_dis <=3,1,
                             ifelse(w3_sleep_dis>3 & w3_sleep_dis <=6,2,3))),
  
  #####sleep apnea 
  w1_sleep_obs=ifelse (w1_sleep_quality_observed %in% c(88,99),NA, 
                       ifelse (w1_sleep_quality_observed==2, 0,w1_sleep_quality_observed)),
  w2_sleep_obs=ifelse (w2_sleep_quality_observed %in% c(88,99),NA, 
                       ifelse (w2_sleep_quality_observed==2, 0,w2_sleep_quality_observed)),
  w3_sleep_obs=ifelse (w3_sleep_quality_observed %in% c(88,99),NA, 
                       ifelse (w3_sleep_quality_observed==2, 0,w3_sleep_quality_observed)),
  w1_sleep_tired=ifelse (w1_sleep_quality_tired %in% c(88,99),NA, 
                         ifelse (w1_sleep_quality_tired==2, 0,w1_sleep_quality_tired)),
  w2_sleep_tired=ifelse (w2_sleep_quality_tired %in% c(88,99),NA, 
                         ifelse (w2_sleep_quality_tired==2, 0,w2_sleep_quality_tired)),
  w3_sleep_tired=ifelse (w3_sleep_quality_tired %in% c(88,99),NA, 
                         ifelse (w3_sleep_quality_tired==2, 0,w3_sleep_quality_tired)),
  w1_sleep_snore=ifelse (w1_sleep_quality_snore %in% c(88,99),NA, 
                         ifelse (w1_sleep_quality_snore==2, 0,w1_sleep_quality_snore)),
  w2_sleep_snore=ifelse (w2_sleep_quality_snore %in% c(88,99),NA, 
                         ifelse (w2_sleep_quality_snore==2, 0,w2_sleep_quality_snore)),
  w3_sleep_snore=ifelse (w3_sleep_quality_snore %in% c(88,99),NA, 
                         ifelse (w3_sleep_quality_snore==2, 0,w3_sleep_quality_snore))) %>%
  rowwise() %>%
  mutate (w1_sleep_all= sum(w1_sleep_qua,w1_sleep_lat,w1_sleep_dur,w1_sleep_med,w1_sleep_dys,w1_sleep_dis),
          w2_sleep_all= sum(w2_sleep_qua,w2_sleep_lat,w2_sleep_dur,w2_sleep_med,w2_sleep_dys,w2_sleep_dis),
          w3_sleep_all= sum(w3_sleep_qua,w3_sleep_lat,w3_sleep_dur,w3_sleep_med,w3_sleep_dys,w3_sleep_dis),
          w1_sleep_all_5c= sum(w1_sleep_qua,w1_sleep_lat,w1_sleep_dur, w1_sleep_dys,w1_sleep_dis),
          w1_sleep_apnea= sum(w1_sleep_obs,w1_sleep_tired,w1_sleep_snore),
          w2_sleep_apnea= sum(w2_sleep_obs,w2_sleep_tired,w2_sleep_snore),
          w3_sleep_apnea= sum(w3_sleep_obs,w3_sleep_tired,w3_sleep_snore)) %>% 
  mutate (w1_sleep_hrs=ifelse(w1_sleep_quality_hours_slp_hrs<=4, 4,
                       ifelse(w1_sleep_quality_hours_slp_hrs>=10, 10,w1_sleep_quality_hours_slp_hrs)), 
          w2_sleep_hrs=ifelse(w2_sleep_quality_hours_slp_hrs<=4, 4,
                       ifelse(w2_sleep_quality_hours_slp_hrs>=10, 10,w2_sleep_quality_hours_slp_hrs)), 
          w3_sleep_hrs=ifelse(w3_sleep_quality_hours_slp_hrs<=4, 4,
                       ifelse(w3_sleep_quality_hours_slp_hrs>=10, 10,w3_sleep_quality_hours_slp_hrs)))



#long format sleep variables 

sleep_qua_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_qua"))%>%
  pivot_longer(cols = w1_sleep_qua:w3_sleep_qua, names_to = "wave", values_to = "sleep_qua" )%>%
  mutate(wave = str_replace(wave, "_sleep_qua", "")) 
sleep_lat_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_lat"))%>%
  pivot_longer(cols = w1_sleep_lat:w3_sleep_lat, names_to = "wave", values_to = "sleep_lat" )%>%
  mutate(wave = str_replace(wave, "_sleep_lat", "")) 
sleep_dur_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_dur"))%>%
  pivot_longer(cols = w1_sleep_dur:w3_sleep_dur, names_to = "wave", values_to = "sleep_dur" )%>%
  mutate(wave = str_replace(wave, "_sleep_dur", "")) 
sleep_med_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_med"))%>%
  pivot_longer(cols = w1_sleep_med:w3_sleep_med, names_to = "wave", values_to = "sleep_med" )%>%
  mutate(wave = str_replace(wave, "_sleep_med", "")) 
sleep_dys_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_dys"))%>%
  pivot_longer(cols = w1_sleep_dys:w3_sleep_dys, names_to = "wave", values_to = "sleep_dys" )%>%
  mutate(wave = str_replace(wave, "_sleep_dys", "")) 
sleep_dis_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_dis"))%>%
  pivot_longer(cols = w1_sleep_dis:w3_sleep_dis, names_to = "wave", values_to = "sleep_dis" )%>%
  mutate(wave = str_replace(wave, "_sleep_dis", "")) 
sleep_all_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_all"))%>%
  pivot_longer(cols = w1_sleep_all:w3_sleep_all, names_to = "wave", values_to = "sleep_all" )%>%
  mutate(wave = str_replace(wave, "_sleep_all", "")) 
sleep_obs_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_obs"))%>%
  pivot_longer(cols = w1_sleep_obs:w3_sleep_obs, names_to = "wave", values_to = "sleep_obs" )%>%
  mutate(wave = str_replace(wave, "_sleep_obs", "")) 
sleep_tired_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_tired"))%>%
  pivot_longer(cols = w1_sleep_tired:w3_sleep_tired, names_to = "wave", values_to = "sleep_tired" )%>%
  mutate(wave = str_replace(wave, "_sleep_tired", "")) 
sleep_snore_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_snore"))%>%
  pivot_longer(cols = w1_sleep_snore:w3_sleep_snore, names_to = "wave", values_to = "sleep_snore" )%>%
  mutate(wave = str_replace(wave, "_sleep_snore", "")) 
sleep_apnea_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_apnea"))%>%
  pivot_longer(cols = w1_sleep_apnea:w3_sleep_apnea, names_to = "wave", values_to = "sleep_apnea" )%>%
  mutate(wave = str_replace(wave, "_sleep_apnea", "")) 

sleep_hrs_long <- dat2 %>% dplyr::select(studyid,ends_with("sleep_hrs"))%>%
  pivot_longer(cols = w1_sleep_hrs:w3_sleep_hrs, names_to = "wave", values_to = "sleep_hrs" )%>%
  mutate(wave = str_replace(wave, "_sleep_hrs", "")) 


##merge all sleep variables into one dataset 
sleep_long<- sleep_qua_long %>% left_join (sleep_lat_long) %>% 
  left_join (sleep_lat_long) %>% 
  left_join (sleep_dur_long) %>% 
  left_join (sleep_med_long) %>% 
  left_join (sleep_dys_long) %>% 
  left_join (sleep_dis_long) %>%
  left_join (sleep_all_long) %>%
  left_join (sleep_obs_long ) %>%
  left_join (sleep_tired_long) %>%
  left_join (sleep_snore_long) %>%
  left_join (sleep_apnea_long)%>%
  left_join (sleep_hrs_long)

# long format vm (executive function and verbal memory)
vm_long <- dat2 %>%
  dplyr::select(studyid, w1_senas_vrmem, w2_senas_vrmem, w3_senas_vrmem) %>%
  pivot_longer(cols = w1_senas_vrmem:w3_senas_vrmem, 
               names_to = "wave", 
               values_to = "vm") %>%
  mutate(wave = str_replace(wave, "_senas_vrmem", ""))


# long format ef 
ef_long <- dat2 %>%
  dplyr::select(studyid,  w1_senas_exec, w2_senas_exec, w3_senas_exec) %>%
  pivot_longer(cols = w1_senas_exec:w3_senas_exec, 
               names_to = "wave", 
               values_to = "ef") %>%
  mutate(wave = str_replace(wave, "_senas_exec", ""))


# long format age 
age_long <- dat2 %>%
  dplyr::select(studyid, w1_interview_age, w2_interview_age, w3_interview_age) %>%
  pivot_longer(cols = w1_interview_age:w3_interview_age, 
               names_to = "wave", 
               values_to = "age") %>%
  mutate(wave = str_replace(wave, "_interview_age", ""))

# baseline age
base_age <- dat2 %>% dplyr::select(studyid, "base_age" = w1_interview_age)

# long format phone indicator
phone_long <- dat2 %>%
  dplyr::select(studyid, w2_senas_telephone, w3_senas_telephone) %>%
  pivot_longer(cols = w2_senas_telephone:w3_senas_telephone, 
               names_to = "wave", 
               values_to = "phone_ind") %>%
  mutate(wave = str_replace(wave, "_senas_telephone", ""),
         phone_ind2 = case_when(phone_ind == "" ~ NA_real_,
                                phone_ind == "N" ~ 0, 
                                phone_ind == "Y" ~ 1))





# recode covariates
covars <- dat2  %>%
  filter(w1_d_race_summary != "native american") %>%
  mutate(
    educ_cat = case_when(
      w1_edu_education == 1 ~ "some college but no degree",
      w1_edu_education == 2 ~ "associate's degree",
      w1_edu_education %in% c(3,4,5)  ~ "bachelor's degree",
      w1_edu_education == 88 ~ NA_character_,
      w1_edu_education == 99 ~ NA_character_,
      w1_edu_education == 0 ~ "high school or lower"
    ),
    w1_d_gender = as.factor(ifelse(w1_d_gender == 1, "male", "female")),
    w1_d_gender = relevel(w1_d_gender, ref = "male"),
    w1_depression_raw=w1_nihtlbx_depr_raw,
    w1_depression=w1_nihtlbx_depr_theta,
    w2_depression_raw=w2_nihtlbx_depr_raw,
    w2_depression=w2_nihtlbx_depr_theta,
    adl1 = ifelse(w1_daily_living_adl1 >= 1 & w1_daily_living_adl1 <= 4, w1_daily_living_adl1, NA),
    adl2 = ifelse(w1_daily_living_adl2 >= 1 & w1_daily_living_adl2 <= 4, w1_daily_living_adl2, NA),
    adl3 = ifelse(w1_daily_living_adl3 >= 1 & w1_daily_living_adl3 <= 4, w1_daily_living_adl3, NA),
    adl4 = ifelse(w1_daily_living_adl4 >= 1 & w1_daily_living_adl4 <= 4, w1_daily_living_adl4, NA),
    adl5 = ifelse(w1_daily_living_adl5 >= 1 & w1_daily_living_adl5 <= 4, w1_daily_living_adl5, NA),
    adl6 = ifelse(w1_daily_living_adl6 >= 1 & w1_daily_living_adl6 <= 4, w1_daily_living_adl6, NA),
    adl7 = ifelse(w1_daily_living_adl7 >= 1 & w1_daily_living_adl7 <= 4, w1_daily_living_adl7, NA),
    adl8 = ifelse(w1_daily_living_adl8 >= 1 & w1_daily_living_adl8 <= 4, w1_daily_living_adl8, NA),
    adl9 = ifelse(w1_daily_living_adl9 >= 1 & w1_daily_living_adl9 <= 4, w1_daily_living_adl9, NA),
    w2_adl1 = ifelse(w2_daily_living_adl1 >= 1 & w2_daily_living_adl1 <= 4, w2_daily_living_adl1, NA),
    w2_adl2 = ifelse(w2_daily_living_adl2 >= 1 & w2_daily_living_adl2 <= 4, w2_daily_living_adl2, NA),
    w2_adl3 = ifelse(w2_daily_living_adl3 >= 1 & w2_daily_living_adl3 <= 4, w2_daily_living_adl3, NA),
    w2_adl4 = ifelse(w2_daily_living_adl4 >= 1 & w2_daily_living_adl4 <= 4, w2_daily_living_adl4, NA),
    w2_adl5 = ifelse(w2_daily_living_adl5 >= 1 & w2_daily_living_adl5 <= 4, w2_daily_living_adl5, NA),
    w2_adl6 = ifelse(w2_daily_living_adl6 >= 1 & w2_daily_living_adl6 <= 4, w2_daily_living_adl6, NA),
    w2_adl7 = ifelse(w2_daily_living_adl7 >= 1 & w2_daily_living_adl7 <= 4, w2_daily_living_adl7, NA),
    w2_adl8 = ifelse(w2_daily_living_adl8 >= 1 & w2_daily_living_adl8 <= 4, w2_daily_living_adl8, NA),
    w2_adl9 = ifelse(w2_daily_living_adl9 >= 1 & w2_daily_living_adl9 <= 4, w2_daily_living_adl9, NA),
    income_num = case_when(w1_income_range == 1 ~ 10000,
                           w1_income_range == 2 ~ 15000, 
                           w1_income_range == 3 ~ 20000, 
                           w1_income_range == 4 ~ 25000, 
                           w1_income_range == 5 ~ 35000, 
                           w1_income_range == 6 ~ 45000,
                           w1_income_range == 7 ~ 55000,
                           w1_income_range == 8 ~ 65000,
                           w1_income_range == 9 ~ 75000,
                           w1_income_range == 10 ~ 100000,
                           w1_income_range == 11 ~ 125000,
                           w1_income_range == 12 ~ 150000,
                           w1_income_range == 13 ~ 175000, 
                           ((w1_income_range == 99 | w1_income_range == 88) & w1_income_est == 1) ~ 55000, 
                           ((w1_income_range == 99 | w1_income_range == 88) & w1_income_est == 2) ~ 100000 ),
    log_income=log(income_num),
    w2_income_num = case_when(w2_income_range == 1 ~ 10000,
                              w2_income_range == 2 ~ 15000, 
                              w2_income_range == 3 ~ 20000, 
                              w2_income_range == 4 ~ 25000, 
                              w2_income_range == 5 ~ 35000, 
                              w2_income_range == 6 ~ 45000,
                              w2_income_range == 7 ~ 55000,
                              w2_income_range == 8 ~ 65000,
                              w2_income_range == 9 ~ 75000,
                              w2_income_range == 10 ~ 100000,
                              w2_income_range == 11 ~ 125000,
                              w2_income_range == 12 ~ 150000,
                              w2_income_range == 13 ~ 175000, 
                              ((w2_income_range == 99 | w2_income_range == 88) & w2_income_est == 1) ~ 55000, 
                              ((w2_income_range == 99 | w2_income_range == 88) & w2_income_est == 2) ~ 100000 ),
    w2_log_income=log(w2_income_num),
    w1_pa_lt_ex_rev=5-w1_pa_lt_ex,
    w1_pa_lt_hse_rev=5-w1_pa_lt_hse,
    w1_pa_vig_ex_rev=5-w1_pa_vig_ex,
    w1_pa_vig_hse_rev=5-w1_pa_vig_hse,
    w1_pa = w1_pa_lt_ex_rev+w1_pa_lt_hse_rev+w1_pa_vig_ex_rev+w1_pa_vig_hse_rev,
    w2_pa_lt_ex_rev=5-w2_pa_lt_ex,
    w2_pa_lt_hse_rev=5-w2_pa_lt_hse,
    w2_pa_vig_ex_rev=5-w2_pa_vig_ex,
    w2_pa_vig_hse_rev=5-w2_pa_vig_hse,
    w2_pa = w2_pa_lt_ex_rev+w2_pa_lt_hse_rev+w2_pa_vig_ex_rev+w2_pa_vig_hse_rev,
    w1_cd= ifelse(w1_phys_waist1==888.8| w1_phys_waist1==5.1, na,
           ifelse(w1_d_race_summary=="Asian" & w1_d_gender=="male" & w1_phys_waist1>=90,1,
           ifelse(w1_d_race_summary=="Asian" & w1_d_gender=="female" & w1_phys_waist1>=80,1,
           ifelse(!w1_d_race_summary=="Asian" & w1_d_gender=="male" & w1_phys_waist1>=102,1,
           ifelse(!w1_d_race_summary=="Asian" & w1_d_gender=="female" & w1_phys_waist1>=88,1,0))))),
    w1_cd=as.factor(w1_cd),
    w2_cd= ifelse(w2_phys_waist1==888.8| w2_phys_waist1==5.1, na,
          ifelse(w1_d_race_summary=="Asian" & w1_d_gender=="male" & w2_phys_waist1>=90,1,
           ifelse(w1_d_race_summary=="Asian" & w1_d_gender=="female" & w2_phys_waist1>=80,1,
           ifelse(!w1_d_race_summary=="Asian" & w1_d_gender=="male" & w2_phys_waist1>=102,1,
           ifelse(!w1_d_race_summary=="Asian" & w1_d_gender=="female" & w2_phys_waist1>=88,1,0))))),
    w2_cd=as.factor(w2_cd),
    #####lost to follow up cat
    lost_w2_cat=ifelse(w2_senas_telephone=="",0,1),
    lost_w3_cat=ifelse(w2_senas_telephone=="" & w3_senas_telephone=="", NA,
                ifelse(! w2_senas_telephone=="" & w3_senas_telephone=="", 0, 1))
    #lost_cat=ifelse(lost_w2_cat==0|lost_w3_cat==0,0,1)
  )%>%
  mutate (lost_cat=ifelse(lost_w2_cat==0|lost_w3_cat==0, 0,1)) %>%
  mutate (lost_cat=factor(lost_cat, levels=c(0,1), labels=c("Yes", "No"))) %>% 
#####based on Maria's suggestion, if w2 is missing, then use their w1 score and then name it as the most recent vailable data 
  rowwise() %>%
  mutate(adl = sum(adl1, adl2, adl3, adl4, adl5, adl6, adl7, adl8, adl9)/9,
         w2_adl = sum(w2_adl1, w2_adl2, w2_adl3, w2_adl4, w2_adl5, w2_adl6, w2_adl7, w2_adl8, w2_adl9)/9) %>%
  dplyr::select(studyid, starts_with("w1_sleep"),starts_with("w2_sleep"),
                w1_depression,w1_depression_raw,w1_pa,income_num,w1_cd,log_income,w2_senas_exec,
                w2_depression,w2_depression_raw,w2_pa,w2_income_num,w2_cd,w2_log_income,
                w3_senas_exec,w2_senas_vrmem,w1_senas_exec,w1_senas_vrmem,
                w3_senas_exec,w3_senas_vrmem, lost_w2_cat,lost_w3_cat,lost_cat,
                'income'=w1_income_est,
                'edu' = educ_cat,
                'gender' = w1_d_gender, 
                'race' = w1_d_race_summary, 
                'adl' = adl)

# calculate mean age at baseline to center
mean_base_age <- round(mean(base_age$base_age, na.rm = TRUE),0)

# join all long datasets on id and wave
# center age and baseline age
# make years since baseline variable
# make first assessment indicator = 1 if wave 1
dat2_long <- vm_long %>%
  left_join(ef_long) %>%
  left_join(age_long) %>%
  left_join(base_age,  by="studyid") %>%
  left_join(phone_long) %>%
  left_join(covars)%>% 
  left_join(sleep_long)%>%
  dplyr::select(-phone_ind) %>%
  mutate(age_c = age - mean_base_age,
         base_age_c = base_age - mean_base_age,
         years_since_base = age_c - base_age_c,
         first_assess = as.factor(ifelse(wave == "w1", 1, 0)),
         phone_ind2 = as.factor(ifelse(wave == "w1", 0, phone_ind2)))%>%    
  mutate(gender = as.factor(gender),
         gender = relevel(gender, ref = "male"),
         edu = factor(edu, 
                      levels = c("high school or lower",
                                 "some college but no degree",
                                 "associate's degree",
                                 "bachelor's degree")),
         race = factor(race, 
                       levels = c("White", 
                                  "Black", 
                                  "LatinX", 
                                  "Asian"), labels=c("White", 
                                                     "Black", 
                                                     "Latino", 
                                                     "Asian")))




#saveRDS(dat2_long, 'results/01_data/khandle_long.rds')


######create two samples: sample 1: with missing covariates- for this sample, i will remove missing outcomes at baseline and 
######then do multiple imputations; for sample 2, i will remove both missing exposures, covariates, and outcomes and then do complete 
######case analysis 

#############################################sample 1: this will be my primary analytical sample###########################################################################################################
##remove wave 1 ef and vm na
dat_analytic <-dat2_long %>%  mutate(miss_cof=ifelse(wave== "w1" & (is.na(ef)|is.na(vm)),1,0)) %>% 
            group_by(studyid) %>% 
            dplyr::summarise(sum_miss_cof=sum(miss_cof))%>% ungroup()%>% 
            right_join(dat2_long)%>% 
            mutate(miss_cof_cat=ifelse(sum_miss_cof==1,1,0))%>% 
            filter (miss_cof_cat==0) %>% 
            mutate(study="Khandle")



mean_vm<-mean(dat_analytic$vm[dat_analytic$wave=="w1"])
sd_vm <-sd(dat_analytic$vm[dat_analytic$wave=="w1"])

mean_ef<-mean(dat_analytic$ef[dat_analytic$wave=="w1"])
sd_ef <-sd(dat_analytic$ef[dat_analytic$wave=="w1"])
##z-standardized cognitive function scores 
dat_analytic$ef_z<- (dat_analytic$ef - mean_ef)/(sd_ef)
dat_analytic$vm_z<- (dat_analytic$vm - mean_vm)/(sd_vm)







###save the analytical datasets
saveRDS(dat_analytic, "results/01_data/dat_analytic_khandle.RDS")


















