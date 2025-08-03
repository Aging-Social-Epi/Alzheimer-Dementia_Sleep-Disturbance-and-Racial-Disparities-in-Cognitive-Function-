
# cross_mod<-function(sleep_var,y){
#   
#  imp_w1<- imp%>% filter(wave=="w1") %>%group_split(.imp)
#   
#   
#   
#   ##cross-sectional#################################################################################################################
#   
#     f0 <-paste(y,"~", sleep_var,"+", "base_age_c+ gender + race ")
#     f1 <-paste(y,"~", sleep_var,"+", "base_age_c+gender + race +log(income_num)+ edu")
#     f2 <-paste(y,"~", sleep_var,"+", "base_age_c+gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd")
#     f3 <-paste(y,"~", sleep_var, "*race","+", "base_age_c+ gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd")
# 
#     
#     m0_domain <-  imp_w1 %>%  map(., function(x) lm(formula=f0,  data=x))
#     m1_domain  <-  imp_w1 %>% map(., function(x) lm(formula=f1,  data=x))
#     m2_domain  <-  imp_w1 %>%  map(., function(x) lm(formula=f2,  data=x))
#     m3_domain  <-  imp_w1 %>%  map(., function(x) lm(formula=f3,  data=x))
# 
#     
#     mod0_domain.mi <-summary(pool(m0_domain), conf.int=TRUE)
#     mod1_domain.mi <-summary(pool(m1_domain), conf.int=TRUE)
#     mod2_domain.mi <-summary(pool(m2_domain), conf.int=TRUE)
#     mod3_domain.mi <-summary(pool(m3_domain), conf.int=TRUE)
# 
#     
#     
#     
#     res = list(main=      list(mod0_domain.mi =mod0_domain.mi,
#                                mod1_domain.mi =mod1_domain.mi,
#                                mod2_domain.mi =mod2_domain.mi,
#                                mod3_domain.mi= mod3_domain.mi))
#     
#     return(res)  
#   } 
#   


model_level <- function(sleep_var,y, off){
  # 
  # f1 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race + (age_c|studyid)")
  # f2 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+(age_c|studyid)")
  # f3 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(age_c|studyid)")
  # f4 <-paste(y,"~", sleep_var,"*race","+", "age_c+phone_ind2 + gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(age_c|studyid)")
  # f5 <-paste(y,"~", sleep_var,"*gender","+", "age_c+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(age_c|studyid)")
  
  
  f1 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race + (1|studyid)")
  f2 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+(1|studyid)")
  f3 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid)")
  f4 <-paste(y,"~", sleep_var,"*race","+", "age_c+phone_ind2 + gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid)")
  f5 <-paste(y,"~", sleep_var,"*gender","+", "age_c+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid)")
  
  
  
  m1_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m2_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m3_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m4_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m5_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  
  m6_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),weights=ipcw, data=x))
  m7_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,data=x))
  m8_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,data=x))
  m9_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,data=x))
  m10_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,data=x))
  
  

 
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 4")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 5")
  
  
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod7_domain.mi <-as.data.frame(summary(pool(m7_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod8_domain.mi <-as.data.frame(summary(pool(m8_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  mod9_domain.mi <-as.data.frame(summary(pool(m9_domain), conf.int=TRUE)) %>% mutate (Model="Model 4_weighted")
  mod10_domain.mi <-as.data.frame(summary(pool(m10_domain), conf.int=TRUE)) %>% mutate (Model="Model 5_weighted")
  
  
  
  
  

  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,  mod4_domain.mi,  mod5_domain.mi,
                       mod6_domain.mi,   mod7_domain.mi,  mod8_domain.mi,  mod9_domain.mi,  mod10_domain.mi) %>% 
                mutate(sleep=sleep_var)
  
  
  mod_level <<-rbind (df_results, mod_level)
  
  return(mod_level)
  
} 



# impc_long$studyid<-as.numeric (impc_long$studyid)
# 
# predictions <- lapply(1:5, function(i) {
#   m <- lm(ef_z ~ years_since_base+base_age_c+phone_ind2 + gender + race + (years_since_base|studyid), data = impc_long,
#           offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"))
#   ggpredict(m, "years_since_base")
# })
# pool_predictions(predictions)


################################time since baseline as the time scale####################################

model_decline <- function(sleep_var,y, off){
  
  f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base + race*years_since_base+(1|studyid)")
  f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2+ gender*years_since_base + race*years_since_base +log_income*years_since_base+ edu*years_since_base+(1|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base + years_since_base*race +log_income*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")
  f4 <-paste(y,"~", sleep_var, "*years_since_base","*race","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base  +log_income*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")
  f5 <-paste(y,"~", sleep_var,"*gender", "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + race*years_since_base  +log_income*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")

  ###model did not converge --:: remove interaction between time and covariate 
  
  # f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race+(years_since_base|studyid)")
  # f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race+log(income_num)+ edu+(years_since_base|studyid)")
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  # f4 <-paste(y,"~", sleep_var,"*race", "*years_since_base","+", "base_age_c+phone_ind2 + gender  +log(income_num)+ edu+w1_depression*+w1_pa+w1_cd+(years_since_base|studyid)")
  # f5 <-paste(y,"~", sleep_var,"*gender", "*years_since_base","+", "base_age_c+phone_ind2 + race  +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")

  
  m1_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m2_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m3_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m4_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m5_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  m6_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, weights=ipcw, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m7_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m8_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m9_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m10_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  
  
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 4")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 5")
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod7_domain.mi <-as.data.frame(summary(pool(m7_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod8_domain.mi <-as.data.frame(summary(pool(m8_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  mod9_domain.mi <-as.data.frame(summary(pool(m9_domain), conf.int=TRUE)) %>% mutate (Model="Model 4_weighted")
  mod10_domain.mi <-as.data.frame(summary(pool(m10_domain), conf.int=TRUE)) %>% mutate (Model="Model 5_weighted")
  
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,  mod4_domain.mi,  mod5_domain.mi,
                       mod6_domain.mi,   mod7_domain.mi,  mod8_domain.mi,  mod9_domain.mi,  mod10_domain.mi) %>% 
    mutate(sleep=sleep_var)
  
  
  mod_decline <<-rbind (df_results, mod_decline)
  
  return(mod_decline)
} 



decline_predict <- function(sleep_var,y,  off,grouping){
  

  
 # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2+ gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2+ gender*years_since_base + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+(1|studyid)")
  
  
  dat = readRDS('results/01_data/dat_analytic_khandle.RDS')
  dat_raw = dat %>%  filter (wave=="w1")
  
  if(grouping == "quartile"){
    fun = function(x) quantile(x,c(.25,.5,.75))
  } else if(grouping == "sd"){
    fun = function(x) c(mean(x)-sd(x),mean(x),mean(x)+sd(x))
  }
  
  if(sleep_var == "w1_sleep_all"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_all))  %>% summarise(fun(w1_sleep_all)) %>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Global Sleep Score"
  } else if(sleep_var == "w1_sleep_qua"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_qua))  %>% summarise(fun(w1_sleep_qua))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Subjective sleep quality"
  } else if(sleep_var == "w1_sleep_apnea") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_apnea))  %>% summarise(fun(w1_sleep_apnea))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Apnea"
  }else if(sleep_var == "w1_sleep_dur") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dur))  %>% summarise(fun(w1_sleep_dur))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Duration"
  }else if(sleep_var == "w1_sleep_med") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_med))  %>% summarise(fun(w1_sleep_med))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Medication Used"
  }else if(sleep_var == "w1_sleep_dys") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dys))  %>% summarise(fun(w1_sleep_dys))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Dysfunction"
  }else if(sleep_var == "w1_sleep_dis") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dis))  %>% summarise(fun(w1_sleep_dis))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Disturbance"
  }else if(sleep_var == "w1_sleep_lat") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_lat))  %>% summarise(fun(w1_sleep_lat))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Latency"
  }
  
  

  predictions_df <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_long[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",paste0 (sleep_var, paste0("[",paste0(sum %>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))))
    })
  

  p_df = as.data.frame(pool_predictions_manual(predictions_df))  %>% mutate(sleep=sleep_var)
  
  mod_p_df <<- rbind(p_df,mod_p_df)
  
  return(mod_p_df)
}



decline_predict_weighted <- function(sleep_var,y,  off,grouping){
  
  
  
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2+ gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2+ gender*years_since_base + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+(1|studyid)")
  
  
  dat = readRDS('results/01_data/dat_analytic_khandle.RDS')
  dat_raw = dat %>%  filter (wave=="w1")
  
  if(grouping == "quartile"){
    fun = function(x) quantile(x,c(.25,.5,.75))
  } else if(grouping == "sd"){
    fun = function(x) c(mean(x)-sd(x),mean(x),mean(x)+sd(x))
  }
  
  if(sleep_var == "w1_sleep_all"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_all))  %>% summarise(fun(w1_sleep_all)) %>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Global Sleep Score"
  } else if(sleep_var == "w1_sleep_qua"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_qua))  %>% summarise(fun(w1_sleep_qua))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Subjective sleep quality"
  } else if(sleep_var == "w1_sleep_apnea") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_apnea))  %>% summarise(fun(w1_sleep_apnea))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Apnea"
  }else if(sleep_var == "w1_sleep_dur") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dur))  %>% summarise(fun(w1_sleep_dur))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Duration"
  }else if(sleep_var == "w1_sleep_med") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_med))  %>% summarise(fun(w1_sleep_med))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Medication Used"
  }else if(sleep_var == "w1_sleep_dys") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dys))  %>% summarise(fun(w1_sleep_dys))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Dysfunction"
  }else if(sleep_var == "w1_sleep_dis") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dis))  %>% summarise(fun(w1_sleep_dis))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Disturbance"
  }else if(sleep_var == "w1_sleep_lat") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_lat))  %>% summarise(fun(w1_sleep_lat))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Latency"
  }
  
  
  
  predictions_df <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=imp_long[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",paste0 (sleep_var, paste0("[",paste0(sum %>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))))
  })
  
  
  p_df = as.data.frame(pool_predictions_manual(predictions_df))  %>% mutate(sleep=sleep_var)
  
  mod_p_df_weighted <<- rbind(p_df,mod_p_df_weighted)
  
  return(mod_p_df_weighted)
}


###current age as the timescale 

model_decline_age <- function(sleep_var,y, off){
  f1 <-paste(y,"~", sleep_var, "*age_c","+", "phone_ind2 + gender*age_c + race*age_c+(1|studyid)")
  f2 <-paste(y,"~", sleep_var, "*age_c","+", "phone_ind2+ gender*age_c+ race*age_c +log(income_num)*age_c+ edu*age_c+(1|studyid)")
  f3 <-paste(y,"~", sleep_var, "*age_c","+", "phone_ind2 + gender*age_c + race*age_c +log(income_num)*age_c+ edu*age_c+w1_depression*age_c+w1_pa*age_c+w1_cd*age_c+(1|studyid)")
  f4 <-paste(y,"~", sleep_var,"*race", "*age_c","+", "phone_ind2 + gender*age_c  +log(income_num)*age_c+ edu*age_c+w1_depression*age_c+w1_pa*age_c+w1_cd*age_c+(1|studyid)")
  f5 <-paste(y,"~", sleep_var,"*gender", "*age_c","+", "phone_ind2 + race*age_c +log(income_num)*age_c+ edu*age_c+w1_depression*age_c+w1_pa*age_c+w1_cd*age_c+(1|studyid)")
  ###model did not converge --:: remove interaction between time and covariate 
  
  # f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race+(years_since_base|studyid)")
  # f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race+log(income_num)+ edu+(years_since_base|studyid)")
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  # f4 <-paste(y,"~", sleep_var,"*race", "*years_since_base","+", "base_age_c+phone_ind2 + gender  +log(income_num)+ edu+w1_depression*+w1_pa+w1_cd+(years_since_base|studyid)")
  # f5 <-paste(y,"~", sleep_var,"*gender", "*years_since_base","+", "base_age_c+phone_ind2 + race  +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  
  
  m1_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m2_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m3_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m4_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m5_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  m6_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, weights=ipcw, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m7_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m8_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m9_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m10_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  
  
  
  
  
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 4")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 5")
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod7_domain.mi <-as.data.frame(summary(pool(m7_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod8_domain.mi <-as.data.frame(summary(pool(m8_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  mod9_domain.mi <-as.data.frame(summary(pool(m9_domain), conf.int=TRUE)) %>% mutate (Model="Model 4_weighted")
  mod10_domain.mi <-as.data.frame(summary(pool(m10_domain), conf.int=TRUE)) %>% mutate (Model="Model 5_weighted")
  
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,  mod4_domain.mi,  mod5_domain.mi,
                       mod6_domain.mi,   mod7_domain.mi,  mod8_domain.mi,  mod9_domain.mi,  mod10_domain.mi) %>% 
    mutate(sleep=sleep_var)
  
  
  mod_decline_age <<-rbind (df_results, mod_decline_age)
  
  return(mod_decline_age)
} 



decline_predict_age_weighted <- function(sleep_var,y,  off,grouping){
  
  
  
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2+ gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  f3 <-paste(y,"~", sleep_var, "*age_c","+", "phone_ind2 + gender*age_c + race*age_c +log(income_num)*age_c+ edu*age_c+w1_depression*age_c+w1_pa*age_c+w1_cd*age_c+(1|studyid)")
  
  
  dat = readRDS('results/01_data/dat_analytic_khandle.RDS')
  dat_raw = dat %>%  filter (wave=="w1")
  
  if(grouping == "quartile"){
    fun = function(x) quantile(x,c(.25,.5,.75))
  } else if(grouping == "sd"){
    fun = function(x) c(mean(x)-sd(x),mean(x),mean(x)+sd(x))
  }
  
  if(sleep_var == "w1_sleep_all"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_all))  %>% summarise(fun(w1_sleep_all)) %>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Global Sleep Score"
  } else if(sleep_var == "w1_sleep_qua"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_qua))  %>% summarise(fun(w1_sleep_qua))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Subjective sleep quality"
  } else if(sleep_var == "w1_sleep_apnea") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_apnea))  %>% summarise(fun(w1_sleep_apnea))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Apnea"
  }else if(sleep_var == "w1_sleep_dur") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dur))  %>% summarise(fun(w1_sleep_dur))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Duration"
  }else if(sleep_var == "w1_sleep_med") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_med))  %>% summarise(fun(w1_sleep_med))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Medication Used"
  }else if(sleep_var == "w1_sleep_dys") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dys))  %>% summarise(fun(w1_sleep_dys))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Dysfunction"
  }else if(sleep_var == "w1_sleep_dis") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dis))  %>% summarise(fun(w1_sleep_dis))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Disturbance"
  }else if(sleep_var == "w1_sleep_lat") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_lat))  %>% summarise(fun(w1_sleep_lat))%>% as.data.frame()
    names(sum) = c("w1_sleep_var")
    sleep_var_name = "Sleep Latency"
  }
  
  
  
  predictions_df <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=imp_long[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("age_c",paste0 (sleep_var, paste0("[",paste0(sum %>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
  })
  
  
  p_df = as.data.frame(pool_predictions_manual(predictions_df))  %>% mutate(sleep=sleep_var)
  
  mod_p_df_age_weighted <<- rbind(p_df,mod_p_df_age_weighted)
  
  return(mod_p_df_age_weighted)
}




























################################time since baseline as the time scale:  stratify by race ####################################################################

# 
model_decline_race <- function(sleep_var,y, df, off, race_name){

  # f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender +(years_since_base|studyid)")
  # f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender +log(income_num)+ edu+(years_since_base|studyid)")
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")

  f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2+ gender*years_since_base +(1|studyid)")
  f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+(1|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")
  
  m1_domain  <- df  %>%
    map(., function(x) lmer(formula=f1, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m2_domain  <- df  %>%
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m3_domain  <- df  %>%
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  
  m4_domain  <- df  %>%
    map(., function(x) lmer(formula=f1, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  m5_domain  <- df  %>%
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  weights=ipcw, data=x))
  m6_domain  <- df  %>%
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  weights=ipcw, data=x))
  
  


  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
 
  
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,
                       mod4_domain.mi,   mod5_domain.mi,  mod6_domain.mi) %>% 
                mutate(sleep=sleep_var,                
                       race=race_name)
  
  mod_decline_race <<-rbind (df_results, mod_decline_race)
  
  return(mod_decline_race)
}


model_level_race <- function(sleep_var,y, df, off, race_name){

  f1 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender +  (1|studyid)")
  f2 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + log(income_num)+ edu+(1|studyid)")
  f3 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid)")
  
  m1_domain  <- df  %>%
    map(., function(x) lmer(formula=f1, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m2_domain  <- df  %>%
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m3_domain  <- df  %>%
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  
  m4_domain  <- df  %>%
    map(., function(x) lmer(formula=f1, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  m5_domain  <- df  %>%
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  weights=ipcw, data=x))
  m6_domain  <- df  %>%
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  weights=ipcw, data=x))
  
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  
  
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,
                       mod4_domain.mi,   mod5_domain.mi,  mod6_domain.mi) %>% 
    mutate(sleep=sleep_var,                
           race=race_name)
  
  mod_level_race <<-rbind (df_results, mod_level_race)
  
  return(mod_level_race)
}






































##################pool prediction function 
pool_predictions_manual = function (x, ...) {
  obj_name <- deparse(substitute(x), width.cutoff = 500)
  original_x <- x
  if (!all(vapply(x, inherits, logical(1), "ggeffects"))) {
    insight::format_error("'x' must be a list of 'ggeffects' objects, as returned by 'ggpredict()', 'ggemmeans()' or 'ggeffect()'.")
  }
  # if (!all(apply(as.data.frame(sapply(x, function(i) i$x), simplify = TRUE), 1, function(j) length(unique(j)) == 1))) {
  #   insight::format_error(paste0("Cannot pool predictions. The values of the focal term '", 
  #                                attributes(x[[1]])$terms, "' are not identical across predictions."))
  # }
  len <- length(x)
  ci <- attributes(x[[1]])$ci.lvl
  link_inv <- attributes(x[[1]])$link_inverse
  link_fun <- attributes(x[[1]])$link_function
  if (is.null(link_inv)) {
    link_inv <- function(x) x
  }
  if (is.null(link_fun)) {
    link_fun <- function(x) x
  }
  pooled_predictions <- original_x[[1]]
  n_rows <- nrow(original_x[[1]])
  for (i in 1:n_rows) {
    pooled_pred <- unlist(lapply(original_x, function(j) {
      link_fun(j$predicted[i])
    }))
    pooled_predictions$predicted[i] <- mean(pooled_pred, 
                                            na.rm = TRUE)
    pooled_se <- unlist(lapply(original_x, function(j) {
      j$std.error[i]
    }))
    ubar <- mean(pooled_se^2, na.rm = TRUE)
    tmp <- ubar + (1 + 1/len) * stats::var(pooled_pred)
    pooled_predictions$std.error[i] <- sqrt(tmp)
  }
  alpha <- (1 + ci)/2
  fac <- stats::qnorm(alpha)
  pooled_predictions$conf.low <- link_inv(pooled_predictions$predicted - 
                                            fac * pooled_predictions$std.error)
  pooled_predictions$conf.high <- link_inv(pooled_predictions$predicted + 
                                             fac * pooled_predictions$std.error)
  pooled_predictions$predicted <- link_inv(pooled_predictions$predicted)
  constant.values <- as.data.frame(do.call(rbind, lapply(original_x,
                                                         function(x) {
                                                           as.data.frame(attributes(x)$constant.values)
                                                         })))
  attr(pooled_predictions, "constant.values") <- lapply(constant.values,
                                                        function(i) {
                                                          if (is.numeric(i)) {
                                                            mean(i)
                                                          }
                                                          else {
                                                            unique(i)
                                                          }
                                                        })
  pooled_predictions
}

#######################
# JW on Jan 9: try pool_predictions

model_decline_race_predict <- function(sleep_var,y, imp, off,grouping){
  
  
  imp <- imp %>% group_by(studyid) %>% 
                 mutate(off = ifelse(wave == "w1", -0.06, 0),
                 log_income=log(income_num))%>% ungroup()
  
  imp_black<- imp %>% filter(race=="Black") %>% group_split(.imp)
  imp_White<- imp %>% filter(race=="White") %>% group_split(.imp)
  imp_Latino<- imp %>% filter(race=="Latino") %>% group_split(.imp)
  imp_Asian<- imp %>% filter(race=="Asian") %>% group_split(.imp)
  

 # f3 <-paste(y,"~", sleep_var, "*years_since_base","+","base_age_c+phone_ind2+ gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+","base_age_c*years_since_base+phone_ind2+ gender*years_since_base +log_income*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")
  
  
  dat = readRDS('results/01_data/dat_analytic_khandle.RDS')
  dat_raw = dat %>%  filter (wave=="w1")
  
  if(grouping == "quartile"){
    fun = function(x) quantile(x,c(.25,.5,.75))
  } else if(grouping == "sd"){
    fun = function(x) c(mean(x)-sd(x),mean(x),mean(x)+sd(x))
  }
  
  if(sleep_var == "w1_sleep_all"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_all) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_all)) %>% as.data.frame()
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_all) & !is.na(race))  %>% summarise(fun(w1_sleep_all)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Global Sleep Score"
  } else if(sleep_var == "w1_sleep_qua"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_qua) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_qua))%>% as.data.frame()
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_qua) & !is.na(race))  %>% summarise(fun(w1_sleep_qua)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Subjective sleep quality"
  } else if(sleep_var == "w1_sleep_apnea") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_apnea) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_apnea))%>% as.data.frame()
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_apnea) & !is.na(race))  %>% summarise(fun(w1_sleep_apnea)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Apnea"
  }else if(sleep_var == "w1_sleep_dur") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dur) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_dur))%>% as.data.frame()
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_dur) & !is.na(race))  %>% summarise(fun(w1_sleep_dur)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Duration"
  }else if(sleep_var == "w1_sleep_med") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_med) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_med))%>% as.data.frame()
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_med) & !is.na(race))  %>% summarise(fun(w1_sleep_med)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
     names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Medication Used"
  }else if(sleep_var == "w1_sleep_dys") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dys) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_dys))%>% as.data.frame()
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_dys) & !is.na(race))  %>% summarise(fun(w1_sleep_dys)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Dysfunction"
  }else if(sleep_var == "w1_sleep_dis") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dis) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_dis))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_dis) & !is.na(race))  %>% summarise(fun(w1_sleep_dis)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
    sleep_var_name = "Sleep Disturbance"
  }else if(sleep_var == "w1_sleep_lat") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_lat) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_lat))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sum_all = dat_raw %>% filter(!is.na(w1_sleep_lat) & !is.na(race))  %>% summarise(fun(w1_sleep_lat)) %>% as.data.frame()
    sum[1:3,2]=sum_all[,1]
    sum[4:6,2]=sum_all[,1]
    sum[7:9,2]=sum_all[,1]
    sum[10:12,2]=sum_all[,1]
    sleep_var_name = "Sleep Latency"
  }
  
  
  
  predictions_Black <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_black[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",  paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="Black")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
  })
  
  predictions_White <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_White[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base [0,1,2,3,4,5]",paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="White")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
    # ggpredict(m,terms = c("years_since_base",paste0(sleep_var, "[0,1,2]")))
  })
  
  predictions_Asian <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_Asian[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="Asian")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
  })
  
  predictions_Latino <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_Latino[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="Latino")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
    # ggpredict(m,terms = c("years_since_base",paste0(sleep_var, "[0,1,2]")))
  })
  
  p_Black = as.data.frame(pool_predictions_manual(predictions_Black)) %>% mutate (race="Black",
                                                                                  group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  p_White = as.data.frame(pool_predictions_manual(predictions_White)) %>% mutate (race="White",
                                                                                  group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  p_Asian = as.data.frame(pool_predictions_manual(predictions_Asian)) %>% mutate (race="Asian",
                                                                                  group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  p_Latino = as.data.frame(pool_predictions_manual(predictions_Latino)) %>% mutate (race="Latino",
                                                                                    group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  
  p_all_race<- rbind(p_White,p_Black, p_Latino,p_Asian) %>% mutate(sleep=sleep_var)
  
  mod_decline_race_predict <<- rbind(mod_decline_race_predict, p_all_race)
  
  return(mod_decline_race_predict)
}




model_decline_race_predict_weighted <- function(sleep_var,y, imp, off,grouping){
  
  
  imp <- imp %>% group_by(studyid) %>% 
    mutate(off = ifelse(wave == "w1", -0.06, 0),
           log_income=log(income_num))%>% ungroup()
  
  imp_black<- imp %>% filter(race=="Black") %>% group_split(.imp)
  imp_White<- imp %>% filter(race=="White") %>% group_split(.imp)
  imp_Latino<- imp %>% filter(race=="Latino") %>% group_split(.imp)
  imp_Asian<- imp %>% filter(race=="Asian") %>% group_split(.imp)
  
  
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+","base_age_c+phone_ind2+ gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+","base_age_c*years_since_base+phone_ind2+ gender*years_since_base +log_income*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")
  
  
  dat = readRDS('results/01_data/dat_analytic_khandle.RDS')
  dat_raw = dat %>%  filter (wave=="w1")
  
  if(grouping == "quartile"){
    fun = function(x) quantile(x,c(.25,.5,.75))
  } else if(grouping == "sd"){
    fun = function(x) c(mean(x)-sd(x),mean(x),mean(x)+sd(x))
  }
  
  if(sleep_var == "w1_sleep_all"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_all) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_all)) %>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Global Sleep Score"
  } else if(sleep_var == "w1_sleep_qua"){
    sum = dat_raw %>% filter(!is.na(w1_sleep_qua) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_qua))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Subjective sleep quality"
  } else if(sleep_var == "w1_sleep_apnea") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_apnea) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_apnea))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Apnea"
  }else if(sleep_var == "w1_sleep_dur") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dur) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_dur))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Duration"
  }else if(sleep_var == "w1_sleep_med") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_med) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_med))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Medication Used"
  }else if(sleep_var == "w1_sleep_dys") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dys) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_dys))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Dysfunction"
  }else if(sleep_var == "w1_sleep_dis") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_dis) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_dis))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Disturbance"
  }else if(sleep_var == "w1_sleep_lat") {
    sum = dat_raw %>% filter(!is.na(w1_sleep_lat) & !is.na(race)) %>% group_by(race) %>% summarise(fun(w1_sleep_lat))%>% as.data.frame()
    names(sum) = c("race","w1_sleep_var")
    sleep_var_name = "Sleep Latency"
  }
  
  
  
  predictions_Black <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,  data=imp_black[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="Black")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
  })
  
  predictions_White <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,  data=imp_White[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base [0,1,2,3,4,5]",paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="White")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
    # ggpredict(m,terms = c("years_since_base",paste0(sleep_var, "[0,1,2]")))
  })
  
  predictions_Asian <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,  data=imp_Asian[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="Asian")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
  })
  
  predictions_Latino <- lapply(1:35, function(i) {
    m= lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,  data=imp_Latino[[i]])
    # ggpredict(m, "years_since_base")
    ggpredict(m,terms = c("years_since_base",paste0(sleep_var, paste0("[",paste0(sum %>% dplyr::filter(race=="Latino")%>% dplyr::select(w1_sleep_var) %>% unlist() ,collapse=","),"]"))),condition = c(gender = "female",edu = "bachelor's degree"))
    # ggpredict(m,terms = c("years_since_base",paste0(sleep_var, "[0,1,2]")))
  })
  
  p_Black = as.data.frame(pool_predictions_manual(predictions_Black)) %>% mutate (race="Black",
                                                                                  group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  p_White = as.data.frame(pool_predictions_manual(predictions_White)) %>% mutate (race="White",
                                                                                  group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  p_Asian = as.data.frame(pool_predictions_manual(predictions_Asian)) %>% mutate (race="Asian",
                                                                                  group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  p_Latino = as.data.frame(pool_predictions_manual(predictions_Latino)) %>% mutate (race="Latino",
                                                                                    group_cat=rep(c("Low risk","Medium risk","High risk"), length.out = n()))
  
  p_all_race<- rbind(p_White,p_Black, p_Latino,p_Asian) %>% mutate(sleep=sleep_var)
  
  mod_decline_race_predict_weighted <<- rbind( mod_decline_race_predict_weighted, p_all_race)
  
  return(mod_decline_race_predict_weighted)
}



















# sleep duration as the exposure - quaratic terms



sleep_dur_mod<- function(y, off){
  
  # f1 <-paste(y,"~", "w1_sleep_hrs+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(age_c|studyid)")
  # f2 <-paste(y,"~", "w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(age_c|studyid)")
  # f3 <-paste(y,"~", "w1_sleep_hrs*age_c+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(age_c|studyid)")
  # f4 <-paste(y,"~", "w1_sleep_hrs*age_c+I(w1_sleep_hrs^2)*age_c+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(age_c|studyid)")
  
  f1 <-paste(y,"~", "w1_sleep_hrs+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid)")
  f2 <-paste(y,"~", "w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid)")
  f3 <-paste(y,"~", "w1_sleep_hrs*years_since_base+gender*years_since_base+phone_ind2 + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")
  f4 <-paste(y,"~", "w1_sleep_hrs*years_since_base+I(w1_sleep_hrs^2)*years_since_base+gender*years_since_base+phone_ind2 + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(1|studyid)")
  
  
  m1_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m2_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m3_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m4_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))

  m5_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,data=x))
  m6_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),weights=ipcw, data=x))
  m7_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),weights=ipcw, data=x))
  m8_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,data=x))
  

  
  
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 4")
  
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod7_domain.mi <-as.data.frame(summary(pool(m7_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  mod8_domain.mi <-as.data.frame(summary(pool(m8_domain), conf.int=TRUE)) %>% mutate (Model="Model 4_weighted")
  
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,  mod4_domain.mi,
                       mod5_domain.mi,   mod6_domain.mi,  mod7_domain.mi,  mod8_domain.mi) %>% mutate(outcome=y)
  
  mod_sleep_dur <<-rbind (df_results,mod_sleep_dur)
  
  return(mod_sleep_dur)
  
} 






model_level_sen <- function(sleep_var,y, off){
  
  # f1 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +w1_sleep_med_bin+ (age_c|studyid)")
  # f2 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_sleep_med_bin+(age_c|studyid)")
  # f3 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(age_c|studyid)")
  # f4 <-paste(y,"~", sleep_var,"*race","+", "age_c+phone_ind2 + gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(age_c|studyid)")
  # f5 <-paste(y,"~", sleep_var,"*gender","+", "age_c+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(age_c|studyid)")
  # 
  f1 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +w1_sleep_med_bin+ (1|studyid)")
  f2 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_sleep_med_bin+(1|studyid)")
  f3 <-paste(y,"~", sleep_var,"+", "age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(1|studyid)")
  f4 <-paste(y,"~", sleep_var,"*race","+", "age_c+phone_ind2 + gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(1|studyid)")
  f5 <-paste(y,"~", sleep_var,"*gender","+", "age_c+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(1|studyid)")
  
  
  
  m1_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m2_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m3_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m4_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m5_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  
  
  m6_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  m7_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  m8_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  m9_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  m10_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  
  
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 4")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 5")
  
  
  
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod7_domain.mi <-as.data.frame(summary(pool(m7_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod8_domain.mi <-as.data.frame(summary(pool(m8_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  mod9_domain.mi <-as.data.frame(summary(pool(m9_domain), conf.int=TRUE)) %>% mutate (Model="Model 4_weighted")
  mod10_domain.mi <-as.data.frame(summary(pool(m10_domain), conf.int=TRUE)) %>% mutate (Model="Model 5_weighted")
  
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,  mod4_domain.mi,  mod5_domain.mi,
                       mod6_domain.mi,   mod7_domain.mi,  mod8_domain.mi,  mod9_domain.mi,  mod10_domain.mi) %>% 
    mutate(sleep=sleep_var)
  
  
  mod_level_sen <<-rbind (df_results, mod_level_sen)
  
  return(mod_level_sen)
  
} 


model_decline_sen <- function(sleep_var,y, off){
  
  # f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2*years_since_base + gender*years_since_base + race*years_since_base+(years_since_base|studyid)")
  # f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2*years_since_base + gender*years_since_base + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+(years_since_base|studyid)")
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2*years_since_base + gender*years_since_base + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(years_since_base|studyid)")
  # f4 <-paste(y,"~", sleep_var,"*race", "*years_since_base","+", "base_age_c*years_since_base+phone_ind2*years_since_base + gender*years_since_base  +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(years_since_base|studyid)")
  # f5 <-paste(y,"~", sleep_var,"*gender", "*years_since_base","+", "base_age_c*years_since_base+phone_ind2*years_since_base + race*years_since_base  +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(years_since_base|studyid)")
  
  ###model did not converge --:: remove interaction between time and covariate 
  
  # f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race+w1_sleep_med_bin+(years_since_base|studyid)")
  # f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race+log(income_num)+ edu+w1_sleep_med_bin+(years_since_base|studyid)")
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(years_since_base|studyid)")
  # f4 <-paste(y,"~", sleep_var,"*race", "*years_since_base","+", "base_age_c+phone_ind2 + gender  +log(income_num)+ edu+w1_depression*+w1_pa+w1_cd+w1_sleep_med_bin+(years_since_base|studyid)")
  # f5 <-paste(y,"~", sleep_var,"*gender", "*years_since_base","+", "base_age_c+phone_ind2 + race  +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+w1_sleep_med_bin+(years_since_base|studyid)")
  # 
  # 
  
  f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base + race*years_since_base+w1_sleep_med_bin*years_since_base+(1|studyid)")
  f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_sleep_med_bin*years_since_base+(1|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base + race*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+w1_sleep_med_bin*years_since_base+(1|studyid)")
  f4 <-paste(y,"~", sleep_var,"*race", "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base  +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+w1_sleep_med_bin*years_since_base+(1|studyid)")
  f5 <-paste(y,"~", sleep_var,"*gender", "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + race*years_since_base  +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+w1_sleep_med_bin*years_since_base+(1|studyid)")


  m1_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m2_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m3_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m4_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m5_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  m6_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1,  offset = off, REML = F, weights=ipcw, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m7_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m8_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m9_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4,  offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m10_domain  <- imp_long  %>% 
    map(., function(x) lmer(formula=f5,  offset = off, REML = F, weights=ipcw,control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  
  
  
  
  
  
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 4")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 5")
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod7_domain.mi <-as.data.frame(summary(pool(m7_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod8_domain.mi <-as.data.frame(summary(pool(m8_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  mod9_domain.mi <-as.data.frame(summary(pool(m9_domain), conf.int=TRUE)) %>% mutate (Model="Model 4_weighted")
  mod10_domain.mi <-as.data.frame(summary(pool(m10_domain), conf.int=TRUE)) %>% mutate (Model="Model 5_weighted")
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,  mod4_domain.mi,  mod5_domain.mi,
                       mod6_domain.mi,   mod7_domain.mi,  mod8_domain.mi,  mod9_domain.mi,  mod10_domain.mi) %>% 
    mutate(sleep=sleep_var)
  
  
  mod_decline_sen <<-rbind (df_results, mod_decline_sen)
  
  return(mod_decline_sen)
} 





















model_decline_race_sen <- function(sleep_var,y, df, off, race_name){
  
  # f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender +w1_sleep_med_bin+(years_since_base|studyid)")
  # f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender +log(income_num)+ edu+w1_sleep_med_bin+(years_since_base|studyid)")
  # f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c+phone_ind2 + gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd++w1_sleep_med_bin+(years_since_base|studyid)")
  # 
  
  f1 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base +w1_sleep_med_bin*years_since_base+(1|studyid)")
  f2 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_sleep_med_bin*years_since_base+(1|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+w1_sleep_med_bin*years_since_base+(1|studyid)")
  
  
  
  m1_domain  <- df  %>%
    map(., function(x) lmer(formula=f1, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m2_domain  <- df  %>%
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m3_domain  <- df  %>%
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  
  m4_domain  <- df  %>%
    map(., function(x) lmer(formula=f1, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=x))
  m5_domain  <- df  %>%
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  weights=ipcw, data=x))
  m6_domain  <- df  %>%
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  weights=ipcw, data=x))
  
  
  
  
  mod1_domain.mi <-as.data.frame(summary(pool(m1_domain), conf.int=TRUE)) %>% mutate (Model="Model 1")
  mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
  mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
  
  mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 1_weighted")
  mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 2_weighted")
  mod6_domain.mi <-as.data.frame(summary(pool(m6_domain), conf.int=TRUE)) %>% mutate (Model="Model 3_weighted")
  
  
  df_results <- rbind( mod1_domain.mi,   mod2_domain.mi,  mod3_domain.mi,
                       mod4_domain.mi,   mod5_domain.mi,  mod6_domain.mi) %>% 
    mutate(sleep=sleep_var,                
           race=race_name)
  
  mod_decline_race_sen <<-rbind (df_results, mod_decline_race_sen)
  
  return(mod_decline_race_sen)
}

######################quantitle regression 

quar_level <- function(sleep_var,y){
  

f1 <-paste(y,"~", sleep_var,"+", "age_c + gender + race ")
f2 <-paste(y,"~", sleep_var,"+", "age_c + gender + race +log(income_num)+ edu")
f3 <-paste(y,"~", sleep_var,"+", "age_c+ gender + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd")
f4 <-paste(y,"~", sleep_var,"*race","+", "age_c + gender +log(income_num)+ edu+w1_depression+w1_pa+w1_cd")
f5 <-paste(y,"~", sleep_var,"*gender","+", "age_c + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd")

m1_domain  <- imp_w1_long  %>% 
  map(., function(x) rq (formula=f1,  tau = c(.1,.25,.5,.75,.9), data=x)) 


m2_domain  <- imp_w1_long  %>% 
  map(., function(x) rq (formula=f2,  tau = c(.1,.25,.5,.75,.9), data=x))


m3_domain  <- imp_w1_long  %>% 
  map(., function(x) rq (formula=f3,  tau = c(.1,.25,.5,.75,.9), data=x))


m4_domain  <- imp_w1_long  %>% 
  map(., function(x) rq (formula=f4,  tau = c(.1,.25,.5,.75,.9), data=x))


m5_domain  <- imp_w1_long  %>% 
  map(., function(x) rq (formula=f5,  tau = c(.1,.25,.5,.75,.9), data=x))


mod1_domain.mi <-as.data.frame(summary(pool(m1_domain))) %>% mutate (Model="Model 1")
mod2_domain.mi <-as.data.frame(summary(pool(m2_domain), conf.int=TRUE)) %>% mutate (Model="Model 2")
mod3_domain.mi <-as.data.frame(summary(pool(m3_domain), conf.int=TRUE)) %>% mutate (Model="Model 3")
mod4_domain.mi <-as.data.frame(summary(pool(m4_domain), conf.int=TRUE)) %>% mutate (Model="Model 4")
mod5_domain.mi <-as.data.frame(summary(pool(m5_domain), conf.int=TRUE)) %>% mutate (Model="Model 5")



}


































# get covariance matrix  (JW updated on Dec 11)
model_time_race_covariance <- function(sleep_var,y, df, off){
  
  f0 <-paste(y,"~", sleep_var,"+", "years_since_base+base_age_c+phone_ind2 + gender  + (years_since_base|studyid)")
  f1 <-paste(y,"~", sleep_var,"+", "years_since_base+base_age_c+phone_ind2 + gender +log(income_num)+ edu+(years_since_base|studyid)")
  f2 <-paste(y,"~", sleep_var,"+", "years_since_base+base_age_c+phone_ind2 + gender  +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(years_since_base|studyid)")
  f3 <-paste(y,"~", sleep_var, "*years_since_base","+", "base_age_c*years_since_base+phone_ind2 + gender*years_since_base  +log(income_num)*years_since_base+ edu*years_since_base+w1_depression*years_since_base+w1_pa*years_since_base+w1_cd*years_since_base+(years_since_base|studyid)")
  
  
  m0_domain <- df  %>% 
    map(., function(x) lmer(formula=f0, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))
  m1_domain  <- df  %>% 
    map(., function(x) lmer(formula=f1, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m2_domain  <- df  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  m3_domain  <- df  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=x))
  
  
  # #######################
  # # check manual code for PI with one imputed model
  # temp = m3_domain[[1]]
  # 
  # Xmat_Black = data.frame(df[[1]][1,]) %>% mutate(studyid = 0,.id=0)
  # 
  # Xmat_Black = Xmat_Black %>% slice(rep(1:n(), each = 20)) %>% 
  #   mutate(years_since_base = seq(0,1.5,length.out=20))
  # library(merTools)
  # pred = cbind.data.frame(Xmat_Black,predictInterval(temp, Xmat_Black))
  # ggplot(pred) + 
  #   geom_line(aes(years_since_base, fit)) +
  #   geom_ribbon(aes(years_since_base, ymin = lwr, ymax = upr), alpha = .2) 
  # 
  # (pred$upr-pred$lwr)/1.96/2 # ste around 0.25
  # 
  # # something wrong with using temp for predictInterval
  # # maybe weights or offset
  # # further check without weights or offset
  # temp_mod = lmer(formula=f3, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=df[[1]])
  # pred = cbind.data.frame(Xmat_Black,predictInterval(temp_mod, Xmat_Black))
  # ggplot(pred) + 
  #   geom_line(aes(years_since_base, fit)) +
  #   geom_ribbon(aes(years_since_base, ymin = lwr, ymax = upr), alpha = .2) 
  # 
  # # let's try manual code
  # 
  # vcov(temp)
  # Xmat_Black = model.matrix(temp)[1:3,]
  # sqrt(diag(as.matrix(Xmat_Black) %*%vcov(temp) %*% t(as.matrix(Xmat_Black))))
  
  # #######################
  
  ## get cov matrix f0
  models <- list()
  M <- length(df)
  for (mm in 1:M){
    models[[mm]] <- lme4::lmer(f0, data=df[[mm]], offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"))
  }
  mod0_domain.mi.new = miceadds::lmer_pool(models)
  # pooled vcov
  mod0_domain.mi.cov = mod0_domain.mi.new$Tm[1:(length(mod0_domain.mi.new$qbar)-4),1:(length(mod0_domain.mi.new$qbar)-4)]
  
  
  ## get cov matrix f1
  models <- list()
  M <- length(df)
  for (mm in 1:M){
    models[[mm]] <- lme4::lmer(f1, data=df[[mm]], offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"))
  }
  mod1_domain.mi.new = miceadds::lmer_pool(models)
  # pooled vcov
  mod1_domain.mi.cov = mod1_domain.mi.new$Tm[1:(length(mod1_domain.mi.new$qbar)-4),1:(length(mod1_domain.mi.new$qbar)-4)]
  
  
  ## get cov matrix f2
  models <- list()
  M <- length(df)
  for (mm in 1:M){
    models[[mm]] <- lme4::lmer(f2, data=df[[mm]], offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"))
  }
  mod2_domain.mi.new = miceadds::lmer_pool(models)
  # pooled vcov
  mod2_domain.mi.cov = mod2_domain.mi.new$Tm[1:(length(mod2_domain.mi.new$qbar)-4),1:(length(mod2_domain.mi.new$qbar)-4)]
  
  
  ## get cov matrix f3
  models <- list()
  M <- length(df)
  for (mm in 1:M){
    models[[mm]] <- lme4::lmer(f3, data=df[[mm]], offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"))
  }
  mod3_domain.mi.new = miceadds::lmer_pool(models)
  # pooled vcov
  mod3_domain.mi.cov = mod3_domain.mi.new$Tm[1:(length(mod3_domain.mi.new$qbar)-4),1:(length(mod3_domain.mi.new$qbar)-4)]
  
  
  
  res = list(main=      list(mod0_domain.mi.cov = mod0_domain.mi.cov,
                             mod1_domain.mi.cov = mod1_domain.mi.cov,
                             mod2_domain.mi.cov = mod2_domain.mi.cov,
                             mod3_domain.mi.cov = mod3_domain.mi.cov))
  
  return(res)  
} 


################################current age as the time scale#####################################

model_age <- function(sleep_var,y, off){
  
  f0 <-paste(y,"~", sleep_var,"+", "age_c+base_age_c+phone_ind2 + gender + race + (1|studyid)")
  f1 <-paste(y,"~", sleep_var,"+", "age_c+base_age_c+phone_ind2 + gender + race +log(income_num)+ edu+(1|studyid)")
  f2 <-paste(y,"~", sleep_var,"+", "age_c+base_age_c+phone_ind2 + gender + race +log(income_num)+ edu++w1_depression+w1_pa+w1_cd+(1|studyid)")
  f3 <-paste(y,"~", sleep_var, "*age_c","+", "base_age_c+phone_ind2 + gender + race +log(income_num)+ edu++w1_depression+w1_pa+w1_cd+(1|studyid)")
  f4 <-paste(y,"~", sleep_var,"*race", "*age_c","+", "base_age_c+phone_ind2 + gender + race +log(income_num)+ edu++w1_depression+w1_pa+w1_cd+(1|studyid)")
  
  
  m0_domain_c <- imp_long  %>% 
    map(., function(x) lmer(formula=f0, offset = off, REML = F, data=x))
  m1_domain_c  <- imp_long  %>% 
    map(., function(x) lmer(formula=f1, offset = off, REML = F, data=x))
  m2_domain_c  <- imp_long  %>% 
    map(., function(x) lmer(formula=f2, offset = off, REML = F, data=x))
  m3_domain_c  <- imp_long  %>% 
    map(., function(x) lmer(formula=f3, offset = off, REML = F, data=x))
  m4_domain_c  <- imp_long  %>% 
    map(., function(x) lmer(formula=f4, offset = off, REML = F, data=x))
  
  mod0_domain_c.mi <-summary(pool(m0_domain_c), conf.int=TRUE)
  mod1_domain_c.mi <-summary(pool(m1_domain_c), conf.int=TRUE)
  mod2_domain_c.mi <-summary(pool(m2_domain_c), conf.int=TRUE)
  mod3_domain_c.mi <-summary(pool(m3_domain_c), conf.int=TRUE)
  mod4_domain_c.mi <-summary(pool(m4_domain_c), conf.int=TRUE)
  
  
  
  res = list(main=      list(mod0_domain_c.mi =mod0_domain_c.mi,
                             mod1_domain_c.mi =mod1_domain_c.mi,
                             mod2_domain_c.mi =mod2_domain_c.mi,
                             mod3_domain_c.mi= mod3_domain_c.mi,
                             mod4_domain_c.mi= mod4_domain_c.mi))
  
  return(res)  
} 






merge_df <-   function (x,y) {
  
  sleep_long_mod1 <- as.data.frame(x$main$mod0_domain) %>% 
    mutate(model= "Model 1",
           outcome= "Executive Function")
  
  sleep_long_mod2 <- as.data.frame(x$main$mod1_domain) %>% 
    mutate(model= "Model 2",
           outcome= "Executive Function")
  
  sleep_long_mod3 <- as.data.frame(x$main$mod2_domain) %>% 
    mutate(model= "Model 3",
           outcome= "Executive Function")
  
  sleep_long_mod4 <- as.data.frame(x$main$mod3_domain) %>% 
    mutate(model= "Model 4",
           outcome= "Executive Function")
  
  sleep_long_mod5 <- as.data.frame(x$main$mod4_domain) %>% 
    mutate(model= "Model 5",
           outcome= "Executive Function")
  
  sleep_long_mod6 <- as.data.frame(x$main$mod5_domain) %>% 
    mutate(model= "Model 6",
           outcome= "Executive Function")
  sleep_long_mod7 <- as.data.frame(x$main$mod6_domain) %>% 
    mutate(model= "Model 7",
           outcome= "Executive Function")
  
  sleep_long_mod8 <- as.data.frame(x$main$mod7_domain) %>% 
    mutate(model= "Model 8",
           outcome= "Executive Function")
  
  sleep_long_vm_mod1 <- as.data.frame(y$main$mod0_domain) %>% 
    mutate(model= "Model 1",
           outcome= "Verbal Memory")
  
  sleep_long_vm_mod2 <- as.data.frame(y$main$mod1_domain) %>% 
    mutate(model= "Model 2",
           outcome=  "Verbal Memory")
  
  sleep_long_vm_mod3 <- as.data.frame(y$main$mod2_domain) %>% 
    mutate(model= "Model 3",
           outcome=  "Verbal Memory")
  
  sleep_long_vm_mod4 <- as.data.frame(y$main$mod3_domain) %>% 
    mutate(model= "Model 4",
           outcome= "Verbal Memory")
  
  sleep_long_vm_mod5 <- as.data.frame(y$main$mod4_domain) %>% 
    mutate(model= "Model 5",
           outcome=  "Verbal Memory")
  
  sleep_long_vm_mod6 <- as.data.frame(y$main$mod5_domain) %>% 
    mutate(model= "Model 6",
           outcome=  "Verbal Memory") 
  sleep_long_vm_mod7 <- as.data.frame(y$main$mod6_domain) %>% 
    mutate(model= "Model 7",
           outcome=  "Verbal Memory") 
  sleep_long_vm_mod8 <- as.data.frame(y$main$mod7_domain) %>% 
    mutate(model= "Model 8",
           outcome=  "Verbal Memory") 
  
  
  
  all_df<- rbind(sleep_long_mod1, sleep_long_mod2, sleep_long_mod3,sleep_long_mod4,sleep_long_mod5,sleep_long_mod6,sleep_long_mod7,sleep_long_mod8,
                 sleep_long_vm_mod1, sleep_long_vm_mod2, sleep_long_vm_mod3,
                 sleep_long_vm_mod4,sleep_long_vm_mod5,sleep_long_vm_mod6,sleep_long_vm_mod7,sleep_long_vm_mod8)
  
  
  return(all_df)
  
  
}












































