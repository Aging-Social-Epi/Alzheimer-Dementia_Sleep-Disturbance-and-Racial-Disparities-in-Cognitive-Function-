#############model to check single component of sleep problems 


####read function
source("code/04_analysis_function.R")


# read data

imp<- readRDS('results/01_data/impc_long.RDS')

#####make the model as list 
imp_long = imp %>% group_split(.imp)




#############sleep duration and executive function #####################################
mod_sleep_dur <- NULL
sleep_dur_mod ("ef_z", "off")
sleep_dur_mod ("vm_z", "off_vm")

mod_sleep_dur_df<- mod_sleep_dur

saveRDS(file="results/02_output/mod_sleep_dur_df.RDS",mod_sleep_dur_df)


###################compare model save annova results 

#   
# sleep_hrs_0_ef<- imp_long  %>% 
#   map(., function(x) lmer(ef_z ~ w1_sleep_hrs+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), 
#                            offset = off, REML = F,
#                           control = lmerControl(optimizer ="Nelder_Mead"), data=x))
# 
# sleep_hrs_1_ef<- imp_long  %>% 
#   map(., function(x) lmer(ef_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
#                           +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), 
#                           offset = off, REML = F,
#                           control = lmerControl(optimizer ="Nelder_Mead"), data=x))



sleep_hrs_0_ef<- imp_long  %>%
  map(., function(x) lmer(ef_z ~ w1_sleep_hrs+age_c+gender+phone_ind2 + race +log(income_num)+ edu+(1|studyid),
                           offset = off, REML = F,
                          control = lmerControl(optimizer ="Nelder_Mead"), data=x))

sleep_hrs_1_ef<- imp_long  %>%
  map(., function(x) lmer(ef_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
                          +log(income_num)+ edu+(1|studyid),
                          offset = off, REML = F,
                          control = lmerControl(optimizer ="Nelder_Mead"), data=x))


sleep_dur_ef_anova<- pool.compare(sleep_hrs_1_ef, sleep_hrs_0_ef, method = c("wald", "likelihood"), data = NULL)


# sleep_hrs_0_vm<- imp_long  %>% 
#   map(., function(x) lmer(vm_z ~ w1_sleep_hrs+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), 
#                           offset = off_vm, REML = F,
#                           control = lmerControl(optimizer ="Nelder_Mead"), data=x))
# 
# sleep_hrs_1_vm<- imp_long  %>% 
#   map(., function(x) lmer(vm_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), 
#                           offset = off_vm, REML = F,
#                           control = lmerControl(optimizer ="Nelder_Mead"), data=x))

sleep_hrs_0_vm<- imp_long  %>% 
  map(., function(x) lmer(vm_z ~ w1_sleep_hrs+age_c+gender+phone_ind2 + race +log(income_num)+ edu+(1|studyid), 
                          offset = off_vm, REML = F,
                          control = lmerControl(optimizer ="Nelder_Mead"), data=x))

sleep_hrs_1_vm<- imp_long  %>% 
  map(., function(x) lmer(vm_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race +log(income_num)+ edu+(1|studyid), 
                          offset = off_vm, REML = F,
                          control = lmerControl(optimizer ="Nelder_Mead"), data=x))

sleep_dur_vm_anova<- pool.compare(sleep_hrs_1_vm, sleep_hrs_0_vm, method = c("wald", "likelihood"), data = NULL)



#####output ggpredict results 

# 
# predictions_dur_ef <- lapply(1:5, function(i) {
#   m= lmer(formula=ef_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
#           +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_long[[i]])
#   # ggpredict(m, "years_since_base")
#   ggpredict(m,terms ="w1_sleep_hrs [all]")
# })

predictions_dur_ef <- lapply(1:5, function(i) {
  m= lmer(formula=ef_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
          +log(income_num)+ edu+(1|studyid), offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_long[[i]])
  # ggpredict(m, "years_since_base")
  ggpredict(m,terms ="w1_sleep_hrs [all]")
})

p_dur_ef = as.data.frame(pool_predictions_manual(predictions_dur_ef)) %>% mutate(outcome="EF",
                                                                                 Model="Model_non_weighted")

###weighted 


# predictions_dur_ef_weighted <- lapply(1:5, function(i) {
#   m= lmer(formula=ef_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
#           +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=imp_long[[i]])
#   # ggpredict(m, "years_since_base")
#   ggpredict(m,terms ="w1_sleep_hrs [all]")
# })

predictions_dur_ef_weighted <- lapply(1:5, function(i) {
  m= lmer(formula=ef_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
          +log(income_num)+ edu+(1|studyid), offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw, data=imp_long[[i]])
  # ggpredict(m, "years_since_base")
  ggpredict(m,terms ="w1_sleep_hrs [all]")
})


p_dur_ef_weighted = as.data.frame(pool_predictions_manual(predictions_dur_ef_weighted)) %>% mutate(outcome="EF",
                                                                                                   Model="Model_weighted")


# 
# predictions_dur_vm <- lapply(1:5, function(i) {
#   m= lmer(formula=vm_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
#           +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), offset = off_vm, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_long[[i]])
#   # ggpredict(m, "years_since_base")
#   ggpredict(m,terms ="w1_sleep_hrs [all]")
# })

predictions_dur_vm <- lapply(1:5, function(i) {
  m= lmer(formula=vm_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
          +log(income_num)+ edu+(1|studyid), offset = off_vm, REML = F, control = lmerControl(optimizer ="Nelder_Mead"),  data=imp_long[[i]])
  # ggpredict(m, "years_since_base")
  ggpredict(m,terms ="w1_sleep_hrs [all]")
})

p_dur_vm = as.data.frame(pool_predictions_manual(predictions_dur_vm)) %>% mutate(outcome="VM",
                                                                                 Model="Model_non_weighted")

####weighted 


# 
# predictions_dur_vm_weighted <- lapply(1:5, function(i) {
#   m= lmer(formula=vm_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
#           +log(income_num)+ edu+w1_depression+w1_pa+w1_cd+(1|studyid), offset = off_vm, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,  data=imp_long[[i]])
#   # ggpredict(m, "years_since_base")
#   ggpredict(m,terms ="w1_sleep_hrs [all]")
# })

predictions_dur_vm_weighted <- lapply(1:5, function(i) {
  m= lmer(formula=vm_z ~ w1_sleep_hrs+I(w1_sleep_hrs^2)+age_c+gender+phone_ind2 + race
          +log(income_num)+ edu+(1|studyid), offset = off_vm, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), weights=ipcw,  data=imp_long[[i]])
  # ggpredict(m, "years_since_base")
  ggpredict(m,terms ="w1_sleep_hrs [all]")
})

p_dur_vm_weighted = as.data.frame(pool_predictions_manual(predictions_dur_vm)) %>% mutate(outcome="VM",
                                                                                 Model="Model_weighted")








########rbind data 
p_dur <- rbind(p_dur_ef, p_dur_ef_weighted,p_dur_vm,p_dur_vm_weighted)


saveRDS(file="results/02_output/p_dur.RDS",p_dur)

# 
# sleep_dur_mod <- readRDS("results/02_output/mod_sleep_dur_df.rds")
# 
# 
# 

# 
# sleep_dur_predict_df<- rbind(efdf,vmdf)
# 
# 
# saveRDS(file="results/01_data/anova_duration .rds",anova_duration )
# saveRDS(file="results/01_data/sleep_hrs_level_mod.rds", sleep_hrs_level_mod)
# saveRDS(file="results/01_data/sleep_hrs_decline_mod.rds", sleep_hrs_decline_mod)
# saveRDS(file="results/01_data/sleep_dur_predict_df.rds", sleep_dur_predict_df)
# 
# ######################################next plot results ########################################
# 

# 
# ggsave("results/02_output/fig2.jpg",fig2, width = 13, height = 6, scale = 1, dpi=300)
# 
# 
# 
# 
# 
