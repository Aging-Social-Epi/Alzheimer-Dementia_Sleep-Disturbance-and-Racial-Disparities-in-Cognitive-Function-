######this file compared the age effects
####read function
source("code/04_analysis_function.R")
# read data
imp<- readRDS('results/01_data/impc_long.RDS')
#####make the model as list 
imp_long = imp %>% group_split(.imp)


######levels of analysis for age 
ef_age_level <- imp_long  %>% 
  map(., function(x) lmer(ef_z~age_c+phone_ind2 + gender + race + (1|studyid),  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))

ef_age_change <- imp_long  %>% 
  map(., function(x) lmer(ef_z~base_age_c*years_since_base+phone_ind2*years_since_base + gender*years_since_base  + race*years_since_base  + (1|studyid),  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))


######levels of analysis for age 
vm_age_level <- imp_long  %>% 
  map(., function(x) lmer(vm_z~age_c+phone_ind2 + gender + race + (1|studyid),  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))

vm_age_change <- imp_long  %>% 
  map(., function(x) lmer(vm_z~base_age_c*years_since_base+phone_ind2*years_since_base + gender*years_since_base  + race*years_since_base  + (1|studyid),  offset = off, REML = F, control = lmerControl(optimizer ="Nelder_Mead"), data=x))



ef_age_level  <-as.data.frame(summary(pool(ef_age_level), conf.int=TRUE)) %>% mutate (Model="age_ef_level")

ef_age_change <-as.data.frame(summary(pool(ef_age_change), conf.int=TRUE)) %>% mutate (Model="age_ef_change")


vm_age_level  <-as.data.frame(summary(pool(vm_age_level), conf.int=TRUE)) %>% mutate (Model="age_vm_level")

vm_age_change <-as.data.frame(summary(pool(vm_age_change), conf.int=TRUE)) %>% mutate (Model="age_vm_change")


age_effect<- rbind(ef_age_level,ef_age_change,vm_age_level,vm_age_change)
saveRDS(age_effect,"results/02_output/age_effect.RDS")


