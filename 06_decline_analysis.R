#############model to longitudinal results
options(scipen=999)

####read functions
source("code/04_analysis_function.R")
windowsFonts(A = windowsFont("Times New Roman"))


# read data

imp<- readRDS('results/01_data/impc_long.RDS')




###create offset to account for practice effects
imp <- imp %>% group_by(studyid) %>% 
  mutate(off = ifelse(wave == "w1", -0.06, 0),
         off_vm = ifelse(wave == "w1", -0.09, 0),
         log_income=log(income_num))%>% ungroup()

#####make the model as list 
imp_long = imp %>% group_split(.imp)





sleep_var_list=c("w1_sleep_all","w1_sleep_qua","w1_sleep_dur","w1_sleep_lat","w1_sleep_med","w1_sleep_dis","w1_sleep_dys","w1_sleep_apnea")

mod_decline <-NULL


for (i in sleep_var_list){
  # inner loop
  # print i and j values
  model_decline (i,"ef_z", "off")
}


ef_decline_mod<- mod_decline %>% mutate (outcome="EF")


# 
# ###age as timesclae 
# mod_decline_age <- NULL 
# 
# 
# for (i in sleep_var_list){
#   # inner loop
#   # print i and j values
#   model_decline_age (i,"ef_z", "off")
# }



####verbal memory 

mod_decline <-NULL

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  model_decline (i,"vm_z", "off_vm")
}


vm_decline_mod<- mod_decline %>% mutate(outcome="vm")




saveRDS(file="results/02_output/ef_decline_mod.RDS",ef_decline_mod)
saveRDS(file="results/02_output/vm_decline_mod.RDS",vm_decline_mod)



#########################output ggpredict results 


mod_p_df <- NULL 


decline_predict ("w1_sleep_all", "ef_z", "off","sd")

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  decline_predict (i,"ef_z", "off","sd")
}


ef_decline_predict<- mod_p_df %>% mutate(outcome="Executive Function")



####verbal memory 
mod_p_df <- NULL 

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  decline_predict (i,"vm_z", "off_vm","sd")
}


vm_decline_predict<- mod_p_df %>% mutate(outcome="Verbal Episodic Memory")



saveRDS(file="results/02_output/ef_decline_predict.RDS",ef_decline_predict)
saveRDS(file="results/02_output/vm_decline_predict.RDS",vm_decline_predict)



#########################output ggpredict weighted results 



mod_p_df_weighted <- NULL 



for (i in sleep_var_list){
  # inner loop
  # print i and j values
  decline_predict_weighted (i,"ef_z", "off","sd")
}


ef_decline_predict_weighted<- mod_p_df_weighted %>% mutate(outcome="Executive Function")



# ####current age as the time scale 
# 
# mod_p_df_age_weighted <- NULL 
# 
# 
# 
# for (i in sleep_var_list){
#   # inner loop
#   # print i and j values
#   decline_predict_age_weighted (i,"ef_z", "off","sd")
# }
# 
# 
# ef_decline_predict_age_weighted<- mod_p_df_age_weighted %>% mutate(outcome="Executive Function")











####verbal memory 
mod_p_df_weighted <- NULL 

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  decline_predict_weighted (i,"vm_z", "off_vm","sd")
}


vm_decline_predict_weighted<- mod_p_df_weighted %>% mutate(outcome="Verbal Episodic Memory")


saveRDS(file="results/02_output/ef_decline_predict_weighted.RDS",ef_decline_predict_weighted)
saveRDS(file="results/02_output/vm_decline_predict_weighted.RDS",vm_decline_predict_weighted)



















