#############model to check single component of sleep problems 


####read function
source("code/04_analysis_function.R")


# read data

imp<- readRDS('results/01_data/impc_long.RDS')



#####make the model as list 
imp_long = imp %>% group_split(.imp)

sleep_var_list=c("w1_sleep_all","w1_sleep_qua","w1_sleep_dur","w1_sleep_lat","w1_sleep_med","w1_sleep_dis","w1_sleep_dys","w1_sleep_apnea")

mod_level<-NULL

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  model_level (i,"ef_z", "off")
}



ef_mod_level<- mod_level %>% mutate(outcome="EF")

####################################################################################verbal memory#######################################################

mod_level<-NULL
for (i in sleep_var_list){
  # inner loop
  # print i and j values
  model_level (i,"vm_z", "vm_off")
}




vm_mod_level<- mod_level %>% mutate(outcome="VM")

####save list 
saveRDS(ef_mod_level,"results/02_output/ef_mod_level.RDS")
saveRDS(vm_mod_level,"results/02_output/vm_mod_level.RDS")





#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
