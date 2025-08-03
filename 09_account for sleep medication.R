
#############model to check single component of sleep problems 


####read function
source("code/04_analysis_function.R")


# read data

imp<- readRDS('results/01_data/impc_long.RDS')



#####make the model as list 
imp_long = imp %>% group_split(.imp)

sleep_var_sen_list=c("w1_sleep_all_5c","w1_sleep_qua","w1_sleep_dur","w1_sleep_lat","w1_sleep_med","w1_sleep_dis","w1_sleep_dys","w1_sleep_apnea")

mod_level_sen<-NULL

for (i in sleep_var_sen_list){
  # inner loop
    # print i and j values
    model_level_sen (i,"ef_z", "off")
}

mod_level_sen_ef <- mod_level_sen %>% mutate (outcome="Executive Function")


mod_level_sen<-NULL

for (i in sleep_var_sen_list){
  # inner loop
  # print i and j values
  model_level_sen (i,"vm_z", "off_vm")
}

mod_level_sen_vm <- mod_level_sen %>% mutate (outcome="Verbal Episodic Memory")

mod_level_sen <- rbind(mod_level_sen_ef, mod_level_sen_vm)

saveRDS(mod_level_sen , "results/02_output/mod_level_sen.RDS")



#####mode decline sen 
mod_decline_sen<-NULL

for (i in sleep_var_sen_list){
  # inner loop
  # print i and j values
  model_decline_sen (i,"ef_z", "off")
}

mod_decline_sen_ef <-  mod_decline_sen %>% mutate (outcome="Executive Function")


mod_decline_sen<-NULL

for (i in sleep_var_sen_list){
  # inner loop
  # print i and j values
  model_decline_sen (i,"vm_z", "off_vm")
}

mod_decline_sen_vm <-  mod_decline_sen %>% mutate (outcome="Verbal Episodic Memory")

mod_decline_sen <- rbind(mod_decline_sen_ef, mod_decline_sen_vm)


saveRDS(mod_decline_sen , "results/02_output/mod_decline_sen.RDS")


###race specific results 

dat_black<- imp %>% filter(race=="Black") %>% group_split(.imp)
dat_White<- imp %>% filter(race=="White") %>% group_split(.imp)
dat_Latino<- imp %>% filter(race=="Latino") %>% group_split(.imp)
dat_Asian<- imp %>% filter(race=="Asian") %>% group_split(.imp)


df_list<- list(dat_black, dat_White, dat_Latino, dat_Asian)


#####mode decline sen 
mod_decline_race_sen<-NULL


for (i in sleep_var_sen_list){
  # inner loop
  for (j in df_list){
    # print i and j values
    model_decline_race_sen(i,"ef_z",j, "off", j[[1]]$race[[1]])
  }
}


mod_decline_race_sen_ef <-  mod_decline_race_sen %>% mutate (outcome="Executive Function")


mod_decline_race_sen<-NULL

for (i in sleep_var_sen_list){
  # inner loop
  for (j in df_list){
    # print i and j values
    model_decline_race_sen(i,"vm_z",j, "off_vm", j[[1]]$race[[1]])
  }
}

mod_decline_race_sen_vm <-  mod_decline_race_sen %>% mutate (outcome="Verbal Episodic Memory")

mod_decline_race_sen <- rbind(mod_decline_race_sen_ef, mod_decline_race_sen_vm)


saveRDS(mod_decline_race_sen, "results/02_output/mod_decline_race_sen.RDS")

