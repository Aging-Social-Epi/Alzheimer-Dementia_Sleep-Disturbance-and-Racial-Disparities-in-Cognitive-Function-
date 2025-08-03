#############model to longitudinal results
options(scipen=999)

####read functions
source("code/04_analysis_function.R")


# read data

imp<- readRDS('results/01_data/impc_long.RDS')

imp <- imp %>% group_by(studyid) %>% 
  mutate(off = ifelse(wave == "w1", -0.06, 0),
         off_vm = ifelse(wave == "w1", -0.09, 0),
         log_income=log(income_num))%>% ungroup()


#####make the model as list 
imp_long = imp %>% group_split(.imp)

dat_black<- imp %>% filter(race=="Black") %>% group_split(.imp)
dat_White<- imp %>% filter(race=="White") %>% group_split(.imp)
dat_Latino<- imp %>% filter(race=="Latino") %>% group_split(.imp)
dat_Asian<- imp %>% filter(race=="Asian") %>% group_split(.imp)

##############################################exuective function results####################################################
sleep_var_list=c("w1_sleep_all","w1_sleep_qua","w1_sleep_dur","w1_sleep_med","w1_sleep_lat","w1_sleep_dis","w1_sleep_dys","w1_sleep_apnea")
df_list<- list(dat_black, dat_White, dat_Latino, dat_Asian)

mod_decline_race<-NULL

for (i in sleep_var_list){
  # inner loop
  for (j in df_list){
    # print i and j values
    model_decline_race(i,"ef_z",j, "off", j[[1]]$race[[1]])
  }
}

race_ef <- mod_decline_race %>% mutate (outcome="Executive Function")

#########################verbal memory results #############################################################


mod_decline_race<-NULL

for (i in sleep_var_list){
  # inner loop
  for (j in df_list){
    # print i and j values
    model_decline_race(i,"vm_z",j, "off_vm", j[[1]]$race[[1]])
  }
}

race_vm <- mod_decline_race %>% mutate (outcome="Verbal Memory")



saveRDS(file="results/02_output/race_ef.RDS",race_ef)
saveRDS(file="results/02_output/race_vm.RDS", race_vm)



#########################result prediction #############################################################

#####executive function 

mod_decline_race_predict<-NULL

for (i in sleep_var_list){
  # inner loop
    # print i and j values
  model_decline_race_predict(i,"ef_z",imp, "off", "sd")
  }


ef_predict_race<-mod_decline_race_predict %>% mutate (outcome="Executive Function")



#####verbal episodic memory 


mod_decline_race_predict<-NULL

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  model_decline_race_predict(i,"vm_z",imp, "off_vm", "sd")
}


vm_predict_race<-mod_decline_race_predict %>% mutate (outcome="Verbal Memory")




saveRDS(file="results/02_output/ef_predict_race.RDS",ef_predict_race)
saveRDS(file="results/02_output/vm_predict_race.RDS", vm_predict_race)


###########weighted results


mod_decline_race_predict_weighted<-NULL

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  model_decline_race_predict_weighted(i,"ef_z",imp, "off", "sd")
}


ef_predict_race_weighted<-mod_decline_race_predict_weighted %>% mutate (outcome="Executive Function")



#####verbal episodic memory 


mod_decline_race_predict_weighted <-NULL

for (i in sleep_var_list){
  # inner loop
  # print i and j values
  model_decline_race_predict_weighted(i,"vm_z",imp, "off_vm", "sd")
}


vm_predict_race_weighted<-mod_decline_race_predict_weighted %>% mutate (outcome="Verbal Memory")




saveRDS(file="results/02_output/ef_predict_race_weighted.RDS",ef_predict_race_weighted)
saveRDS(file="results/02_output/vm_predict_race_weighted.RDS", vm_predict_race_weighted)





















