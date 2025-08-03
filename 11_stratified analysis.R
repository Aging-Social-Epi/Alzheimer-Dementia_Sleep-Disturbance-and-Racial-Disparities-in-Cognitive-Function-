#############model to longitudinal results
options(scipen=999)

####read functions
source("code/04_analysis_function.R")
library(flextable)
library(officer)

# read data

imp<- readRDS('results/01_data/impc_long.RDS')

imp <- imp %>% group_by(studyid) %>% 
               mutate(off = ifelse(wave == "w1", -0.06, 0),
               off_vm = ifelse(wave == "w1", -0.09, 0),
               log_income=log(income_num))%>% ungroup()


#####make the model as list 
imp_long = imp %>% group_split(.imp)

dat_Asian<- imp %>% filter(race=="Asian") %>% group_split(.imp)
dat_black<- imp %>% filter(race=="Black") %>% group_split(.imp)
dat_Latino<- imp %>% filter(race=="Latino") %>% group_split(.imp)
dat_White<- imp %>% filter(race=="White") %>% group_split(.imp)


##############################################executive function results####################################################
sleep_var_list=c("w1_sleep_all","w1_sleep_qua","w1_sleep_dur","w1_sleep_med","w1_sleep_lat","w1_sleep_dis","w1_sleep_dys","w1_sleep_apnea")
df_list<- list(dat_Asian,dat_black, dat_Latino,dat_White)

mod_level_race<-NULL

for (i in sleep_var_list){
  # inner loop
  for (j in df_list){
    # print i and j values
    model_level_race(i,"ef_z",j, "off", j[[1]]$race[[1]])
  }
}

race_level_ef <- mod_level_race %>% mutate (outcome="Executive Function")


##############################################verbal memory results####################################################
sleep_var_list=c("w1_sleep_all","w1_sleep_qua","w1_sleep_dur","w1_sleep_med","w1_sleep_lat","w1_sleep_dis","w1_sleep_dys","w1_sleep_apnea")
df_list<- list(dat_Asian,dat_black, dat_Latino,dat_White)

mod_level_race<-NULL

for (i in sleep_var_list){
  # inner loop
  for (j in df_list){
    # print i and j values
    model_level_race(i,"vm_z",j, "off", j[[1]]$race[[1]])
  }
}

race_level_vm <- mod_level_race %>% mutate (outcome="Verbal Memory")

######rbind 
race_level<- rbind(race_level_ef, race_level_vm) %>% filter(str_starts(term, "w1_sleep"),
                                                            Model=="Model 3_weighted") %>% 
                                                    select("estimate","2.5 %","97.5 %","race","outcome","sleep")

###format the number with two decimal points 
formatted_df <- race_level %>%
  mutate(
    estimate = sprintf("%.2f", estimate),
    `2.5 %` = sprintf("%.2f", `2.5 %`),
    `97.5 %` = sprintf("%.2f", `97.5 %`)
  )



combined_df <- formatted_df %>%
  mutate(combined = sprintf("%s (%s, %s)", estimate, `2.5 %`, `97.5 %`)) %>%
  select(-estimate, -`2.5 %`, -`97.5 %`) %>%
  spread(key = race, value = combined) %>% 
  mutate(sleep=factor(sleep, levels=c("w1_sleep_all","w1_sleep_apnea", "w1_sleep_dis","w1_sleep_dur", 
                                     "w1_sleep_dys","w1_sleep_lat","w1_sleep_med", "w1_sleep_qua"),
                              labels=c("Sleep quality","Sleep apnea", "Sleep disturbance","Sleep duration", 
                                       "Sleep dysfunction","Sleep latency","Sleep medication used", "Subjective sleep quality")))

ft <- flextable(combined_df)
ft <- autofit(ft)
doc <- read_docx()  # Create a new Word document
doc <- body_add_flextable(doc, ft)  # Add the flextable to the document
file_name <- "results/02_output/combined_df_table.docx"
print(doc, target = file_name)

