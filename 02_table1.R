
###the following code are for generating table 1 code 
##load executive function data 
dat<- readRDS('results/01_data/dat_analytic_khandle.RDS')

##subset data to wave 1 only 
dat_w1 <- dat %>%  filter (wave=="w1")

dat_w1_v2 <- dat %>%  filter (wave=="w1" & !is.na(race))


###calculate average years of follow up 
dat_w3 <- dat %>%  filter (wave=="w3")
mean(dat_w3$years_since_base, na.rm=TRUE)
sd(dat_w3$years_since_base, na.rm=TRUE)
mean_years<-bind_cols(as.data.frame(mean(dat_w3$years_since_base, na.rm=TRUE)),
            as.data.frame(sd(dat_w3$years_since_base, na.rm=TRUE)))


####calculate a variable to indicate whether missing covariate or exposure or not 

dat_w1<- dat_w1 %>% mutate (missing_cat=ifelse(is.na(base_age)|is.na(gender)|is.na(income_num)|is.na(edu)|is.na(w1_depression)|is.na(w1_depression_raw)|is.na(w1_cd)|
                                  is.na(w1_pa)|is.na(years_since_base)|is.na(w1_sleep_apnea)|is.na(w1_sleep_med)|is.na(w1_sleep_dur)|is.na(w1_sleep_lat)|
                                  is.na(w1_sleep_dis)|is.na(w1_sleep_dys)|is.na(w1_sleep_lat)|is.na(w1_sleep_qua)|is.na(w1_sleep_med_bin), "yes", "no"))




######create different tables
table1_df<-as.data.frame(table1(~ base_age +gender +income_num + edu+w1_depression+w1_depression_raw+w1_cd+w1_pa+years_since_base+w1_sleep_apnea+w1_sleep_all+w1_sleep_med+w1_sleep_dur+w1_sleep_lat+w1_sleep_dis+w1_sleep_dys+w1_sleep_lat
                                +w1_sleep_qua+w1_sleep_med_bin+lost_w2_cat+lost_w3_cat+w1_sleep_hrs, data=dat_w1))


table1_df_v2<-as.data.frame(table1(~ base_age +gender +income_num + edu+w1_depression+w1_depression_raw+w1_cd+w1_pa+years_since_base+w1_sleep_apnea+w1_sleep_all+w1_sleep_med+w1_sleep_dur+w1_sleep_lat+w1_sleep_dis+w1_sleep_dys+w1_sleep_lat
                                   +w1_sleep_qua+w1_sleep_med_bin+lost_w2_cat+lost_w3_cat+w1_sleep_hrs|race, data=dat_w1_v2))


table1_lost_df<-as.data.frame(table1(~ base_age +gender +race+income_num + edu+w1_depression+w1_depression_raw+w1_cd+w1_pa+years_since_base+w1_sleep_apnea+w1_sleep_all+w1_sleep_med+w1_sleep_dur+w1_sleep_lat+w1_sleep_dis+w1_sleep_dys+w1_sleep_lat
                                +w1_sleep_qua+w1_sleep_med_bin|lost_cat, data=dat_w1))


table1_miss_df<-as.data.frame(table1(~ base_age +gender +race+income_num + edu+w1_depression+w1_depression_raw+w1_cd+w1_pa+years_since_base+w1_sleep_apnea+w1_sleep_all+w1_sleep_med+w1_sleep_dur+w1_sleep_lat+w1_sleep_dis+w1_sleep_dys+w1_sleep_lat
                                     +w1_sleep_qua+w1_sleep_med_bin+lost_w2_cat+lost_w3_cat|missing_cat, data=dat_w1))

saveRDS(file="results/02_output/table1_df.RDS",table1_df)
saveRDS(file="results/02_output/table1_df_v2.RDS",table1_df_v2)
saveRDS(file="results/02_output/table1_lost_df.RDS",table1_lost_df)
saveRDS(file="results/02_output/table1_miss_df.RDS",table1_miss_df)

saveRDS(file="results/02_output/mean_years.rds",mean_years)


Table1_df <- readRDS("results/02_output/table1_df.RDS")
Table1_df_race <- readRDS("results/02_output/table1_df_v2.RDS")

