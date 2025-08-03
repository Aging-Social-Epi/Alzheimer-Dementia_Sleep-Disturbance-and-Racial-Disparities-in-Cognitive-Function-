
###install github verson 
# install.packages("devtools")
# devtools::install_github(repo = "amices/mice")

#########load data
options(scipen = 999)
dat_analytic<-readRDS('results/01_data/dat_analytic_khandle.RDS')


##load  data and select the important variables for analysis 
dat<-dat_analytic %>% 
  select (studyid,wave,base_age_c,gender,race,income_num,edu,
          w1_depression,w1_cd,w1_pa,w1_sleep_lat,w1_sleep_dur,w1_sleep_med,
          w1_sleep_qua,w1_sleep_dys,w1_sleep_dis,w1_sleep_apnea,w1_sleep_hrs,
          ef_z, vm_z,years_since_base,age_c, phone_ind2, lost_w3_cat, lost_w2_cat,
          w1_senas_exec,w1_senas_vrmem,w2_senas_exec,w2_senas_vrmem,
          w2_log_income,w2_depression,w2_cd,w2_pa,w2_sleep_all,w2_sleep_apnea) 

###rename the study id variable
dat$studyid_class<-as.integer(dat$studyid)


cog<-c("ef_z","vm_z")
non_impute_cov<- c("years_since_base","age_c", "w2_log_income","w2_depression","w2_cd","w2_pa","w2_sleep_all","w2_sleep_apnea",
                   "w2_senas_exec","w2_senas_vrmem")

impute_var_num<-c("income_num",
              "w1_depression","w1_pa","w1_sleep_lat","w1_sleep_dur","w1_sleep_med",
              "w1_sleep_qua","w1_sleep_dys","w1_sleep_dis","w1_sleep_apnea","w1_sleep_hrs")


impute_var_char<-c("race",
                  "edu","w1_cd")

# we run the mice code with 0 iterations 
imp <- mice(dat, maxit=0)


# extract predictormatrix and methods of imputation 
predM <- imp$predictorMatrix
meth <- imp$method

# setting values of variables i'd like to leave out to 0 in the predictor matrix
####set id as cluster 

predM[, c("studyid_class")] <- -2
predM[, c("wave")] <- 2

####study design variables not include in the prediction
predM[, c("wave","phone_ind2","lost_w2_cat","lost_w3_cat")] <- 0
predM[, c("ef_z","vm_z")] <- 0
predM[, c("years_since_base","age_c", "w2_log_income","w2_depression","w2_cd","w2_pa","w2_sleep_all","w2_sleep_apnea",
          "w2_senas_exec","w2_senas_vrmem")] <- 0
predM[c("wave","studyid","phone_ind2","lost_w2_cat","lost_w3_cat"),] <- 0
predM[c("ef_z","vm_z"),] <- 0
predM[c("years_since_base","age_c", "w2_log_income","w2_depression","w2_cd","w2_pa","w2_sleep_all","w2_sleep_apnea",
          "w2_senas_exec","w2_senas_vrmem"),] <- 0


#view the first few rows of the predictor matrix
head(predM)


# # turn their methods matrix into the specified imputation models, set variables that we don't want to include as method=""
meth[c("wave","studyid","phone_ind2","lost_w2_cat","lost_w3_cat")] <- ""
meth[cog] <- ""
meth[non_impute_cov] <- ""
meth[impute_var_num]<-"2lonly.pmm"
meth[ c("race","edu") ]<-"polyreg"
meth[ "w1_cd" ]<-"logreg"


# make 35 imputations
imp2 <- mice(dat, m=35,maxit = 5, 
             predictorMatrix = predM, 
             method = meth, print =  FALSE)

# look at head and tail of imputed values for income
head(imp2$imp$income_num)


##extract the first imputed data set and view it
imp_1 <- mice::complete(imp2, 1)

###convert to complete so we can use it in analyses 
impc_long <- complete(imp2, action="long",include=T)%>% filter(! .imp==0)


impc_long <- impc_long %>% group_by(studyid,.imp,wave) %>%  mutate (w1_sleep_all=sum(w1_sleep_qua,w1_sleep_lat,w1_sleep_dur,w1_sleep_med,w1_sleep_dys,w1_sleep_dis),
                                                                    w1_sleep_all_5c=sum(w1_sleep_qua,w1_sleep_lat,w1_sleep_dur, w1_sleep_dys,w1_sleep_dis),
                                                                    w1_sleep_med_bin=ifelse(w1_sleep_med==0, 0,1),
                                                                    off = ifelse(wave == "w1", -0.06, 0),
                                                                     off_vm = ifelse(wave == "w1", -0.09, 0),
######use most recent available data to predict wave 2 lost to follow up: if a covariate is missing at wave 2, then use wave 1 information 
                                                                    log_income=log(income_num)) %>%  mutate (temp_exec=ifelse(is.na(w2_senas_exec),w1_senas_exec,w2_senas_exec),
                                                                                                         temp_vm=ifelse(is.na(w2_senas_vrmem),w1_senas_vrmem,w2_senas_vrmem),
                                                                                                         temp_depression=ifelse(is.na(w2_depression),w1_depression,w2_depression),
                                                                                                         temp_cd=ifelse(is.na(w2_cd),w1_cd,w2_cd),
                                                                                                         temp_income=ifelse(is.na(w2_log_income),log_income,w2_log_income),
                                                                                                         temp_sleep_all=ifelse(is.na(w2_sleep_all),w1_sleep_all,w2_sleep_all),
                                                                                                         temp_sleep_apnea=ifelse(is.na(w2_sleep_apnea),w1_sleep_apnea,w2_sleep_apnea),
                                                                                                         temp_pa=ifelse(is.na(w2_pa),w1_pa,w2_pa)) %>%ungroup




####create inverse probability weights 
impc2 <-  impc_long %>% filter(wave=='w1') %>% 
  group_nest(.imp) %>%
  mutate(fit_deno = map(data, function(x) glm(lost_w2_cat ~ base_age_c+ gender +race+ log_income + edu + w1_depression + w1_cd+w1_pa+ w1_sleep_all+
                                                w1_sleep_apnea+w1_senas_exec+w1_senas_vrmem, data=x, family = binomial))) %>%
  mutate(fit_num = map(data, function(x) glm(lost_w2_cat ~ base_age_c+ gender +race, data=x, family = binomial))) %>%
  mutate(data = map2(data, fit_deno, function(x,y) x %>% mutate(cond.p_deno = predict(y,x, type = "response")))) %>%
  mutate(data = map2(data, fit_num, function(x,y) x %>% mutate(cond.p_num = predict(y,x, type = "response")))) %>%
  mutate(fit_deno_w3 = map(data, function(x) glm(lost_w3_cat ~ base_age_c+ gender +race+ temp_income + edu + temp_depression + temp_cd+temp_pa+ temp_sleep_all
                                                 + temp_sleep_apnea+temp_exec+temp_vm, data=x, family = binomial))) %>%
  mutate(fit_num_w3 = map(data, function(x) glm(lost_w3_cat ~ base_age_c+ gender +race, data=x, family = binomial))) %>%
  mutate(data = map2(data, fit_deno_w3, function(x,y) x %>% mutate(cond.p_deno_w3 = predict(y,x, type = "response")))) %>%
  mutate(data = map2(data, fit_num_w3, function(x,y) x %>% mutate(cond.p_num_w3 = predict(y,x, type = "response")))) %>%
  dplyr:: select(-fit_deno,-fit_num,-fit_deno_w3,-fit_num_w3) %>%
  unnest() %>%
  arrange(.id) %>% arrange(.imp) %>%
  # mutate(cond.p = ifelse(wave == "w1", 1, cond.p)) %>%
  # na.omit() %>%
  mutate(ipcw_w2 = cond.p_num/cond.p_deno) %>%
  mutate(ipcw_w3 = cond.p_num_w3/cond.p_deno_w3,
         ipcw_w1=1) %>%
  ungroup()


wt<- impc2 %>% select (.imp,studyid,ipcw_w1,ipcw_w2,ipcw_w3) 

wt_long<- wt %>% group_by(.imp) %>% tidyr::pivot_longer(
  cols = c("ipcw_w1","ipcw_w2","ipcw_w3"),
  names_to = "wave",
  names_prefix = "ipcw_",
  values_to = "ipcw"
)


####merge back 

impc_long  <- impc_long %>% left_join(wt_long, by=c("studyid","wave",".imp"))


###save the imputed data
saveRDS(imp2, 'results/01_data/imp2.RDS')
saveRDS(impc_long, 'results/01_data/impc_long.RDS')

