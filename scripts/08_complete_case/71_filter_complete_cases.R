library(tidyverse)

source("scripts\\99_utils\\config.R")

data <- read.csv("derived_data\\cleaned_dataset.csv") %>% 
  filter(!(is.na(ga_us))) %>% 
  mutate(log_efw = log2(bio_efw)) %>% 
  filter(a_sample == 1) %>% 
  mutate(drugs_new = factor(drugs_new, levels = c("No drugs", "Drugs")),
         alcohol_new = factor(alcohol_new, levels = c("No alcohol", "Alcohol")),
         smoking = factor(smoking, levels = c("Never smoked", "Smoked during 3 months before pregnancy")),
         sex_nb = factor(sex_nb, levels = c("Female", "Male")),
         highest_edu_r = factor(highest_edu_r, levels = c("High school graduate or below", "Some college, technical school or associates degree", "4-year college degree")),
         race_eth = factor(race_eth, levels = c("Black Non-Hispanic", "White Non-Hispanic", "Other")),
         Any_prior_preg = factor(Any_prior_preg, levels = c("Yes", "No")),
         clinicsite = factor(clinicsite, levels = c("EVMS", "UTMB")),
         marital_status_r = factor(marital_status_r, levels = c("Married / Living with Partner", "Single/Divorced/Widowed/Separated")),
         insurance_r = factor(insurance_r, levels = c("Public/Medicaid", "Private Insurance/Self-pay/Uninsured")),
         employment = factor(employment, levels = c("None", "Full-Time", "Part-Time")),
         income = factor(income, levels = c("Less than $30,000", "$30,000-$39,999", "$40,000-$49,999", "$50,000-$74,999", "$75,000-$99,999", "More than $100,000")),
         SGA = factor(SGA, levels = c("0", "1")),
         LGA = factor(LGA, levels = c("0", "1"))) %>% 
  select(Record, visit, ga_us, ga_sq,
         log_brain, log_liver,
         log_efw, bio_femurlength,
         all_of(c(preg_log_lmw, preg_log_hmw, preg_log_rep)),
         all_of(cov)) %>% 
  mutate(log_brain_liver = log2((2**log_brain)/(2**log_liver)),
         log_liver_efw = log2((2**log_liver)/(2**log_efw)),
         log_liver_femur = log2((2**log_liver) / bio_femurlength),
         log_brain_efw = log2((2**log_brain)/(2**log_efw)),
         log_brain_femur = log2((2**log_brain) / bio_femurlength))

comp_brain <- data %>% 
  select(-c(log_liver, log_brain_liver, log_efw, bio_femurlength,
            log_liver_efw, log_liver_femur, log_brain_efw, log_brain_femur)) %>% 
  filter(complete.cases(.))

write.csv(comp_brain, "derived_data\\complete_brain.csv", row.names = FALSE)

comp_liver <- data %>% 
  select(-c(log_brain, log_brain_liver,log_efw, bio_femurlength,
            log_liver_efw, log_liver_femur, log_brain_efw, log_brain_femur)) %>% 
  filter(complete.cases(.))

write.csv(comp_liver, "derived_data\\complete_liver.csv", row.names = FALSE)

comp_brain_liver <- data %>% 
  select(-c(log_liver, log_brain, log_efw, bio_femurlength,
            log_liver_efw, log_liver_femur, log_brain_efw, log_brain_femur)) %>% 
  filter(complete.cases(.))

write.csv(comp_brain_liver, "derived_data\\complete_brain_liver.csv", row.names = FALSE)

comp_liver_efw <- data %>% 
  filter(visit %in% c(1, 7)) %>% 
  select(-c(log_liver, log_brain, log_brain_liver, log_efw, bio_femurlength,
            log_liver_femur, log_brain_efw, log_brain_femur)) %>% 
  filter(complete.cases(.))

write.csv(comp_liver_efw, "derived_data\\complete_liver_efw.csv", row.names = FALSE)

comp_liver_femur <- data %>% 
  filter(visit %in% c(1, 7)) %>% 
  select(-c(log_liver, log_brain, log_brain_liver, log_efw, bio_femurlength,
            log_liver_efw, log_brain_efw, log_brain_femur)) %>% 
  filter(complete.cases(.))

write.csv(comp_liver_femur, "derived_data\\complete_liver_femur.csv", row.names = FALSE)

comp_brain_efw <- data %>% 
  filter(visit %in% c(1, 7)) %>% 
  select(-c(log_liver, log_brain, log_brain_liver, log_efw, bio_femurlength,
            log_liver_efw, log_liver_femur, log_brain_femur)) %>% 
  filter(complete.cases(.))

write.csv(comp_brain_efw, "derived_data\\complete_brain_efw.csv", row.names = FALSE)

comp_brain_femur <- data %>% 
  filter(visit %in% c(1, 7)) %>% 
  select(-c(log_liver, log_brain, log_brain_liver, log_efw, bio_femurlength,
            log_liver_efw, log_liver_femur, log_brain_efw)) %>% 
  filter(complete.cases(.))

write.csv(comp_brain_femur, "derived_data\\complete_brain_femur.csv", row.names = FALSE)
