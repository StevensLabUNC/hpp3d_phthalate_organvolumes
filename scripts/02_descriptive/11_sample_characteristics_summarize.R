library(tidyverse)
library(gtsummary)
library(gt)

data <- read.csv("derived_data//cleaned_dataset.csv") %>% 
  mutate(Any_prior_preg = ifelse(Any_prior_preg == "Yes", "Any prior pregnancy", "No prior pregnancy"))

table1_enrolled <- data %>% 
  filter(visit == 1) %>% 
  tbl_summary(include = c(age, race_eth, highest_edu_r, Any_prior_preg, smoking, alcohol_new, drugs_new, bmi, sex_nb, clinicsite),
              statistic = list(all_continuous() ~ "{mean} ({sd})"),
              label = c(age ~ "Maternal age", race_eth ~ "Race and ethnicity", highest_edu_r ~ "Education", Any_prior_preg ~ "Parity",
                        smoking ~ "Smoking", alcohol_new ~ "Alcohol use", drugs_new ~ "Drug use", bmi ~ "BMI", sex_nb ~ "Newborn sex", clinicsite ~ "Clinic Site"),
              missing_text = "Missing",
              digits = all_continuous() ~ 1) %>% 
  bold_labels() %>% 
  modify_caption("Enrolled Sample")

gtsave(as_gt(table1_enrolled), "results\\tables\\01_descriptive\\table_sample_characteristics_full.html")


table1_analytic <- data %>% 
  filter(visit == 1) %>% 
  filter(a_sample == 1) %>% 
  tbl_summary(include = c(age, race_eth, highest_edu_r, Any_prior_preg, smoking, alcohol_new, drugs_new, bmi, sex_nb, clinicsite),
              statistic = list(all_continuous() ~ "{mean} ({sd})"),
              label = c(age ~ "Maternal age", race_eth ~ "Race and ethnicity", highest_edu_r ~ "Education", Any_prior_preg ~ "Parity",
                        smoking ~ "Smoking", alcohol_new ~ "Alcohol use", drugs_new ~ "Drug use", bmi ~ "BMI", sex_nb ~ "Newborn sex", clinicsite ~ "Clinic Site"),
              missing_text = "Missing",
              digits = all_continuous() ~ 1) %>% 
  bold_labels() %>% 
  modify_caption("Analytic Sample")

gtsave(as_gt(table1_analytic), "results\\tables\\01_descriptive\\table_sample_characteristics_analytic.html")

