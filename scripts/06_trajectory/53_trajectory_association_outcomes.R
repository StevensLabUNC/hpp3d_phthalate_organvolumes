library(tidyverse)
library(lcmm)
library(gtsummary)
library(gt)

source("scripts\\99_utils\\config.R")

raw_data_path <- Sys.getenv("RAW_DATA")

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>%
  filter(.imp == 0) %>% 
  filter(visit %in% c(1, 4, 5, 7)) %>% 
  mutate(brain = 2^(log_brain),
         liver = 2^(log_liver),
         efw = 2^(log_efw))

mod4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_multivariate.rds")
mbrain4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_brain.rds")
mliver4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_liver.rds")
mefw4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_efw.rds")

post <- predictClass(mod4, imp_data, subject = "Record")

outs <- read_csv(raw_data_path) %>% 
  select(Record, all_of(demographics),
         gdm_mom, preeclampsia_mom, sup_preeclampsia_mom, ghypertension_mom,
         ga_weeks_delivery, wgtg_nb, apgar_5min_nb, nicu) %>% 
  group_by(Record) %>% 
  slice(1) %>% 
  ungroup()

outs <- outs %>% 
  mutate(hdp_mom = ifelse((preeclampsia_mom == "Yes" | 
                             sup_preeclampsia_mom == "Yes" |
                             ghypertension_mom == "Yes"), "Yes", "No"),
         apgar_bin = ifelse(as.numeric(apgar_5min_nb) < 7, "< 7", ">= 7"))

postout <- merge(post, outs, all.x = TRUE, by = "Record")


class_table <- postout %>% 
  mutate(class = case_when(class == 1 ~ "Small",
                           class == 2 ~ "Medium with accelerated brain growth",
                           class == 3 ~ "Large",
                           class == 4 ~ "Medium with decelerated brain growth"),
         Any_prior_preg = ifelse(Any_prior_preg == "Yes", "Any prior pregnancy", "No prior pregnancy"),
         race_eth = case_when(race_eth == "Black Non-Hispanic" ~ "Black Non-Hispanic",
                              race_eth == "White Non-Hispanic" ~ "White Non-Hispanic",
                              race_eth %in% c("Hispanic", "Other") ~ "Other")) %>%
  mutate(class = factor(class, levels = c("Large", "Medium with accelerated brain growth",
                                          "Medium with decelerated brain growth", "Small"))) %>% 
  tbl_summary(include = c(age, race_eth, highest_edu_r, Any_prior_preg, smoking, alcohol_new, drugs_new, bmi, sex_nb,
                          wgtg_nb, ga_weeks_delivery, apgar_bin, nicu, gdm_mom, hdp_mom),
              by = class,
              type = list(hdp_mom ~ "categorical"),
              statistic = list(all_continuous() ~ "{mean} ({sd})",
                               all_categorical() ~ "{n} ({p})"),
              digits = list(all_continuous() ~ 1,
                            all_categorical() ~ c(0,1)),
              missing = "ifany",
              label = list(age ~ "Maternal age", race_eth ~ "Race and ethnicity", highest_edu_r ~ "Education", Any_prior_preg ~ "Parity",
                             smoking ~ "Smoking", alcohol_new ~ "Alcohol use", drugs_new ~ "Drug use", bmi ~ "BMI", sex_nb ~ "Newborn sex",
                             wgtg_nb ~ "Birthweight", ga_weeks_delivery ~ "Gestational age at delivery", apgar_bin ~ "5 min APGAR",
                             nicu ~ "NICU Admission", gdm_mom ~ "Gestational diabetes", hdp_mom ~ "Hypertensive disorders of pregnancy"),
              missing_text = "Missing") %>% 
  add_overall(last = FALSE) %>% 
  add_p(test = list(all_continuous() ~ "oneway.test",
                    all_categorical() ~ "fisher.test"),
        test.args = list(all_categorical() ~ list(simulate.p.value = TRUE, B = 10000)),
        pvalue_fun = ~style_pvalue(.x, digits = 3)) %>% 
  modify_header(label ~ "**Characteristic**",
                stat_0 ~ "**Overall** \nN = {n}",
                p.value ~ "**p-value**") %>% 
  bold_labels() %>% 
  modify_caption("Characteristics By Trajectory Group Assignment")

gtsave(as_gt(class_table), "results\\tables\\05_trajectory\\trajectory_group_table.html")
