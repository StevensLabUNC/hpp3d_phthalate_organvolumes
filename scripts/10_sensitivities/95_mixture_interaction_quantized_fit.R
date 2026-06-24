# devtools::install_github("cmowrer13/qgcomp.multi")

library(qgcomp.multi)
library(tidyverse)
library(mice)
library(mitools)

set.seed(13)
qgcomp_seed <- 13

source("scripts\\99_utils\\config.R")

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>% 
  filter(.imp > 0) %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  mutate(brain = 2^(log_brain),
         liver = 2^(log_liver),
         efw = 2^(log_efw))  %>% 
  mutate(brain_efw = brain / efw,
         liver_efw = liver / efw,
         brain_femur = brain / bio_femurlength,
         liver_femur = liver / bio_femurlength,
         brain_liver = brain / liver) %>% 
  mutate(log_brain_efw = log2(brain_efw),
         log_liver_efw = log2(liver_efw),
         log_brain_femur = log2(brain_femur),
         log_liver_femur = log2(liver_femur),
         log_brain_liver = log2(brain_liver)) %>% 
  mutate(sex_nb = as.factor(sex_nb),
         Any_prior_preg = as.factor(Any_prior_preg),
         race_eth = case_when(race_eth == "Black Non-Hispanic" ~ "BlackNonHispanic",
                              race_eth == "White Non-Hispanic" ~ "WhiteNonHispanic",
                              race_eth == "Other" ~ "Other"),
         highest_edu_r = case_when(highest_edu_r == "4-year college degree" ~ "4YearCollege",
                                   highest_edu_r == "High school graduate or below" ~ "HSGradOrBelow",
                                   highest_edu_r == "Some college, technical school or associates degree" ~ "SomeCollege"),
         smoking = case_when(smoking == "Never smoked" ~ "No",
                             smoking == "Smoked during 3 months before pregnancy" ~ "Yes"),
         drugs_new = case_when(drugs_new == "Drugs" ~ "Yes",
                               drugs_new == "No drugs" ~ "No"),
         alcohol_new = case_when(alcohol_new == "Alcohol" ~ "Yes",
                                 alcohol_new == "No alcohol" ~ "No")) %>% 
  mutate(race_eth = as.factor(race_eth),
         highest_edu_r = as.factor(highest_edu_r),
         smoking = as.factor(smoking),
         drugs_new = as.factor(drugs_new),
         alcohol_new = as.factor(alcohol_new))

imp_list <- imp_data %>% 
  split(imp_data$.imp)

qgcompmod.fit.int <- function(out, covs, exps1, exps2, mix1_name, mix2_name, outcome_name, adj_level, data){
  qgformula <- reformulate(c(exps1, exps2, covs), response = out)
  
  qg.fit.imp <- qgcomp.glm.multi.mi(f = qgformula,
                                    data = data,
                                    mix1 = exps1,
                                    mix2 = exps2,
                                    interaction = TRUE,
                                    id = "Record",
                                    q = 4,
                                    B = 200,
                                    parallel = TRUE,
                                    workers = 12,
                                    seed = qgcomp_seed)
  
  results <- data.frame(
    est = 100 * ((2 ** coef(qg.fit.imp))[2:4] - 1),
    lcl = 100 * ((2 ** (coef(qg.fit.imp)[2:4] - 1.96 * diag(vcov(qg.fit.imp)[2:4, 2:4]))) - 1),
    ucl = 100 * ((2 ** (coef(qg.fit.imp)[2:4] + 1.96 * diag(vcov(qg.fit.imp)[2:4, 2:4]))) - 1),
    pval = summary(qg.fit.imp)$msm_table$Pr[2:4],
    label = c(mix1_name, 
              mix2_name, 
              paste(mix1_name, ":", mix2_name)),
    adj = adj_level,
    outcome = outcome_name) %>% 
    select(outcome, label, adj, est, lcl, ucl, pval)
  results
}

run_models <- function(out, exps1, exps2, data){
  
  mix1_name <- deparse(substitute(exps1))
  mix2_name <- deparse(substitute(exps2))
  outcome_name <- out
  adj <- qgcompmod.fit.int(out, cov, exps1, exps2, mix1_name, mix2_name, outcome_name, "adj", data)
  
  adj
}

liver_lmw <- run_models("log_liver", preg_log_hmw, preg_log_lmw, imp_list)
write.csv(liver_lmw, "results\\models\\06_sensitivities\\mix_interaction_quant_liver_hmw_lmw.csv", row.names = FALSE)

liver_rep <- run_models("log_liver", preg_log_hmw, preg_log_rep, imp_list)
write.csv(liver_rep, "results\\models\\06_sensitivities\\mix_interaction_quant_liver_hmw_rep.csv", row.names = FALSE)

brain_liver_lmw <- run_models("log_brain_liver", preg_log_hmw, preg_log_lmw, imp_list)
write.csv(brain_liver_lmw, "results\\models\\06_sensitivities\\mix_interaction_quant_brain_liver_hmw_lmw.csv", row.names = FALSE)

brain_liver_rep <- run_models("log_brain_liver", preg_log_hmw, preg_log_rep, imp_list)
write.csv(brain_liver_rep, "results\\models\\06_sensitivities\\mix_interaction_quant_brain_liver_hmw_rep.csv", row.names = FALSE)

liver_efw_lmw <- run_models("log_liver_efw", preg_log_hmw, preg_log_lmw, imp_list)
write.csv(liver_efw_lmw, "results\\models\\06_sensitivities\\mix_interaction_quant_liver_efw_hmw_lmw.csv", row.names = FALSE)

liver_efw_rep <- run_models("log_liver_efw", preg_log_hmw, preg_log_rep, imp_list)
write.csv(liver_efw_rep, "results\\models\\06_sensitivities\\mix_interaction_quant_liver_efw_hmw_rep.csv", row.names = FALSE)

liver_femur_lmw <- run_models("log_liver_femur", preg_log_hmw, preg_log_lmw, imp_list)
write.csv(liver_femur_lmw, "results\\models\\06_sensitivities\\mix_interaction_quant_liver_femur_hmw_lmw.csv", row.names = FALSE)

liver_femur_rep <- run_models("log_liver_femur", preg_log_hmw, preg_log_rep, imp_list)
write.csv(liver_femur_rep, "results\\models\\06_sensitivities\\mix_interaction_quant_liver_femur_hmw_rep.csv", row.names = FALSE)
