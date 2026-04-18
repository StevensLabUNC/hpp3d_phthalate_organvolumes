library(tidyverse)
library(mice)
library(qgcomp)
library(qgcompint)
library(mitools)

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

explist_lmw <- c("preg_mep", "preg_dnbp", "preg_dibp")
explist_hmw <- c("preg_mbzp", "preg_mcpp", "preg_dehp", "preg_dinp", "preg_mcnp")
explist_rep <- c("preg_dehtp", "preg_dinch")

explist_log_lmw <- paste0("log_", explist_lmw)
explist_log_hmw <- paste0("log_", explist_hmw)
explist_log_rep <- paste0("log_", explist_rep)

explist_iqr_lmw <- paste0("iqr_", explist_lmw)
explist_iqr_hmw <- paste0("iqr_", explist_hmw)
explist_iqr_rep <- paste0("iqr_", explist_rep)

sexint.unadj.cov <- c('ga_us', 'ga_sq', 'sex_nb')

# function for calculating p-value of interaction
MIcombine.pval <- function(MIcombineRes, digits, outcome) {
  est <- MIcombineRes$coefficients
  se <- sqrt(diag(MIcombineRes$variance))
  x <- 1 - 0.05/2
  tStat <- MIcombineRes$coefficients / sqrt(diag(MIcombineRes$variance))
  pval <- round(2 * pt(-abs(tStat), df = MIcombineRes$df), digits)
  label <- outcome
  results <- cbind(outcome, pval["mixture:sex_nbMale"])
  results
} 

# model fitting with sex interaction
qgcompmod.fit.int <- function(out, covs, exps, mod.description, data){
  qgformula <- reformulate(c(exps, covs), response = out)
  
  qg.fit.imp <- list(
    analyses = lapply(1:10, function(x) {
      dat <- data[data$.imp == x, ]
      qgcomp.emm.glm.ee(f = qgformula,
                        expnms = exps,
                        emmvar = "sex_nb",
                        family = gaussian(),
                        id = "Record",
                        q = NULL,
                        seed = 13,
                        data = dat)
    })
  )
  
  qg.psi <- MIcombine.pval(MIcombine(qg.fit.imp$analyses), 3, mod.description)
  qg.psi 
}

run_outcome_models <- function(outcome, label){
  
  ## Run models - Preg Average exposure
  unadj.lmw <- qgcompmod.fit.int(outcome, sexint.unadj.cov, preg_iqr_lmw, paste("Unadjusted model for LMWP,", outcome), imp_data)
  adj.lmw   <- qgcompmod.fit.int(outcome, cov, preg_iqr_lmw, paste("Adjusted model for LMWP,", outcome), imp_data)
  
  unadj.hmw <- qgcompmod.fit.int(outcome, sexint.unadj.cov, preg_iqr_hmw, paste("Unadjusted model for HMWP,", outcome), imp_data)
  adj.hmw   <- qgcompmod.fit.int(outcome, cov, preg_iqr_hmw, paste("Adjusted model for HMWP,", outcome), imp_data)
  
  unadj.rep <- qgcompmod.fit.int(outcome, sexint.unadj.cov, preg_iqr_rep, paste("Unadjusted model for replacements,", outcome), imp_data)
  adj.rep   <- qgcompmod.fit.int(outcome, cov, preg_iqr_rep, paste("Adjusted model for replacements,", outcome), imp_data)
  
  ## Combine results
  combine.results <- rbind(unadj.lmw, adj.lmw, 
                           unadj.hmw, adj.hmw, 
                           unadj.rep, adj.rep)
  
  
  ## Save to CSV
  out_file <- paste0("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_", label, ".csv")
  write.csv(combine.results, file = out_file)
}

run_outcome_models("log_liver", "liver")
run_outcome_models("log_brain", "brain")
run_outcome_models("log_liver_efw", "liver_efw")
run_outcome_models("log_brain_efw", "brain_efw")
run_outcome_models("log_liver_femur", "liver_femur")
run_outcome_models("log_brain_femur", "brain_femur")
run_outcome_models("log_brain_liver", "brain_liver")
