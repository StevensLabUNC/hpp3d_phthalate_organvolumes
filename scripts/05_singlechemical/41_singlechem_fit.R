library(tidyverse)
library(mice)
library(mitools)
library(geepack)

source("scripts\\99_utils\\config.R")

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>% 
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
         alcohol_new = as.factor(alcohol_new)) %>% 
  as.mids()


explist_iqr <- c(preg_iqr_lmw, preg_iqr_hmw, preg_iqr_rep)


calculate_results <- function(gee_fit, digits, outcome) {
  est <- summary(pool(gee_fit))[2, ]$est
  se <- summary(pool(gee_fit))[2, ]$std.err
  pval <- round(summary(pool(gee_fit))[2, ]$p, 3)
  df <- summary(pool(gee_fit))[2, ]$df
  lcl <- est - qt(0.975, df = df) * se
  ucl <- est + qt(0.975, df = df) * se
  
  est <- 100 * ((2 ** est) - 1); # Convert to percent difference
  lcl <- 100 * ((2 ** lcl) - 1); # Convert to percent difference
  ucl <- 100 * ((2 ** ucl) - 1); # Convert to percent difference
  ci <- str_c(round(lcl, 2), ", ", round(ucl, 2))
  estci <- str_c(round(est, 2), " (", round(lcl, 2), ", ", round(ucl, 2), ")")
  results <- cbind(outcome, est, ci, estci, lcl, ucl, pval)
}

geemod.fit <- function(out, covs, exp, mod.description) {
  
  formula <- paste(out, "~", paste(c(exp, covs), collapse = "+"))
  
  fit <- with(imp_data,
              geeglm(formula = as.formula(formula),
                     id = Record,
                     family = gaussian(),
                     corstr = "ar1",
                     waves = visit))
  
  res <- calculate_results(fit, 3, mod.description)
  res
}

run_outcome_models <- function(outcome, label){
  
  ## Run models - Preg Average exposure
  unadj.mep <- geemod.fit(outcome, unadj.cov, "iqr_preg_mep", paste("Unadjusted model for MEP,", label))
  adj.mep   <- geemod.fit(outcome, cov, "iqr_preg_mep", paste("Adjusted model for MEP,", label))
  
  unadj.dnbp <- geemod.fit(outcome, unadj.cov, "iqr_preg_dnbp", paste("Unadjusted model for DNBP,", label))
  adj.dnbp   <- geemod.fit(outcome, cov, "iqr_preg_dnbp", paste("Adjusted model for DNBP,", label))
  
  unadj.dibp <- geemod.fit(outcome, unadj.cov, "iqr_preg_dibp", paste("Unadjusted model for DIBP,", label))
  adj.dibp   <- geemod.fit(outcome, cov, "iqr_preg_dibp", paste("Adjusted model for DIBP,", label))
  
  unadj.mbzp <- geemod.fit(outcome, unadj.cov, "iqr_preg_mbzp", paste("Unadjusted model for MBZP,", label))
  adj.mbzp   <- geemod.fit(outcome, cov, "iqr_preg_mbzp", paste("Adjusted model for MBZP,", label))
  
  unadj.mcpp <- geemod.fit(outcome, unadj.cov, "iqr_preg_mcpp", paste("Unadjusted model for MCPP,", label))
  adj.mcpp   <- geemod.fit(outcome, cov, "iqr_preg_mcpp", paste("Adjusted model for MCPP,", label))
  
  unadj.dehp <- geemod.fit(outcome, unadj.cov, "iqr_preg_dehp", paste("Unadjusted model for DEHP,", label))
  adj.dehp   <- geemod.fit(outcome, cov, "iqr_preg_dehp", paste("Adjusted model for DEHP,", label))
  
  unadj.dinp <- geemod.fit(outcome, unadj.cov, "iqr_preg_dinp", paste("Unadjusted model for DINP,", label))
  adj.dinp   <- geemod.fit(outcome, cov, "iqr_preg_dinp", paste("Adjusted model for DINP,", label))
  
  unadj.mcnp <- geemod.fit(outcome, unadj.cov, "iqr_preg_mcnp", paste("Unadjusted model for MCNP,", label))
  adj.mcnp   <- geemod.fit(outcome, cov, "iqr_preg_mcnp", paste("Adjusted model for MCNP,", label))
  
  unadj.dehtp <- geemod.fit(outcome, unadj.cov, "iqr_preg_dehtp", paste("Unadjusted model for DEHTP,", label))
  adj.dehtp   <- geemod.fit(outcome, cov, "iqr_preg_dehtp", paste("Adjusted model for DEHTP,", label))
  
  unadj.dinch <- geemod.fit(outcome, unadj.cov, "iqr_preg_dinch", paste("Unadjusted model for DINCH,", label))
  adj.dinch   <- geemod.fit(outcome, cov, "iqr_preg_dinch", paste("Adjusted model for DINCH,", label))
                           
  
  ## Combine results
  combine.results <- rbind(unadj.mep, adj.mep,
                           unadj.dnbp, adj.dnbp, 
                           unadj.dibp, adj.dibp,
                           unadj.mbzp, adj.mbzp,
                           unadj.mcpp, adj.mcpp,
                           unadj.dehp, adj.dehp,
                           unadj.dinp, adj.dinp,
                           unadj.mcnp, adj.mcnp,
                           unadj.dehtp, adj.dehtp,
                           unadj.dinch, adj.dinch)
  
  ## Save to CSV
  out_file <- paste0("results\\models\\02_singlechemical\\single_chemical_", label, ".csv")
  write.csv(combine.results, file = out_file)
}

run_outcome_models("log_liver", "liver")
run_outcome_models("log_brain", "brain")
run_outcome_models("log_liver_efw", "liver_efw")
run_outcome_models("log_brain_efw", "brain_efw")
run_outcome_models("log_liver_femur", "liver_femur")
run_outcome_models("log_brain_femur", "brain_femur")
run_outcome_models("log_brain_liver", "brain_liver")
