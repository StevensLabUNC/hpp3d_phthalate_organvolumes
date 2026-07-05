library(tidyverse)
library(geepack)

source("scripts\\99_utils\\config.R")

comp_brain <- read.csv("derived_data\\complete_brain.csv")
comp_liver <- read.csv("derived_data\\complete_liver.csv")
comp_brain_liver <- read.csv("derived_data\\complete_brain_liver.csv")
comp_liver_efw <- read.csv("derived_data\\complete_liver_efw.csv")
comp_liver_femur <- read.csv("derived_data\\complete_liver_femur.csv")
comp_brain_efw <- read.csv("derived_data\\complete_brain_efw.csv")
comp_brain_femur <- read.csv("derived_data\\complete_brain_femur.csv")

explist_log <- c(preg_log_lmw, preg_log_hmw, preg_log_rep)

calculate_results <- function(gee_fit, digits, outcome) {
  est <- summary(gee_fit)$coef[2, ]$Est
  se <- summary(gee_fit)$coef[2, ]$Std.err
  pval <- round(summary(gee_fit)$coef[2, ]$P, 3)
  df <- summary(gee_fit)$df[2]
  lcl <- est - qt(0.975, df = df) * se
  ucl <- est + qt(0.975, df = df) * se
  
  est <- 100 * ((2 ** est) - 1); # Convert to percent difference
  lcl <- 100 * ((2 ** lcl) - 1); # Convert to percent difference
  ucl <- 100 * ((2 ** ucl) - 1); # Convert to percent difference
  ci <- str_c(round(lcl, 2), ", ", round(ucl, 2))
  estci <- str_c(round(est, 2), " (", round(lcl, 2), ", ", round(ucl, 2), ")")
  results <- cbind(outcome, est, ci, estci, lcl, ucl, pval)
}

geemod.fit <- function(data, out, covs, exp, mod.description) {
  
  formula <- paste(out, "~", paste(c(exp, covs), collapse = "+"))
  
  fit <- geeglm(formula = as.formula(formula),
                   id = Record,
                   family = gaussian(),
                   corstr = "ar1",
                   waves = visit, data = data)
  
  res <- calculate_results(fit, 3, mod.description)
  res
}

run_outcome_models <- function(data, outcome, label){
  
  ## Run models - Preg Average exposure
  adj.mep   <- geemod.fit(data, outcome, cov, "log_preg_mep", paste("Adjusted model for MEP,", label))
  adj.dnbp   <- geemod.fit(data, outcome, cov, "log_preg_dnbp", paste("Adjusted model for DNBP,", label))
  adj.dibp   <- geemod.fit(data, outcome, cov, "log_preg_dibp", paste("Adjusted model for DIBP,", label))
  adj.mbzp   <- geemod.fit(data, outcome, cov, "log_preg_mbzp", paste("Adjusted model for MBZP,", label))
  adj.mcpp   <- geemod.fit(data, outcome, cov, "log_preg_mcpp", paste("Adjusted model for MCPP,", label))
  adj.dehp   <- geemod.fit(data, outcome, cov, "log_preg_dehp", paste("Adjusted model for DEHP,", label))
  adj.dinp   <- geemod.fit(data, outcome, cov, "log_preg_dinp", paste("Adjusted model for DINP,", label))
  adj.mcnp   <- geemod.fit(data, outcome, cov, "log_preg_mcnp", paste("Adjusted model for MCNP,", label))
  adj.dehtp   <- geemod.fit(data, outcome, cov, "log_preg_dehtp", paste("Adjusted model for DEHTP,", label))
  adj.dinch   <- geemod.fit(data, outcome, cov, "log_preg_dinch", paste("Adjusted model for DINCH,", label))
  
  
  ## Combine results
  combine.results <- rbind(adj.mep,
                           adj.dnbp, 
                           adj.dibp,
                           adj.mbzp,
                           adj.mcpp,
                           adj.dehp,
                           adj.dinp,
                           adj.mcnp,
                           adj.dehtp,
                           adj.dinch)
  
  ## Save to CSV
  out_file <- paste0("results\\models\\04_complete_case\\complete_case_single_chemical_", label, ".csv")
  write.csv(combine.results, file = out_file)
}

run_outcome_models_lin <- function(data, outcome, label){
  
  ## Run models - Preg Average exposure
  adj.mep   <- geemod.fit(data, outcome, cov[-2], "log_preg_mep", paste("Adjusted model for MEP,", label))
  adj.dnbp   <- geemod.fit(data, outcome, cov[-2], "log_preg_dnbp", paste("Adjusted model for DNBP,", label))
  adj.dibp   <- geemod.fit(data, outcome, cov[-2], "log_preg_dibp", paste("Adjusted model for DIBP,", label))
  adj.mbzp   <- geemod.fit(data, outcome, cov[-2], "log_preg_mbzp", paste("Adjusted model for MBZP,", label))
  adj.mcpp   <- geemod.fit(data, outcome, cov[-2], "log_preg_mcpp", paste("Adjusted model for MCPP,", label))
  adj.dehp   <- geemod.fit(data, outcome, cov[-2], "log_preg_dehp", paste("Adjusted model for DEHP,", label))
  adj.dinp   <- geemod.fit(data, outcome, cov[-2], "log_preg_dinp", paste("Adjusted model for DINP,", label))
  adj.mcnp   <- geemod.fit(data, outcome, cov[-2], "log_preg_mcnp", paste("Adjusted model for MCNP,", label))
  adj.dehtp   <- geemod.fit(data, outcome, cov[-2], "log_preg_dehtp", paste("Adjusted model for DEHTP,", label))
  adj.dinch   <- geemod.fit(data, outcome, cov[-2], "log_preg_dinch", paste("Adjusted model for DINCH,", label))
  
  
  ## Combine results
  combine.results <- rbind(adj.mep,
                           adj.dnbp, 
                           adj.dibp,
                           adj.mbzp,
                           adj.mcpp,
                           adj.dehp,
                           adj.dinp,
                           adj.mcnp,
                           adj.dehtp,
                           adj.dinch)
  
  ## Save to CSV
  out_file <- paste0("results\\models\\04_complete_case\\complete_case_single_chemical_", label, ".csv")
  write.csv(combine.results, file = out_file)
}

run_outcome_models(comp_brain, "log_brain", "brain")
run_outcome_models(comp_liver, "log_liver", "liver")
run_outcome_models(comp_brain_liver, "log_brain_liver", "brain_liver")
run_outcome_models_lin(comp_liver_efw, "log_liver_efw", "liver_efw")
run_outcome_models_lin(comp_liver_femur, "log_liver_femur", "liver_femur")
run_outcome_models_lin(comp_brain_efw, "log_brain_efw", "brain_efw")
run_outcome_models_lin(comp_brain_femur, "log_brain_femur", "brain_femur")
