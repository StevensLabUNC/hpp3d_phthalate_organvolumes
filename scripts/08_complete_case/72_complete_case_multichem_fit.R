library(tidyverse)
library(qgcomp)

source("scripts\\99_utils\\config.R")

comp_brain <- read.csv("derived_data\\complete_brain.csv")
comp_liver <- read.csv("derived_data\\complete_liver.csv")
comp_brain_liver <- read.csv("derived_data\\complete_brain_liver.csv")
comp_liver_efw <- read.csv("derived_data\\complete_liver_efw.csv")
comp_liver_femur <- read.csv("derived_data\\complete_liver_femur.csv")
comp_brain_efw <- read.csv("derived_data\\complete_brain_efw.csv")
comp_brain_femur <- read.csv("derived_data\\complete_brain_femur.csv")


model_sum <- function(fit, digits, outcome) {
  est <- fit$coef[[2]]
  se <- sqrt(fit$var.psi)
  x <- 1 - 0.05/2
  tStat <- est / se
  pval <- round(2 * pt(-abs(tStat), df = fit$df), digits)
  lcl <- est - qt(x, df = fit$df) * se
  ucl <- est + qt(x, df = fit$df) * se
  est <- 100 * ((2 ** est) - 1); # Convert to percent difference
  lcl <- 100 * ((2 ** lcl) - 1); # Convert to percent difference
  ucl <- 100 * ((2 ** ucl) - 1); # Convert to percent difference
  ci <- str_c(round(lcl, 2), ", ", round(ucl, 2))
  estci <- str_c(round(est, 2), " (", round(lcl, 2), ", ", round(ucl,2), ")")
  label <- outcome
  results <- cbind(outcome, est, ci, estci, lcl, ucl, pval)
  results
}

qgcompmod.fit <- function(data, out, covs, exps, mod.description){
  
  formula <- as.formula(paste(out, "~", paste(c(exps, covs), collapse = "+")))
  
  qg.fit.imp <-  qgcomp.boot(f = formula,
                                expnms = exps,
                                family = "gaussian",
                                id = "Record",
                                q = NULL,
                                seed = 13, 
                                data = data)
  
  qg.psi <- model_sum(qg.fit.imp, 3, mod.description)
  qg.psi
}

run_outcome_models <- function(data, outcome, label){
  
  ## Run models - Preg Average exposure
  adj.lmw   <- qgcompmod.fit(data, outcome, cov, preg_log_lmw, paste("Adjusted model for LMWP,", label))
  
  adj.hmw   <- qgcompmod.fit(data, outcome, cov, preg_log_hmw, paste("Adjusted model for HMWP,", label))
  
  adj.rep   <- qgcompmod.fit(data, outcome, cov, preg_log_rep, paste("Adjusted model for replacements,", label))
  
  ## Combine results
  combine.results <- rbind(adj.lmw, adj.hmw, adj.rep)
  
  ## Save to CSV
  out_file <- paste0("results\\models\\04_complete_case\\complete_case_multichem_", label, ".csv")
  write.csv(combine.results, file = out_file)
}

run_outcome_models_lin <- function(data, outcome, label){
  
  ## Run models - Preg Average exposure
  adj.lmw   <- qgcompmod.fit(data, outcome, cov[-2], preg_log_lmw, paste("Adjusted model for LMWP,", label))
  
  adj.hmw   <- qgcompmod.fit(data, outcome, cov[-2], preg_log_hmw, paste("Adjusted model for HMWP,", label))
  
  adj.rep   <- qgcompmod.fit(data, outcome, cov[-2], preg_log_rep, paste("Adjusted model for replacements,", label))
  
  ## Combine results
  combine.results <- rbind(adj.lmw, adj.hmw, adj.rep)
  
  ## Save to CSV
  out_file <- paste0("results\\models\\04_complete_case\\complete_case_multichem_", label, ".csv")
  write.csv(combine.results, file = out_file)
}

run_outcome_models(comp_brain, "log_brain", "brain")
run_outcome_models(comp_liver, "log_liver", "liver")
run_outcome_models(comp_brain_liver, "log_brain_liver", "brain_liver")
run_outcome_models_lin(comp_liver_efw, "log_liver_efw", "liver_efw")
run_outcome_models_lin(comp_liver_femur, "log_liver_femur", "liver_femur")
run_outcome_models_lin(comp_brain_efw, "log_brain_efw", "brain_efw")
run_outcome_models_lin(comp_brain_femur, "log_brain_femur", "brain_femur")
