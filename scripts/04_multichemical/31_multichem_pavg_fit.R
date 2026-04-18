library(tidyverse)
library(mice)
library(qgcomp)
library(mitools)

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
         log_brain_liver = log2(brain_liver))


# function for calculating results
MIcombinevals <- function(MIcombineRes, digits, outcome) {
  est <- MIcombineRes$coefficients
  se <- sqrt(diag(MIcombineRes$variance))
  x <- 1 - 0.05/2
  tStat <- MIcombineRes$coefficients / sqrt(diag(MIcombineRes$variance))
  pval <- round(2 * pt(-abs(tStat), df = MIcombineRes$df), digits)
  lcl <- (MIcombineRes$coefficients) - qt(x, df = MIcombineRes$df) * se
  ucl <- (MIcombineRes$coefficients) + qt(x, df = MIcombineRes$df) * se
  est <- 100 * ((2 ** est) - 1); # Convert to percent difference
  lcl <- 100 * ((2 ** lcl) - 1); # Convert to percent difference
  ucl <- 100 * ((2 ** ucl) - 1); # Convert to percent difference
  ci <- str_c(round(lcl, 2), ", ", round(ucl, 2))
  estci <- str_c(round(est, 2), " (", round(lcl, 2), ", ", round(ucl,2), ")")
  label <- outcome
  results <- cbind(outcome, est, ci, estci, lcl, ucl, pval)
  results[2,]
}

# model fitting with bootstrapping, no co-chemical adjustments
qgcompmod.fit <- function(out, covs, exps, mod.description){
  
  formula <- as.formula(paste(out, "~", paste(c(exps, covs), collapse = "+")))
  
  qg.fit.imp <- list(
    analyses = lapply(1:10,
                      function(x) qgcomp.boot(f = formula,
                                              expnms = exps,
                                              family = "gaussian",
                                              id = "Record",
                                              q = NULL,
                                              seed = 13, 
                                              data = imp_data[imp_data$.imp == x, ])))

    qg.psi <- MIcombinevals(MIcombine(qg.fit.imp$analyses), 3, mod.description)
    qg.psi
}

# run adjusted/unadjusted models for each mixture, pregnancy-average exposures
run_outcome_models <- function(outcome, label){

  ## Run models - Preg Average exposure
  unadj.lmw <- qgcompmod.fit(outcome, unadj.cov, preg_iqr_lmw, paste("Unadjusted model for LMWP,", label))
  adj.lmw   <- qgcompmod.fit(outcome, cov, preg_iqr_lmw, paste("Adjusted model for LMWP,", label))
  
  unadj.hmw <- qgcompmod.fit(outcome, unadj.cov, preg_iqr_hmw, paste("Unadjusted model for HMWP,", label))
  adj.hmw   <- qgcompmod.fit(outcome, cov, preg_iqr_hmw, paste("Adjusted model for HMWP,", label))
  
  unadj.rep <- qgcompmod.fit(outcome, unadj.cov, preg_iqr_rep, paste("Unadjusted model for replacements,", label))
  adj.rep   <- qgcompmod.fit(outcome, cov, preg_iqr_rep, paste("Adjusted model for replacements,", label))
  
  ## Combine results
  combine.results <- rbind(unadj.lmw, adj.lmw,
                           unadj.hmw, adj.hmw, 
                           unadj.rep, adj.rep)
  
  ## Save to CSV
  out_file <- paste0("results\\models\\01_multichemical\\preg_average\\preg_average_", label, ".csv")
  write.csv(combine.results, file = out_file)
}

run_outcome_models("log_liver", "liver")
run_outcome_models("log_brain", "brain")
run_outcome_models("log_liver_efw", "liver_efw")
run_outcome_models("log_brain_efw", "brain_efw")
run_outcome_models("log_liver_femur", "liver_femur")
run_outcome_models("log_brain_femur", "brain_femur")
run_outcome_models("log_brain_liver", "brain_liver")

