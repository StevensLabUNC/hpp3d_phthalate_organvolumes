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

# Function for pooling results
pool_qgcomp_mi <- function(fit_list, conf_level = 0.95){
  
  coef_names <- names(coef(fit_list$analyses[[1]]))
  
  coef_mat <- do.call(rbind, lapply(fit_list$analyses, function(x) {
    coef(x)[coef_names]
  }))
  
  se_mat <- do.call(rbind, lapply(fit_list$analyses, function(x) {
    sqrt(diag(vcov(x)[coef_names, coef_names, drop = FALSE]))
  }))
  
  m <- length(fit_list$analyses)
  
  U_bar <- colMeans(se_mat^2)
  Q_bar <- colMeans(coef_mat)
  B <- apply(coef_mat, 2, var)
  T_var <- U_bar + (1 + 1/m) * B
  pooled_se <- sqrt(T_var)
  
  df <- ifelse(
    B == 0,
    Inf,
    (m - 1) * (1 + U_bar / ((1 + 1/m) * B))^2
  )
  
  alpha <- 1 - conf_level
  crit <- qt(1 - alpha / 2, df = df)
  
  out <- data.frame(term = names(Q_bar),
                    estimate = Q_bar,
                    std.error = pooled_se,
                    conf.low = Q_bar - crit * pooled_se,
                    conf.high = Q_bar + crit * pooled_se,
                    statistic = Q_bar / pooled_se,
                    pval = 2 * pt(abs(Q_bar / pooled_se), df = df, lower.tail = FALSE)) %>% 
    filter(term != "(Intercept)")
  
  out
}

qgcompmod.fit.int <- function(out, covs, exps1, exps2, mix1_name, mix2_name, outcome_name, adj_level, data){
  qgformula <- reformulate(c(exps1, exps2, covs), response = out)
  
  qg.fit.imp <- list(
    analyses = lapply(1:10, function(x) {
      dat <- data[data$.imp == x, ]
      qgcomp.glm.multi(f = qgformula,
                            data = dat,
                            mix1 = exps1,
                            mix2 = exps2,
                            interaction = TRUE,
                            id = "Record",
                            q = NULL,
                            centering = "median",
                            B = 200,
                            seed = qgcomp_seed + x - 1)
    })
  )
  
  results <- pool_qgcomp_mi(qg.fit.imp) %>% 
    mutate(est = 100 * ((2 ** estimate) - 1),
           lcl = 100 * ((2 ** conf.low) - 1),
           ucl = 100 * ((2 ** conf.high) - 1),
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
  
  unadj <- qgcompmod.fit.int(out, unadj.cov, exps1, exps2, mix1_name, mix2_name, outcome_name, "unadj", data)
  adj <- qgcompmod.fit.int(out, cov, exps1, exps2, mix1_name, mix2_name, outcome_name, "adj", data)
  
  comb <- rbind(unadj, adj)
  comb
}

liver_lmw <- run_models("log_liver", preg_log_hmw, preg_log_lmw, imp_data)
write.csv(liver_lmw, "results\\models\\05_mixture_interaction\\mix_interaction_liver_hmw_lmw.csv", row.names = FALSE)

liver_rep <- run_models("log_liver", preg_log_hmw, preg_log_rep, imp_data)
write.csv(liver_rep, "results\\models\\05_mixture_interaction\\mix_interaction_liver_hmw_rep.csv", row.names = FALSE)

brain_liver_lmw <- run_models("log_brain_liver", preg_log_hmw, preg_log_lmw, imp_data)
write.csv(brain_liver_lmw, "results\\models\\05_mixture_interaction\\mix_interaction_brain_liver_hmw_lmw.csv", row.names = FALSE)

brain_liver_rep <- run_models("log_brain_liver", preg_log_hmw, preg_log_rep, imp_data)
write.csv(brain_liver_rep, "results\\models\\05_mixture_interaction\\mix_interaction_brain_liver_hmw_rep.csv", row.names = FALSE)

liver_efw_lmw <- run_models("log_liver_efw", preg_log_hmw, preg_log_lmw, imp_data)
write.csv(liver_efw_lmw, "results\\models\\05_mixture_interaction\\mix_interaction_liver_efw_hmw_lmw.csv", row.names = FALSE)

liver_efw_rep <- run_models("log_liver_efw", preg_log_hmw, preg_log_rep, imp_data)
write.csv(liver_efw_rep, "results\\models\\05_mixture_interaction\\mix_interaction_liver_efw_hmw_rep.csv", row.names = FALSE)

liver_femur_lmw <- run_models("log_liver_femur", preg_log_hmw, preg_log_lmw, imp_data)
write.csv(liver_femur_lmw, "results\\models\\05_mixture_interaction\\mix_interaction_liver_femur_hmw_lmw.csv", row.names = FALSE)

liver_femur_rep <- run_models("log_liver_femur", preg_log_hmw, preg_log_rep, imp_data)
write.csv(liver_femur_rep, "results\\models\\05_mixture_interaction\\mix_interaction_liver_femur_hmw_rep.csv", row.names = FALSE)