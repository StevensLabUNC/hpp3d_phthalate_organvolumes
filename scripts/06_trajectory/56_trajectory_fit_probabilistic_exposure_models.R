library(tidyverse)
library(lcmm)
library(nnet)

source("scripts\\99_utils\\config.R")

adj_vars <- c("sex_nb", "age", "bmi", "race_eth", "highest_edu_r", "Any_prior_preg", "smoking", "drugs_new", "alcohol_new")

raw_data_path <- Sys.getenv("RAW_DATA")

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>%
  filter(.imp == 0) %>% 
  filter(visit %in% c(1, 4, 5, 7))

mod4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_multivariate.rds")
mbrain4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_brain.rds")
mliver4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_liver.rds")
mefw4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_efw.rds")

post <- predictClass(mod4, imp_data, subject = "Record") %>% 
  pivot_longer(cols = 3:6,
               names_to = "class_prob_name",
               values_to = "posterior_prob") %>% 
  mutate(class_prob_name = case_when(class_prob_name == "probYT1" ~ "prob_class1",
                                     class_prob_name == "probYT2" ~ "prob_class2",
                                     class_prob_name == "probYT3" ~ "prob_class3",
                                     class_prob_name == "probYT4" ~ "prob_class4"),
         class = rep(c(1, 2, 3, 4), 213))

ind_data <- imp_data %>% 
  group_by(Record) %>% 
  arrange(visit) %>% 
  slice(1) %>% 
  ungroup()

data <- merge(post, ind_data, all.x = TRUE, by = "Record") %>% 
  mutate(class = factor(class, levels = c(2, 1, 3, 4)))

fit_multinom_prob_group <- function(data, exposure_vars, covariates = NULL,
                               group_name, model_name){
  
  rhs_vars <- c(exposure_vars, covariates)
  
  form <- as.formula(paste("class", "~", paste(rhs_vars, collapse = " + ")))
  
  fit <- multinom(form, data = data, weights = posterior_prob, trace = FALSE)
  
  coefs <- coef(fit)
  vc <- vcov(fit)
  
  class_levels <- rownames(coefs)
  
  individual_results <- map_dfr(class_levels, function(cls) {
    map_dfr(exposure_vars, function(v) {
      
      beta <- coefs[cls, v]
      
      vc_name <- paste(cls, v, sep = ":")
      se <- sqrt(vc[vc_name, vc_name])
      
      z <- beta / se
      p <- 2 * pnorm(abs(z), lower.tail = FALSE)
      
      tibble(
        group = group_name,
        model = model_name,
        comparison = paste0("Class ", cls, " vs Class 2"),
        term = v,
        contrast_type = "Individual biomarker",
        log_or = beta,
        se = se,
        OR = exp(beta),
        CI_low = exp(beta - 1.96 * se),
        CI_high = exp(beta + 1.96 * se),
        p_value = p
      )
    })
  })
  
  mixture_results <- map_dfr(class_levels, function(cls) {
    
    beta_vec <- coefs[cls, exposure_vars]
    beta_mix <- sum(beta_vec)
    
    vc_names <- paste(cls, exposure_vars, sep = ":")
    vc_sub <- vc[vc_names, vc_names, drop = FALSE]
    
    se_mix <- sqrt(sum(vc_sub))
    z_mix <- beta_mix / se_mix
    p_mix <- 2*pnorm(abs(z_mix), lower.tail = FALSE)
    
    tibble(
      group = group_name,
      model = model_name,
      comparison = paste0("Class ", cls, " vs Class 2"),
      term = paste(exposure_vars, collapse = " + "),
      contrast_type = "Simultaneous mixture increase",
      log_or = beta_mix,
      se = se_mix,
      OR = exp(beta_mix),
      CI_low = exp(beta_mix - 1.96 * se_mix),
      CI_high = exp(beta_mix + 1.96 * se_mix),
      p_value = p_mix
    )
  })
  
  bind_rows(individual_results, mixture_results)
}

lmw_unadj <- fit_multinom_prob_group(data = data,
                                exposure_vars = preg_iqr_lmw,
                                covariates = NULL,
                                group_name = "LMW Phthalates",
                                model_name = "Unadjusted")

write.csv(lmw_unadj, "results\\models\\03_trajectory\\probabilistic_models\\class_lmw_unadj.csv", row.names = FALSE)

lmw_adj <- fit_multinom_prob_group(data = data,
                                     exposure_vars = preg_iqr_lmw,
                                     covariates = adj_vars,
                                     group_name = "LMW Phthalates",
                                     model_name = "Unadjusted")

write.csv(lmw_adj, "results\\models\\03_trajectory\\probabilistic_models\\class_lmw_adj.csv", row.names = FALSE)

hmw_unadj <- fit_multinom_prob_group(data = data,
                                exposure_vars = preg_iqr_hmw,
                                covariates = NULL,
                                group_name = "HMW Phthalates",
                                model_name = "Unadjusted")

write.csv(hmw_unadj, "results\\models\\03_trajectory\\probabilistic_models\\class_hmw_unadj.csv", row.names = FALSE)

hmw_adj <- fit_multinom_prob_group(data = data,
                              exposure_vars = preg_iqr_hmw,
                              covariates = adj_vars,
                              group_name = "HMW Phthalates",
                              model_name = "Unadjusted")

write.csv(hmw_adj, "results\\models\\03_trajectory\\probabilistic_models\\class_hmw_adj.csv", row.names = FALSE)

rep_unadj <- fit_multinom_prob_group(data = data,
                                exposure_vars = preg_iqr_rep,
                                covariates = NULL,
                                group_name = "Replacements",
                                model_name = "Unadjusted")

write.csv(rep_unadj, "results\\models\\03_trajectory\\probabilistic_models\\class_rep_unadj.csv", row.names = FALSE)

rep_adj <- fit_multinom_prob_group(data = data,
                              exposure_vars = preg_iqr_rep,
                              covariates = adj_vars,
                              group_name = "Replacements",
                              model_name = "Unadjusted")

write.csv(rep_adj, "results\\models\\03_trajectory\\probabilistic_models\\class_rep_adj.csv", row.names = FALSE)
