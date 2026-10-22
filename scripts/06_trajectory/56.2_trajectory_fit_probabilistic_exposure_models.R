library(tidyverse)
library(lcmm)
library(nnet)

set.seed(13)

source("scripts\\99_utils\\config.R")

adj_vars <- c("sex_nb", "age", "bmi", "race_eth", "highest_edu_r", "Any_prior_preg", "smoking", "drugs_new", "alcohol_new")

raw_data_path <- Sys.getenv("RAW_DATA")

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>%
  filter(visit %in% c(1, 4, 5, 7))

mod2 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_2class_multivariate.rds")
mbrain2 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_2class_brain.rds")
mliver2 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_2class_liver.rds")
mefw2 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_2class_efw.rds")

post <- predictClass(mod2, imp_data, subject = "Record") %>% 
  pivot_longer(cols = 3:4,
               names_to = "class_prob_name",
               values_to = "posterior_prob") %>% 
  mutate(class_prob_name = case_when(class_prob_name == "probYT1" ~ "prob_class1",
                                     class_prob_name == "probYT2" ~ "prob_class2"),
         class = rep(c(1, 2), 213))

ind_data <- imp_data %>% 
  group_by(Record, .imp) %>% 
  arrange(visit) %>% 
  slice(1) %>% 
  ungroup()

data <- merge(post, ind_data, all.x = TRUE, by = "Record") %>% 
  mutate(class = factor(class, levels = c(2, 1)))


fit_multinom_prob_group <- function(data, exposure_vars, covariates = NULL,
                                    group_name, model_name){
  
  fit_one_imp <- function(dat) {
    
    individual_results <- map_dfr(exposure_vars, function(v) {
      
      rhs_vars <- c(v, covariates)
      form <- as.formula(paste("class", "~", paste(rhs_vars, collapse = " + ")))
      
      fit <- multinom(form, data = dat, weights = posterior_prob, trace = FALSE)
      coefs <- coef(fit)
      vc <- vcov(fit)
      binary <- length(fit$lev) == 2L
      
      if (binary) {
        class_levels <- fit$lev[2L]
        
        coefs <- matrix(
          coefs,
          nrow = 1,
          dimnames = list(class_levels, names(coefs))
        )
      } else {
        class_levels <- rownames(coefs)
      }
      
      map_dfr(class_levels, function(cls) {
        
        beta <- coefs[cls, v]
        
        vc_name <- if (binary) v else paste(cls, v, sep = ":")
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
          var = se^2
        )
      })
    })
    
    rhs_vars <- c(exposure_vars, covariates)
    form <- as.formula(paste("class", "~", paste(rhs_vars, collapse = " + ")))
    
    fit <- multinom(form, data = dat, weights = posterior_prob, trace = FALSE)
    coefs <- coef(fit)
    vc <- vcov(fit)
    binary <- length(fit$lev) == 2L
    
    if (binary) {
      class_levels <- fit$lev[2L]
      
      coefs <- matrix(
        coefs,
        nrow = 1,
        dimnames = list(class_levels, names(coefs))
      )
    } else {
      class_levels <- rownames(coefs)
    }
    
    mixture_results <- map_dfr(class_levels, function(cls) {
      
      beta_vec <- coefs[cls, exposure_vars]
      beta_mix <- sum(beta_vec)
      
      vc_names <- if (binary) exposure_vars else
        paste(cls, exposure_vars, sep = ":")
      vc_sub <- vc[vc_names, vc_names, drop = FALSE]
      var_mix <- sum(vc_sub)
      
      tibble(
        group = group_name,
        model = model_name,
        comparison = paste0("Class ", cls, " vs Class 2"),
        term = paste(exposure_vars, collapse = " + "),
        contrast_type = "Simultaneous mixture increase",
        log_or = beta_mix,
        var = var_mix,
      )
    })
    
    bind_rows(individual_results, mixture_results)
  }
  
  imp_results <- data %>% 
    filter(.imp > 0) %>% 
    group_split(.imp) %>% 
    map_dfr(fit_one_imp, .id = "imp")
  
  pooled <- imp_results %>% 
    group_by(group, model, comparison, term, contrast_type) %>% 
    summarize(m = n(),
              Q_bar = mean(log_or),
              within_var = mean(var),
              between_var = var(log_or),
              total_var = within_var + (1 + 1/m) * between_var,
              se = sqrt(total_var),
              .groups = "drop") %>% 
    mutate(z = Q_bar / se,
           p_value = 2 * pnorm(abs(z), lower.tail = FALSE),
           OR = exp(Q_bar),
           CI_low = exp(Q_bar - 1.96 * se),
           CI_high = exp(Q_bar + 1.96 * se),
           log_or = Q_bar) %>% 
    select(group, model, comparison, term, contrast_type,
           log_or, se, OR, CI_low, CI_high, p_value) %>% 
    arrange(contrast_type)
  
  pooled
}

lmw_unadj <- fit_multinom_prob_group(data = data,
                                     exposure_vars = preg_log_lmw,
                                     covariates = NULL,
                                     group_name = "LMW Phthalates",
                                     model_name = "Unadjusted")

write.csv(lmw_unadj, "results\\models\\03_trajectory\\probabilistic_models\\2class_lmw_unadj.csv", row.names = FALSE)

lmw_adj <- fit_multinom_prob_group(data = data,
                                   exposure_vars = preg_log_lmw,
                                   covariates = adj_vars,
                                   group_name = "LMW Phthalates",
                                   model_name = "Adjusted")

write.csv(lmw_adj, "results\\models\\03_trajectory\\probabilistic_models\\2class_lmw_adj.csv", row.names = FALSE)

hmw_unadj <- fit_multinom_prob_group(data = data,
                                     exposure_vars = preg_log_hmw,
                                     covariates = NULL,
                                     group_name = "HMW Phthalates",
                                     model_name = "Unadjusted")

write.csv(hmw_unadj, "results\\models\\03_trajectory\\probabilistic_models\\2class_hmw_unadj.csv", row.names = FALSE)

hmw_adj <- fit_multinom_prob_group(data = data,
                                   exposure_vars = preg_log_hmw,
                                   covariates = adj_vars,
                                   group_name = "HMW Phthalates",
                                   model_name = "Adjusted")

write.csv(hmw_adj, "results\\models\\03_trajectory\\probabilistic_models\\2class_hmw_adj.csv", row.names = FALSE)

rep_unadj <- fit_multinom_prob_group(data = data,
                                     exposure_vars = preg_log_rep,
                                     covariates = NULL,
                                     group_name = "Replacements",
                                     model_name = "Unadjusted")

write.csv(rep_unadj, "results\\models\\03_trajectory\\probabilistic_models\\2class_rep_unadj.csv", row.names = FALSE)

rep_adj <- fit_multinom_prob_group(data = data,
                                   exposure_vars = preg_log_rep,
                                   covariates = adj_vars,
                                   group_name = "Replacements",
                                   model_name = "Adjusted")

write.csv(rep_adj, "results\\models\\03_trajectory\\probabilistic_models\\2class_rep_adj.csv", row.names = FALSE)
