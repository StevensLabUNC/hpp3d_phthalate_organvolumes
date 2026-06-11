library(tidyverse)
library(gt)

exps <- c("MEP", "ΣDnBP", "ΣDiBP", "LMW Mixture", 
          "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "HMW Mixture",
          "ΣDEHTP", "ΣDINCH", "Replacement Mixture")

lmw_unadj <- read.csv("results\\models\\03_trajectory\\deterministic_models\\class_lmw_unadj.csv")
hmw_unadj <- read.csv("results\\models\\03_trajectory\\deterministic_models\\class_hmw_unadj.csv")
rep_unadj <- read.csv("results\\models\\03_trajectory\\deterministic_models\\class_rep_unadj.csv")

unadj <- rbind(lmw_unadj, hmw_unadj, rep_unadj) %>% 
  arrange(comparison) %>% 
  mutate(exp = rep(exps, 3)) %>% 
  mutate(exp = factor(exp, levels = exps)) %>% 
  mutate(comparison = case_when(comparison == "Class 2 vs Class 3" ~ "Medium with accelerated brain growth vs Large",
                                comparison == "Class 4 vs Class 3" ~ "Medium with decelerated brain growth vs Large",
                                comparison == "Class 1 vs Class 3" ~ "Small vs Large")) %>% 
  mutate(comparison = factor(comparison, levels = c("Medium with accelerated brain growth vs Large",
                                                    "Medium with decelerated brain growth vs Large",
                                                    "Small vs Large")))

lmw_adj <- read.csv("results\\models\\03_trajectory\\deterministic_models\\class_lmw_adj.csv")
hmw_adj <- read.csv("results\\models\\03_trajectory\\deterministic_models\\class_hmw_adj.csv")
rep_adj <- read.csv("results\\models\\03_trajectory\\deterministic_models\\class_rep_adj.csv")

adj <- rbind(lmw_adj, hmw_adj, rep_adj) %>% 
  arrange(comparison) %>% 
  mutate(exp = rep(exps, 3)) %>% 
  mutate(exp = factor(exp, levels = exps)) %>% 
  mutate(comparison = case_when(comparison == "Class 2 vs Class 3" ~ "Medium with accelerated brain growth vs Large",
                                comparison == "Class 4 vs Class 3" ~ "Medium with decelerated brain growth vs Large",
                                comparison == "Class 1 vs Class 3" ~ "Small vs Large")) %>% 
  mutate(comparison = factor(comparison, levels = c("Medium with accelerated brain growth vs Large",
                                                    "Medium with decelerated brain growth vs Large",
                                                    "Small vs Large")))

res <- rbind(unadj, adj) %>% 
  select(comparison, model, exp, OR, CI_low, CI_high) %>% 
  mutate(exp = factor(exp, levels = exps),
         model = factor(model, levels = c("Unadjusted", "Adjusted"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", OR, CI_low, CI_high)) %>% 
  select(comparison, model, exp, result) %>% 
  pivot_wider(names_from = exp,
              values_from = result) %>% 
  arrange(comparison)

res_table <- res %>% 
  gt(groupname_col = "comparison", rowname_col = "model") %>% 
  tab_header(title = "Latent Class Membership Odds, Deterministic Model") %>% 
  tab_options(heading.align = "left") %>% 
  cols_label(model = "") %>% 
  tab_stubhead(label = "Comparison") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  fmt_markdown(columns = model) %>% 
  tab_source_note(source_note = "Point estimates for odds of class membership vs Large associated with doubling of exposure (mixture) and 95% CI")

gtsave(res_table, "results\\tables\\05_trajectory\\trajectory_odds_deterministic_results.html")


lmw_unadj_p <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_lmw_unadj.csv")
hmw_unadj_p <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_hmw_unadj.csv")
rep_unadj_p <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_rep_unadj.csv")

unadj_p <- rbind(lmw_unadj_p, hmw_unadj_p, rep_unadj_p) %>% 
  arrange(comparison) %>% 
  mutate(exp = rep(exps, 3)) %>% 
  mutate(exp = factor(exp, levels = exps)) %>% 
  mutate(comparison = case_when(comparison == "Class 2 vs Class 3" ~ "Medium with accelerated brain growth vs Large",
                                comparison == "Class 4 vs Class 3" ~ "Medium with decelerated brain growth vs Large",
                                comparison == "Class 1 vs Class 3" ~ "Small vs Large")) %>% 
  mutate(comparison = factor(comparison, levels = c("Medium with accelerated brain growth vs Large",
                                                    "Medium with decelerated brain growth vs Large",
                                                    "Small vs Large")))

lmw_adj_p <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_lmw_adj.csv")
hmw_adj_p <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_hmw_adj.csv")
rep_adj_p <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_rep_adj.csv")

adj_p <- rbind(lmw_adj_p, hmw_adj_p, rep_adj_p) %>% 
  arrange(comparison) %>% 
  mutate(exp = rep(exps, 3)) %>% 
  mutate(exp = factor(exp, levels = exps)) %>% 
  mutate(comparison = case_when(comparison == "Class 2 vs Class 3" ~ "Medium with accelerated brain growth vs Large",
                                comparison == "Class 4 vs Class 3" ~ "Medium with decelerated brain growth vs Large",
                                comparison == "Class 1 vs Class 3" ~ "Small vs Large")) %>% 
  mutate(comparison = factor(comparison, levels = c("Medium with accelerated brain growth vs Large",
                                                    "Medium with decelerated brain growth vs Large",
                                                    "Small vs Large")))

res_p <- rbind(unadj_p, adj_p) %>% 
  select(comparison, model, exp, OR, CI_low, CI_high) %>% 
  mutate(exp = factor(exp, levels = exps),
         model = factor(model, levels = c("Unadjusted", "Adjusted"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", OR, CI_low, CI_high)) %>% 
  select(comparison, model, exp, result) %>% 
  pivot_wider(names_from = exp,
              values_from = result) %>% 
  arrange(comparison)

res_table_p <- res_p %>% 
  gt(groupname_col = "comparison", rowname_col = "model") %>% 
  tab_header(title = "Latent Class Membership Odds, Probabilistic Model") %>% 
  tab_options(heading.align = "left") %>% 
  cols_label(model = "") %>% 
  tab_stubhead(label = "Comparison") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  fmt_markdown(columns = model) %>% 
  tab_source_note(source_note = "Point estimates for odds of class membership vs Large associated with doubling of exposure (mixture) and 95% CI")

gtsave(res_table_p, "results\\tables\\05_trajectory\\trajectory_odds_probabilistic_results.html")
