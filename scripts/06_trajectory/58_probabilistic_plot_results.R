library(tidyverse)

exps <- c("MEP", "ΣDnBP", "ΣDiBP", "LMW Mixture", 
          "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "HMW Mixture",
          "ΣDEHTP", "ΣDINCH", "Replacement Mixture")

lmw_unadj <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_lmw_unadj.csv")
hmw_unadj <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_hmw_unadj.csv")
rep_unadj <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_rep_unadj.csv")

unadj <- rbind(lmw_unadj, hmw_unadj, rep_unadj) %>% 
  arrange(comparison) %>% 
  mutate(exp = rep(exps, 3)) %>% 
  mutate(exp = factor(exp, levels = exps)) %>% 
  mutate(comparison = factor(comparison, levels = c("Class 2 vs Class 3",
                                                    "Class 4 vs Class 3",
                                                    "Class 1 vs Class 3"))) %>% 
  filter(contrast_type == "Simultaneous mixture increase") %>% 
  mutate(group = factor(group, levels = c("LMW Phthalates", "HMW Phthalates", "Replacements")))

unadj_results <- ggplot(unadj, aes(x = OR, y = group, color = comparison)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = CI_low, xmax = CI_high),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  facet_wrap(~ comparison, ncol = 3,
             labeller = labeller(comparison = c("Class 2 vs Class 3" = "Medium, symmetric brain growth vs Large",
                                                "Class 4 vs Class 3" = "Medium, asymmetric brain growth vs Large",
                                                "Class 1 vs Class 3" = "Small vs Large"))) +
  labs(x = "Odds ratio of class membership associated with doubling of exposure (mixture)") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev(levels(unadj$group))) +
  coord_transform(x = "log") + 
  scale_x_continuous(breaks = c(0.5, 1, 2.5, 5, 7.5)) +
  scale_color_manual(values = c("#B2182B",
                                "#2166AC",
                                "#1B7837")) +
  theme(legend.position = "none")

ggsave("results\\figures\\06_trajectory\\forest_probabilistic_class_odds_unadj.png", unadj_results, width = 10, height = 2.5, dpi = 300)

lmw_adj <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_lmw_adj.csv")
hmw_adj <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_hmw_adj.csv")
rep_adj <- read.csv("results\\models\\03_trajectory\\probabilistic_models\\class_rep_adj.csv")

adj <- rbind(lmw_adj, hmw_adj, rep_adj) %>% 
  arrange(comparison) %>% 
  mutate(exp = rep(exps, 3)) %>% 
  mutate(exp = factor(exp, levels = exps)) %>% 
  mutate(comparison = factor(comparison, levels = c("Class 2 vs Class 3",
                                                    "Class 4 vs Class 3",
                                                    "Class 1 vs Class 3"))) %>% 
  filter(contrast_type == "Simultaneous mixture increase") %>% 
  mutate(group = factor(group, levels = c("LMW Phthalates", "HMW Phthalates", "Replacements")))

adj_results <- ggplot(adj, aes(x = OR, y = group, color = comparison)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = CI_low, xmax = CI_high),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  facet_wrap(~ comparison, ncol = 3,
             labeller = labeller(comparison = c("Class 2 vs Class 3" = "Medium, symmetric brain growth vs Large",
                                                "Class 4 vs Class 3" = "Medium, asymmetric brain growth vs Large",
                                                "Class 1 vs Class 3" = "Small vs Large"))) +
  labs(x = "Odds ratio of class membership associated with doubling of exposure (mixture)") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev(levels(unadj$group))) +
  coord_transform(x = "log") + 
  scale_x_continuous(breaks = c(0.5, 1, 2.5, 5, 7.5)) +
  scale_color_manual(values = c("#B2182B",
                                "#2166AC",
                                "#1B7837")) +
  theme(legend.position = "none")

saveRDS(adj_results, "results\\figures\\06_trajectory\\forest_probabilistic_class_odds_adj.rds")
ggsave("results\\figures\\06_trajectory\\forest_probabilistic_class_odds_adj.png", adj_results, width = 10, height = 2.5, dpi = 300)
