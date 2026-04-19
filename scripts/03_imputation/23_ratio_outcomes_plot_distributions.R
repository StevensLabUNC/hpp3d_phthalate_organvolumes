library(tidyverse)
library(patchwork)

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>% 
  select(.imp, Record, visit, ga_us, bio_femurlength, log_efw, log_brain, log_liver) %>% 
  filter(.imp != 0) %>% 
  mutate(brain = 2^(log_brain),
         liver = 2^(log_liver),
         efw = 2^(log_efw))  %>% 
  mutate(brain_efw = brain / efw,
         liver_efw = liver / efw,
         brain_femur = brain / bio_femurlength,
         liver_femur = liver / bio_femurlength)

imp_sum <- imp_data %>% 
  group_by(Record, ga_us) %>% 
  summarize(visit = mean(visit),
            brain = mean(brain),
            liver = mean(liver),
            brain_efw = mean(brain_efw),
            liver_efw = mean(liver_efw),
            brain_femur = mean(brain_femur),
            liver_femur = mean(liver_femur))


brain_efw <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = log2(brain_efw), shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Log of brain volume to EFW ratio",
       shape = "Visit",
       color = "Visit",
       title = "Log2 of brain volume to EFW ratio",
       subtitle = "Mean of ratios across imputations")

ggsave("results\\figures\\01_descriptive\\ratio_brain_efw_distribution.png", brain_efw)


liver_efw <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = log2(liver_efw), shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Log of liver volume to EFW ratio",
       shape = "Visit",
       color = "Visit",
       title = "Log2 of liver volume to EFW ratio",
       subtitle = "Mean of ratios across imputations")

ggsave("results\\figures\\01_descriptive\\ratio_liver_efw_distribution.png", liver_efw)

brain_femur <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = log2(brain_femur), shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Log of brain volume to femur length ratio",
       shape = "Visit",
       color = "Visit",
       title = "Log2 of brain volume to femur length ratio",
       subtitle = "Mean of ratios across imputations")

ggsave("results\\figures\\01_descriptive\\ratio_brain_femur_distribution.png", brain_femur)


liver_femur <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = log2(liver_femur), shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Log of liver volume to femur length ratio",
       shape = "Visit",
       color = "Visit",
       title = "Log2 of liver volume to femur length ratio",
       subtitle = "Mean of ratios across imputations")

ggsave("results\\figures\\01_descriptive\\ratio_liver_femur_distribution.png", liver_femur)


# Six Panel Imputed Data Ratio Plot
brain <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = brain, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Brain volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Brain volume",
       subtitle = "Mean of values across imputations")

liver <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = liver, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Liver volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Liver volume",
       subtitle = "Mean of values across imputations")

brain_efw <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = brain_efw, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Brain volume to EFW ratio",
       shape = "Visit",
       color = "Visit",
       title = "Brain volume to EFW ratio",
       subtitle = "Mean of ratios across imputations")

liver_efw <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = liver_efw, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Liver volume to EFW ratio",
       shape = "Visit",
       color = "Visit",
       title = "Liver volume to EFW ratio",
       subtitle = "Mean of ratios across imputations")

brain_femur <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = brain_femur, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Brain volume to femur length ratio",
       shape = "Visit",
       color = "Visit",
       title = "Brain volume to femur length ratio",
       subtitle = "Mean of ratios across imputations")

liver_femur <- imp_sum %>%
  filter(visit %in% c(1, 5, 7)) %>% 
  ggplot(aes(x = ga_us/7, y = liver_femur, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Liver volume to femur length ratio",
       shape = "Visit",
       color = "Visit",
       title = "Liver volume to femur length ratio",
       subtitle = "Mean of ratios across imputations")

comb <- (brain | brain_efw | brain_femur) /
  (liver | liver_efw | liver_femur)

ggsave("results\\figures\\01_descriptive\\ratio_multipanel.png", comb, width = 15, height = 8)
