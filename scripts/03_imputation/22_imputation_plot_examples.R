library(tidyverse)

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>% 
  filter(.imp > 0)

femur <- imp_data %>% 
  filter(Record %in% c(3, 26, 31, 56, 179, 211, 235, 275, 301)) %>% 
  ggplot(aes(x = ga_us,
             y = bio_femurlength,
             color = factor(visit))) +
  geom_point(size = 0.8) +
  labs(title = "Examples of Imputed Femur Length for Visit 5",
       subtitle = "Nine randomly selected participants",
       x = "Gestational Age (days)",
       y = "Femur Length (mm)",
       color = "Visit Number") +
  facet_wrap(~ Record)

ggsave("results\\figures\\03_imputation\\imputation_example_femur.png", femur, width = 8, height = 6, dpi = 300)

efw <- imp_data %>% 
  filter(Record %in% c(3, 26, 31, 56, 179, 211, 235, 275, 301)) %>% 
  ggplot(aes(x = ga_us,
             y = log_efw,
             color = factor(visit))) +
  geom_point(size = 0.8) +
  labs(title = "Examples of Imputed Estimated Fetal Weight for Visit 5",
       subtitle = "Nine randomly selected participants",
       x = "Gestational Age (days)",
       y = "Log2 of Estimated Fetal Weight (g)",
       color = "Visit Number") +
  facet_wrap(~ Record)

ggsave("results\\figures\\03_imputation\\imputation_example_efw.png", efw, width = 8, height = 6, dpi = 300)
