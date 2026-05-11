library(tidyverse)

data <- read.csv("derived_data\\cleaned_dataset.csv") %>% 
  filter(visit %in% c(1, 4, 7))

hc <- data %>% 
  ggplot(aes(x = ga_us/7, y = bio_headcircumf, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Head circumference (mm)",
       shape = "Visit",
       color = "Visit",
       title = "Head circumference measurements",
       subtitle = "Visit 1, n = 301; Visit 4, n = 262; Visit 7, n = 257")

ggsave("results\\figures\\01_descriptive\\biometric_head_circumference_distribution.png", hc)


ac <- data %>% 
  ggplot(aes(x = ga_us/7, y = bio_abcircumf, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Abdominal circumference (mm)",
       shape = "Visit",
       color = "Visit",
       title = "Abdominal circumference measurements",
       subtitle = "Visit 1, n = 302; Visit 4, n = 261; Visit 7, n = 257")

ggsave("results\\figures\\01_descriptive\\biometric_ab_circumference_distribution.png", ac)


fl <- data %>% 
  ggplot(aes(x = ga_us/7, y = bio_femurlength, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Femur length (mm)",
       shape = "Visit",
       color = "Visit",
       title = "Femur length measurements",
       subtitle = "Visit 1, n = 301; Visit 4, n = 257; Visit 7, n = 254")

ggsave("results\\figures\\01_descriptive\\biometric_femur_length_distribution.png", fl)


efw <- data %>% 
  ggplot(aes(x = ga_us/7, y = bio_efw, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  theme(legend.position = "none") +
  labs(x = "Gestational Age (weeks)",
       y = "Estimated fetal weight (g)",
       shape = "Visit",
       color = "Visit",
       title = "Estimated fetal weight measurements",
       subtitle = "Visit 1, n = 300; Visit 4, n = 257; Visit 7, n = 254")

ggsave("results\\figures\\01_descriptive\\biometric_efw_distribution.png", efw)


lefw <- data %>% 
  ggplot(aes(x = ga_us/7, y = log(bio_efw), shape = factor(visit), color = factor(visit))) +
  geom_point() +
  theme(legend.position = "none") +
  labs(x = "Gestational Age (weeks)",
       y = "Log of estimated fetal weight (g)",
       shape = "Visit",
       color = "Visit",
       title = "Log estimated fetal weight measurements",
       subtitle = "Visit 1, n = 300; Visit 4, n = 257; Visit 7, n = 254")

ggsave("results\\figures\\01_descriptive\\biometric_efw_log_distribution.png", lefw)
