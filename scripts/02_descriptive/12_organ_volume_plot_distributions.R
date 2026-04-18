library(tidyverse)

data <- read.csv("derived_data\\cleaned_dataset.csv") %>% 
  filter(visit %in% c(1, 5, 7))


brain <- data %>% 
  ggplot(aes(x = ga_us/7, y = hpp3d_rot30_brain_1, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Brain volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Brain volume measurements",
       subtitle = "Visit 1, n = 143; Visit 5, n = 154; Visit 7, n = 125")

ggsave("results\\figures\\01_descriptive\\organ_brain_volume_distribution.png", brain)


log_brain <- data %>% 
  ggplot(aes(x = ga_us/7, y = log_brain, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Log2 of brain volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Log2 brain volume measurements",
       subtitle = "Visit 1, n = 143; Visit 5, n = 154; Visit 7, n = 125")

ggsave("results\\figures\\01_descriptive\\organ_brain_volume_log_distribution.png", log_brain)


liver <- data %>% 
  ggplot(aes(x = ga_us/7, y = hpp3d_rot30_liver_1, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Liver volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Liver volume measurements",
       subtitle = "Visit 1, n = 138; Visit 5, n = 157; Visit 7, n = 155")

ggsave("results\\figures\\01_descriptive\\organ_liver_volume_distribution.png", liver)


log_liver <- data %>% 
  ggplot(aes(x = ga_us/7, y = log_liver, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Log2 of liver volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Log2 liver volume measurements",
       subtitle = "Visit 1, n = 138; Visit 5, n = 157; Visit 7, n = 155")

ggsave("results\\figures\\01_descriptive\\organ_liver_volume_log_distribution.png", log_liver)


brain_liver <- data %>% 
  ggplot(aes(x = ga_us/7, y = hpp3d_brain_liver, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Brain to liver volume ratio",
       shape = "Visit",
       color = "Visit",
       title = "Brain to liver volume ratio measurements",
       subtitle = "Visit 1, n = 119; Visit 5, n = 138; Visit 7, n = 111")

ggsave("results\\figures\\01_descriptive\\ratio_brain_liver_distribution.png", brain_liver)

